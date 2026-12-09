.re_embedding_module <- function(features, groups, dimension, hidden, architecture,
                                  stochastic, initial.sd, intercept) {
  self = NULL
  generator = torch::nn_module(
    initialize = function() {
      self$means = torch::nn_module_list(lapply(groups, function(size) {
        layer = torch::nn_embedding(size, dimension)
        torch::with_no_grad(layer$weight$normal_(0, 0.05))
        layer
      }))
      self$log.sds = torch::nn_module_list(lapply(seq_along(groups), function(position) {
        size = groups[position]
        layer = torch::nn_embedding(size, dimension)
        torch::with_no_grad(layer$weight$fill_(log(initial.sd)))
        layer$weight$requires_grad_(rep(stochastic, length.out = length(groups))[position])
        layer
      }))
      input = features + if (architecture == "hierarchical") dimension else length(groups) * dimension
      if (architecture == "rnn")
        self$recurrent = torch::nn_rnn(dimension, dimension, bias = FALSE, batch_first = TRUE)
      if (architecture == "transformer") {
        self$query = torch::nn_linear(dimension, dimension)
        self$key = torch::nn_linear(dimension, dimension)
        self$value = torch::nn_linear(dimension, dimension)
        self$query.norm = torch::nn_layer_norm(dimension)
        self$key.norm = torch::nn_layer_norm(dimension)
        self$value.norm = torch::nn_layer_norm(dimension)
        self$attention.scale = torch::nn_parameter(torch::torch_tensor(1))
        self$feedforward = torch::nn_sequential(torch::nn_linear(dimension, hidden[1]),
           torch::nn_tanh(), torch::nn_linear(hidden[1], dimension), torch::nn_tanh())
        self$feedforward.norm = torch::nn_layer_norm(dimension)
      }
      layers = list()
      previous = input
      for (width in hidden) {
        layers = c(layers, list(torch::nn_linear(previous, width), torch::nn_tanh()))
        previous = width
      }
      self$network = do.call(torch::nn_sequential, layers)
      self$output = torch::nn_linear(previous, 1)
      torch::with_no_grad({
        self$output$weight$zero_()
        self$output$bias$fill_(intercept)
      })
    },
    forward = function(design, indices, noise = NULL, overrides = NULL) {
      embedded = lapply(seq_along(groups), function(position) {
        mean = if (is.null(overrides)) self$means[[position]](indices[[position]]) else overrides[[position]]
        if (!is.null(noise) && rep(stochastic, length.out = length(groups))[position])
          mean = mean + self$log.sds[[position]](indices[[position]])$exp() * noise[[position]]
        mean
      })
      if (architecture == "hierarchical") {
        encoded = Reduce(`+`, embedded)
      } else if (architecture == "rnn") {
        sequence = torch::torch_stack(embedded, dim = 2)
        encoded = self$recurrent(sequence)[[1]]$flatten(start_dim = 2)
      } else if (architecture == "transformer") {
        sequence = torch::torch_stack(embedded, dim = 2)
        query = self$query.norm(self$query(sequence)$tanh())
        key = self$key.norm(self$key(sequence)$tanh())
        value = self$value.norm(self$value(sequence)$tanh())
        attention = torch::torch_matmul(query, key$transpose(2, 3)) * self$attention.scale
        encoded = sequence + torch::torch_matmul(attention$softmax(dim = 3), value)
        encoded = (encoded + self$feedforward(self$feedforward.norm(encoded)))$flatten(start_dim = 2)
      } else {
        encoded = torch::torch_cat(embedded, dim = 2)
      }
      self$output(self$network(torch::torch_cat(list(design, encoded), dim = 2)))$squeeze(2)
    }
  )
  generator()
}

.re_embedding_scope <- function(seed) {
  had.seed = exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old.seed = if (had.seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  old.kind = RNGkind()
  restore.R = function() {
    do.call(RNGkind, as.list(old.kind))
    if (had.seed) assign(".Random.seed", old.seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }
  ready = FALSE
  on.exit(if (!ready) restore.R(), add = TRUE)
  if (!requireNamespace("torch", quietly = TRUE))
    stop("Install the optional package 'torch' and run torch::install_torch() for embedding networks.")
  old.torch = torch::torch_get_rng_state()
  old.threads = torch::torch_get_num_threads()
  if (getRversion() >= "3.6.0")
    set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  else set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion")
  torch::torch_manual_seed(seed)
  torch::torch_set_num_threads(1)
  ready = TRUE
  function() {
    torch::torch_set_rng_state(old.torch)
    torch::torch_set_num_threads(old.threads)
    restore.R()
  }
}

.re_embedding_loss <- function(model, design, indices, response, weights, offset,
                                aggregate.weights, p, method, prior.var, dispersion,
                                penalized, samples, stochastic) {
  risk = torch::torch_tensor(0)
  for (draw in seq_len(samples)) {
    noise = if (stochastic) lapply(indices, function(index)
      torch::torch_randn(c(index$numel(), model$means[[1]]$weight$size(2)))) else NULL
    eta = model(design, indices, noise = noise) + offset
    loss = if (p == 1) eta$exp() - response * eta else
      ((2 - p) * eta)$exp() / (2 - p) - response * ((1 - p) * eta)$exp() / (1 - p)
    risk = risk + (weights * loss)$sum() / samples
  }
  if (method != "none") for (position in seq_along(indices)) {
    if (!penalized[position]) next
    mean = model$means[[position]](indices[[position]])
    bracket = mean$pow(2)
    if (stochastic) {
      log.sd = model$log.sds[[position]](indices[[position]])
      variance = (2 * log.sd)$exp()
      if (method == "vb")
        bracket = bracket + variance - prior.var[position] -
          prior.var[position] * (2 * log.sd - log(prior.var[position]))
      else bracket = bracket + (variance - prior.var[position])$pow(2) / (2 * prior.var[position])
    }
    risk = risk + (weights / aggregate.weights[[position]] * bracket$sum(dim = 2))$sum() *
      dispersion / (2 * prior.var[position])
  }
  risk / response$numel()
}

.re_embedding_state <- function(model) lapply(model$state_dict(), as.array)

.re_embedding_restore <- function(learner) {
  model = do.call(.re_embedding_module, learner$config)
  model$load_state_dict(lapply(learner$state, torch::torch_tensor, dtype = torch::torch_float()))
  model$eval()
  model
}

.re_embedding_fit <- function(formula, data, weights, method, p, prior.var, dispersion,
                              seed, maxiter, epsilon, control, verbose, architecture,
                              embedding.dim, call) {
  .re_positive(maxiter, "maxiter", TRUE)
  .re_positive(epsilon, "epsilon")
  .re_positive(dispersion, "dispersion")
  .re_positive(embedding.dim, "embedding.dim", TRUE)
  if (!is.numeric(p) || length(p) != 1L || !is.finite(p) || p < 1 || p >= 2)
    stop("p must be 1 (Poisson) or strictly between 1 and 2 (Tweedie).")
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 0 || seed > .Machine$integer.max || seed != floor(seed))
    stop("seed must be a nonnegative integer.")
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose))
    stop("verbose must be TRUE or FALSE.")
  if (architecture == "transformer" && embedding.dim < 2)
    stop("Transformer embeddings need at least two coordinates for layer normalization.")
  prepared = .re_prepare(formula, data, weights, "embedding")
  effects = prepared$effects
  if (architecture != "interacting" && length(effects) > 1L)
    for (position in 2:length(effects))
      if (!all(effects[[position - 1L]]$variables %in% effects[[position]]$variables) ||
          length(effects[[position - 1L]]$variables) >= length(effects[[position]]$variables))
        stop("Hierarchical, RNN and Transformer architectures require nested grouping terms.")
  if (!is.numeric(prior.var) || !length(prior.var) %in% c(1L, length(effects)) ||
      any(!is.finite(prior.var) | prior.var <= 0))
    stop("prior.var must be positive, with length one or the number of grouping terms.")
  prior.var = rep(prior.var, length.out = length(effects))
  control = .re_control(control, list(hidden = c(20L, 15L, 10L), batch_size = 1024L,
                learning_rate = 0.001, mc_samples = 1L, monitor_samples = 8L,
                initial.sd = 0.01, patience = 20L, penalized = TRUE))
  if (!is.numeric(control$hidden) || !length(control$hidden)) stop("hidden must contain positive layer widths.")
  for (width in control$hidden) .re_positive(width, "hidden", TRUE)
  for (name in c("batch_size", "mc_samples", "monitor_samples", "patience"))
    .re_positive(control[[name]], name, TRUE)
  for (name in c("learning_rate", "initial.sd")) .re_positive(control[[name]], name)
  if (!is.logical(control$penalized) || anyNA(control$penalized) ||
      !length(control$penalized) %in% c(1L, length(effects)))
    stop("penalized must be logical, with length one or the number of grouping terms.")
  penalized = rep(control$penalized, length.out = length(effects))
  stochastic = method %in% c("vb", "ad_hoc")
  cleanup = .re_embedding_scope(seed)
  on.exit(cleanup(), add = TRUE)
  count = length(prepared$response)
  config = list(features = ncol(prepared$design), groups = lengths(lapply(effects, `[[`, "keys")),
                dimension = embedding.dim, hidden = control$hidden, architecture = architecture,
                stochastic = stochastic & penalized, initial.sd = control$initial.sd,
                intercept = log(sum(weights * prepared$response) / sum(weights * exp(prepared$offset))))
  model = do.call(.re_embedding_module, config)
  optimizer = torch::optim_adam(model$parameters, lr = control$learning_rate)
  design = torch::torch_tensor(prepared$design, dtype = torch::torch_float())
  response = torch::torch_tensor(prepared$response, dtype = torch::torch_float())
  exposure = torch::torch_tensor(weights, dtype = torch::torch_float())
  offset = torch::torch_tensor(prepared$offset, dtype = torch::torch_float())
  indices = lapply(effects, function(effect) torch::torch_tensor(effect$index, dtype = torch::torch_long()))
  aggregate.weights = lapply(effects, function(effect) {
    totals = as.numeric(rowsum(weights, effect$index, reorder = FALSE))
    torch::torch_tensor(totals[effect$index], dtype = torch::torch_float())
  })
  batches = split(seq_len(count), ceiling(seq_len(count) / control$batch_size))
  evaluate = function(rows, samples) {
    .re_embedding_loss(model, design[rows, , drop = FALSE], lapply(indices, function(index) index[rows]),
       response[rows], exposure[rows], offset[rows], lapply(aggregate.weights, function(value) value[rows]),
       p, method, prior.var, dispersion, penalized, samples, stochastic)
  }
  monitor = function() {
    state = torch::torch_get_rng_state()
    on.exit(torch::torch_set_rng_state(state), add = TRUE)
    torch::torch_manual_seed(seed)
    model$eval()
    torch::with_no_grad(sum(vapply(batches, function(rows)
      as.numeric(evaluate(rows, if (stochastic) control$monitor_samples else 1L)) * length(rows) / count,
      numeric(1))))
  }
  history = monitor()
  if (!is.finite(history)) stop("Initial embedding objective is non-finite; rescale offsets or priors.")
  best = history
  best.state = .re_embedding_state(model)
  best.epoch = 0L
  stalled = 0L
  converged = FALSE
  for (epoch in seq_len(maxiter)) {
    model$train()
    shuffled = sample.int(count)
    for (positions in batches) {
      rows = shuffled[positions]
      optimizer$zero_grad()
      loss = evaluate(rows, if (stochastic) control$mc_samples else 1L)
      if (!is.finite(as.numeric(loss))) stop("Non-finite training loss; decrease learning_rate or rescale inputs.")
      loss$backward()
      optimizer$step()
    }
    value = monitor()
    if (!is.finite(value)) stop("Non-finite monitoring loss; decrease learning_rate or rescale inputs.")
    history = c(history, value)
    improvement = best - value
    if (improvement > epsilon * (1 + abs(best))) stalled = 0L else stalled = stalled + 1L
    if (value < best) {
      best = value
      best.epoch = epoch
      best.state = .re_embedding_state(model)
    }
    if (verbose) message("Epoch ", epoch, ": monitored objective = ", signif(value, 8))
    if (stalled >= control$patience) {
      converged = TRUE
      break
    }
  }
  model$load_state_dict(lapply(best.state, torch::torch_tensor, dtype = torch::torch_float()))
  model$eval()
  link = torch::with_no_grad(as.numeric(model(design, indices))) + prepared$offset
  for (position in seq_along(effects)) {
    effects[[position]]$mean = as.array(model$means[[position]]$weight)
    effects[[position]]$variance = if (stochastic && penalized[position])
      exp(2 * as.array(model$log.sds[[position]]$weight)) else effects[[position]]$mean * 0
  }
  structure(list(call = call, formula = formula, engine = "embedding", architecture = architecture,
      embedding.dim = embedding.dim, method = method, p = p, prior.var = prior.var,
      dispersion = dispersion, learner = list(config = config, state = best.state), effects = effects,
      terms = prepared$terms, xlevels = prepared$xlevels, contrasts = prepared$contrasts,
      columns = prepared$columns, levels = prepared$levels, center = prepared$center, scale = prepared$scale,
      fitted.values = exp(link), linear.predictors = link, prior.weights = weights, y = prepared$response,
      training = list(design = prepared$design, offset = prepared$offset, indices = lapply(effects, `[[`, "index")),
      history = data.frame(epoch = 0:epoch, objective = history), iter = epoch, best.epoch = best.epoch,
      Converged = converged, boundary = FALSE, control = control,
      reproducibility = list(seed = seed, RNGkind = RNGkind(), R = R.version.string,
           backend = "torch", backend.version = as.character(utils::packageVersion("torch")),
           device = "cpu", nthread = 1L)), class = c("neuralRE", "learningRE"))
}

.re_embedding_predict <- function(object, newdata, type, re.form, marginal, nsim, seed) {
  type = match.arg(type, c("response", "link"))
  if (!is.null(re.form) && !(length(re.form) == 1L && is.na(re.form)))
    stop("re.form must be NULL or NA.")
  if (!is.logical(marginal) || length(marginal) != 1L || is.na(marginal))
    stop("marginal must be TRUE or FALSE.")
  .re_positive(nsim, "nsim", TRUE)
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 0 || seed > .Machine$integer.max || seed != floor(seed))
    stop("seed must be a nonnegative integer.")
  if (is.null(newdata) && is.null(re.form) && !marginal)
    return(if (type == "link") object$linear.predictors else object$fitted.values)
  if (is.null(newdata)) {
    design = object$training$design
    offset = object$training$offset
    indices = object$training$indices
  } else {
    newdata = as.data.frame(newdata)
    if (!nrow(newdata)) return(numeric())
    frame = stats::model.frame(object$terms, newdata, xlev = object$xlevels, na.action = stats::na.fail)
    design = Matrix::sparse.model.matrix(object$terms, frame, contrasts.arg = object$contrasts)
    if (identical(object$columns, ".constant")) {
      design = Matrix::Matrix(1, nrow = nrow(newdata), ncol = 1, sparse = TRUE)
      colnames(design) = ".constant"
    }
    design = as.matrix(design[, object$columns, drop = FALSE])
    if (any(!is.finite(design))) stop("The prediction design must contain finite values.")
    design = sweep(sweep(design, 2, object$center), 2, object$scale, "/")
    offset = stats::model.offset(frame)
    if (is.null(offset)) offset = rep(0, nrow(newdata))
    if (any(!is.finite(offset))) stop("Prediction offsets must be finite.")
    indices = lapply(object$effects, function(effect) {
      if (!is.null(re.form)) return(seq_len(nrow(newdata)))
      if (!all(effect$variables %in% names(newdata)) || anyNA(newdata[effect$variables]))
        stop("Grouping variables must exist and must not contain missing values.")
      levels = object$levels
      for (variable in effect$variables)
        levels[[variable]] = union(levels[[variable]], as.character(newdata[[variable]]))
      key = .re_key(newdata, effect$variables, levels)
      match(key, c(effect$keys, setdiff(unique(key), effect$keys)))
    })
  }
  means = variances = vector("list", length(object$effects))
  for (position in seq_along(means)) {
    effect = object$effects[[position]]
    if (!is.null(re.form)) {
      indices[[position]] = seq_len(nrow(design))
      means[[position]] = matrix(0, nrow(design), object$embedding.dim)
      variances[[position]] = means[[position]] + object$prior.var[position]
    } else {
      extra = max(indices[[position]]) - nrow(effect$mean)
      means[[position]] = rbind(effect$mean, matrix(0, max(0, extra), object$embedding.dim))
      variances[[position]] = rbind(effect$variance,
          matrix(object$prior.var[position], max(0, extra), object$embedding.dim))
    }
  }
  cleanup = .re_embedding_scope(seed)
  on.exit(cleanup(), add = TRUE)
  model = .re_embedding_restore(object$learner)
  count = nrow(design)
  design = torch::torch_tensor(design, dtype = torch::torch_float())
  rates = rep(0, count)
  batches = split(seq_len(count), ceiling(seq_len(count) / object$control$batch_size))
  for (draw in seq_len(if (marginal) nsim else 1L)) {
    values = lapply(seq_along(means), function(position) {
      value = means[[position]]
      if (marginal) value = value + sqrt(variances[[position]]) *
        matrix(stats::rnorm(length(value)), nrow(value), ncol(value))
      torch::torch_tensor(value, dtype = torch::torch_float())
    })
    for (rows in batches) {
      row.indices = lapply(indices, function(index)
        torch::torch_tensor(index[rows], dtype = torch::torch_long()))
      overrides = lapply(seq_along(values), function(position)
        values[[position]][row.indices[[position]], , drop = FALSE])
      eta = torch::with_no_grad(as.numeric(model(design[rows, , drop = FALSE], row.indices,
                                                    overrides = overrides))) + offset[rows]
      rates[rows] = rates[rows] + exp(eta) / if (marginal) nsim else 1L
    }
  }
  if (type == "link") log(rates) else rates
}