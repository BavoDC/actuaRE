.re_moments <- function(eta, variance, response, weights, p) {
  if (p == 1) {
    first = exp(eta + variance / 2)
    loss = weights * (first - response * eta)
    gradient = weights * (first - response)
    curvature = weights * first
    variance.gradient = curvature / 2
  } else {
    upper = 2 - p
    lower = 1 - p
    first = exp(upper * eta + upper^2 * variance / 2)
    second = response * exp(lower * eta + lower^2 * variance / 2)
    loss = weights * (first / upper - second / lower)
    gradient = weights * (first - second)
    curvature = weights * (upper * first - lower * second)
    variance.gradient = curvature / 2
  }
  list(loss = loss, gradient = gradient, curvature = curvature,
       variance.gradient = variance.gradient)
}

.re_penalty <- function(mean, variance, method, lambda, prior.var) {
  if (method == "none")
    return(list(loss = 0, mean = mean * 0, variance = variance * 0))
  loss = lambda * mean^2
  variance.gradient = variance * 0
  if (method == "vb") {
    loss = loss + lambda * (variance - prior.var - prior.var * log(variance / prior.var))
    variance.gradient = lambda * (1 - prior.var / variance)
  }
  if (method == "ad_hoc") {
    loss = loss + lambda * (variance - prior.var)^2 / (2 * prior.var)
    variance.gradient = lambda * (variance - prior.var) / prior.var
  }
  list(loss = sum(loss), mean = 2 * lambda * mean, variance = variance.gradient)
}

.re_control <- function(control, defaults) {
  if (!is.list(control) || (length(control) &&
      (is.null(names(control)) || any(!nzchar(names(control))) || anyDuplicated(names(control)))))
    stop("Controls must be named lists without duplicate names.")
  if (length(setdiff(names(control), names(defaults))))
    stop("Unknown control: ", paste(setdiff(names(control), names(defaults)), collapse = ", "))
  utils::modifyList(defaults, control)
}

.re_positive <- function(value, name, integer = FALSE) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
      value <= 0 || (integer && value != as.integer(value)))
    stop(name, " must be a positive ", if (integer) "integer." else "number.")
}

.re_key <- function(data, variables, levels) {
  codes = lapply(variables, function(variable) match(as.character(data[[variable]]), levels[[variable]]))
  if (any(vapply(codes, length, integer(1)) != nrow(data)))
    stop("Missing grouping variable in newdata.")
  key = do.call(paste, c(codes, sep = ":"))
  key[Reduce(`|`, lapply(codes, is.na))] = NA_character_
  key
}

.re_prepare <- function(formula, data, weights, engine) {
  if (!inherits(formula, "formula") || length(formula) != 3L)
    stop("Supply a two-sided model formula.")
  data = as.data.frame(data)
  bars = findbars(formula)
  if (!length(bars) || (engine != "embedding" && length(bars) > 2L) ||
      any(!vapply(bars, function(bar) identical(bar[[2]], 1), logical(1))))
    stop("Specify one random intercept or two nested random intercepts, e.g. (1 | cluster / branch).")
  groups = lapply(bars, function(bar) all.vars(bar[[3]]))
  if (any(!vapply(bars, function(bar) all.names(bar[[3]])[1] %in%
                  c(":", all.vars(bar[[3]])), logical(1))))
    stop("Grouping terms must be names or interactions of names.")
  groups = groups[order(lengths(groups))]
  if (engine != "embedding" && length(groups) > 1L) for (position in 2:length(groups))
    if (!all(groups[[position - 1L]] %in% groups[[position]]) ||
        length(groups[[position - 1L]]) >= length(groups[[position]]))
      stop("Multiple grouping terms must be nested, not crossed.")
  variables = unique(unlist(groups))
  if (!all(variables %in% names(data)) || anyNA(data[variables]))
    stop("Grouping variables must exist and must not contain missing values.")
  fixed.formula = nobars(formula)
  frame = stats::model.frame(fixed.formula, data, na.action = stats::na.fail)
  response = stats::model.response(frame)
  if (!is.numeric(response) || !is.null(dim(response)) ||
      any(!is.finite(response) | response < 0) || !any(response > 0))
    stop("The response must be a finite nonnegative numeric rate, with some positive values.")
  if (!is.numeric(weights) || length(weights) != length(response) ||
      any(!is.finite(weights) | weights <= 0))
    stop("weights must contain one finite, strictly positive exposure per observation.")
  fixed.terms = stats::delete.response(stats::terms(frame))
  predictor.variables = all.vars(fixed.terms)
  if (any(variables %in% predictor.variables))
    stop("Random-effect grouping variables must not also enter the fixed predictor.")
  xlevels = lapply(frame[vapply(frame, function(value) is.factor(value) || is.character(value), logical(1))],
                   function(value) if (is.factor(value)) levels(value) else levels(factor(value)))
  design = Matrix::sparse.model.matrix(fixed.terms, frame)
  contrasts = attr(design, "contrasts")
  design = design[, colnames(design) != "(Intercept)", drop = FALSE]
  if (!ncol(design)) {
    design = Matrix::Matrix(1, nrow = nrow(frame), ncol = 1, sparse = TRUE)
    colnames(design) = ".constant"
  }
  if (any(!is.finite(design@x)))
    stop("The design matrix must contain finite values.")
  center = scale = NULL
  if (engine %in% c("neural", "embedding")) {
    design = as.matrix(design)
    center = colMeans(design)
    scale = apply(design, 2, stats::sd)
    scale[!is.finite(scale) | scale == 0] = 1
    design = sweep(sweep(design, 2, center), 2, scale, "/")
  }
  levels = lapply(data[variables], function(value) unique(as.character(value)))
  effects = lapply(groups, function(group) {
    key = .re_key(data, group, levels)
    keys = unique(key)
    index = match(key, keys)
    labels = data[match(keys, key), group, drop = FALSE]
    list(variables = group, keys = keys, index = index, labels = labels,
         mean = rep(0, length(keys)), variance = rep(0, length(keys)))
  })
  names(effects) = vapply(groups, paste, collapse = ":", character(1))
  offset = stats::model.offset(frame)
  if (is.null(offset)) offset = rep(0, nrow(frame))
  if (any(!is.finite(offset))) stop("Offsets must be finite.")
  list(design = design, response = response, weights = weights, offset = offset,
       effects = effects, levels = levels, terms = fixed.terms, xlevels = xlevels,
       contrasts = contrasts, columns = colnames(design), center = center, scale = scale)
}

.re_total <- function(effects, component, count) {
  Reduce(`+`, lapply(effects, function(effect) effect[[component]][effect$index]),
         init = rep(0, count))
}

.re_objective <- function(fixed, effects, prepared, method, prior.var, dispersion, p) {
  count = length(fixed)
  eta = fixed + prepared$offset + .re_total(effects, "mean", count)
  variance = .re_total(effects, "variance", count)
  value = sum(.re_moments(eta, variance, prepared$response, prepared$weights, p)$loss)
  for (position in seq_along(effects)) {
    effect = effects[[position]]
    value = value + .re_penalty(effect$mean, effect$variance, method,
                               dispersion / (2 * prior.var[position]), prior.var[position])$loss
  }
  value
}

.re_update <- function(fixed, effects, prepared, method, prior.var, dispersion, p, maxit) {
  count = length(fixed)
  stochastic = method %in% c("vb", "ad_hoc")
  for (position in seq_along(effects)) {
    effect = effects[[position]]
    size = length(effect$mean)
    eta = fixed + prepared$offset + .re_total(effects, "mean", count) - effect$mean[effect$index]
    variance = .re_total(effects, "variance", count) - effect$variance[effect$index]
    aggregate = function(value) as.numeric(rowsum(value, effect$index, reorder = FALSE))
    upper = 2 - p
    lower = 1 - p
    first = aggregate(prepared$weights * exp(upper * eta + upper^2 * variance / 2))
    second = if (p == 1) aggregate(prepared$weights * prepared$response) else
      aggregate(prepared$weights * prepared$response * exp(lower * eta + lower^2 * variance / 2))
    evaluate = function(parameters, gradient = FALSE) {
      mean = parameters[seq_len(size)]
      var = if (stochastic) exp(parameters[size + seq_len(size)]) else rep(0, size)
      positive = first * exp(upper * mean + upper^2 * var / 2)
      negative = if (p == 1) second else second * exp(lower * mean + lower^2 * var / 2)
      penalty = .re_penalty(mean, var, method, dispersion / (2 * prior.var[position]), prior.var[position])
      loss = if (p == 1) positive - second * mean else positive / upper - negative / lower
      if (!gradient) return(sum(loss) + penalty$loss)
      derivative = positive - negative + penalty$mean
      if (stochastic)
        derivative = c(derivative, ((upper * positive - lower * negative) / 2 + penalty$variance) * var)
      derivative
    }
    parameters = c(effect$mean, if (stochastic) log(effect$variance))
    result = stats::optim(parameters, evaluate, function(value) evaluate(value, TRUE),
                          method = "L-BFGS-B", lower = c(rep(-30, size), if (stochastic) rep(-20, size)),
                          upper = c(rep(30, size), if (stochastic) rep(5, size)),
                          control = list(maxit = maxit, factr = 1e7))
    if (result$value <= evaluate(parameters)) {
      effect$mean = result$par[seq_len(size)]
      effect$variance = if (stochastic) exp(result$par[size + seq_len(size)]) else rep(0, size)
    }
    effect$optimizer = result$convergence
    effects[[position]] = effect
  }
  effects
}

#' Neural random-effects embeddings and gradient-boosting random intercepts
#'
#' Fit log-link Poisson or Tweedie models using Gaussian random-effects
#' embeddings or random intercepts and Richman and Wuthrich's objectives.
#' See the learning-random-effects vignette for equations and limitations.
#'
#' @param formula Two-sided formula with one random intercept or two nested
#'   random intercepts, for example y ~ x + (1 | cluster / branch).
#' @param data Data frame containing the model variables. Missing values fail.
#' @param weights Positive exposure weights, evaluated in data. The response is
#'   a rate: use claim counts divided by exposure for frequency models.
#' @param method One of map, vb, ad_hoc or none.
#' @param p Variance power: 1 for Poisson, or strictly between 1 and 2 for Tweedie.
#' @param prior.var Positive Gaussian prior variance, scalar or one per grouping
#'   term (outermost first). This is a tuning parameter, not estimated.
#' @param dispersion Positive fixed dispersion, determining regularization strength.
#' @param seed Nonnegative integer seed. The caller's RNG state is restored.
#' @param maxiter Maximum training epochs for embeddings, or alternating
#'   learner/random-effect updates for additive models.
#' @param epsilon Relative objective convergence tolerance.
#' @param control Named learner controls. Embedding defaults: hidden=c(20,15,10),
#'   batch_size=1024, learning_rate=0.001, mc_samples=1, monitor_samples=8,
#'   initial.sd=0.01, patience=20, penalized=TRUE. Additive neural controls:
#'   size, maxit, rang, MaxNWts. Boosting controls: nrounds, eta, max_depth,
#'   min_child_weight, subsample, colsample_bytree, lambda, alpha, max_bin.
#' @param architecture Interacting embedding concatenation (default), hierarchical
#'   embedding summation, recurrent processing, Transformer attention, or the
#'   scalar additive model. RNN, hierarchical and Transformer require nested terms.
#' @param embedding.dim Positive embedding dimension, common to grouping terms.
#' @param verbose Report objective values at each iteration.
#' @return An object inheriting from learningRE, with the trained learner,
#'   effect means and variances, fitted values, exposure weights, response,
#'   convergence history, preprocessing and reproducibility information.
#' @details The default neural model concatenates multidimensional embeddings
#'   with the covariates before configurable tanh hidden layers. Hierarchical,
#'   RNN and Transformer variants follow the supplied paper's network structures.
#'   Embedding coordinates are not scale-identified separately from the network
#'   weights, which are not regularized. In the interacting and hierarchical
#'   architectures, shrinking embeddings while increasing first-layer weights
#'   can preserve predictions and reduce the MAP penalty. Treat prior.var as a
#'   tuning parameter, not an interpretable or estimated variance component.
#'   Joint minibatch Adam optimization uses Gaussian reparameterization for VB
#'   and ad-hoc fitting. Fixed-noise Monte Carlo monitoring selects the best epoch;
#'   patience counts epochs without meaningful monitored improvement. This is
#'   training-objective monitoring, not held-out validation. Checkpoint arrays
#'   can be saved using saveRDS, without retaining live Torch pointers.
#'   Embedding \code{control$penalized} defaults to TRUE for every term; set
#'   the outermost term to FALSE when matching the reference setup.
#'   architecture='additive' retains nnet's scalar random-intercept model.
#'   Boosting uses CPU XGBoost histogram trees with custom expected-loss
#'   gradients, sparse fixed-effect inputs and one thread. Random effects are
#'   updated by bounded L-BFGS-B. Mean bounds are [-30,30]; stochastic
#'   log-variance bounds are [-20,5]. The returned boundary flag identifies
#'   estimates close to these numerical safeguards. Variational and ad-hoc
#'   objectives integrate Gaussian effects analytically only for scalar additive
#'   models. Interacting predictions use seeded Monte Carlo if marginal=TRUE.
#'   No automatic validation split, hyperparameter selection or balance correction
#'   is performed. See the vignette for objectives and backend differences.
#'
#'   Neural control defaults are size=10, maxit=50, rang=0.1, MaxNWts=10000.
#'   Boosting defaults are nrounds=10, eta=0.05, max_depth=4,
#'   min_child_weight=1, subsample=1, colsample_bytree=1, lambda=1, alpha=0,
#'   max_bin=256. nrounds is the number of additional trees per outer iteration.
#' @references Richman, R. and Wuthrich, M.V. (2024). High-cardinality
#'   categorical covariates in network regressions. Japanese Journal of
#'   Statistics and Data Science 7, 921-965. doi:10.1007/s42081-024-00243-4.
#' @examples
#' set.seed(12)
#' exampleData = data.frame(x = runif(80), cluster = rep(letters[1:8], each = 10))
#' exampleData$exposure = 1
#' exampleData$y = rpois(80, exp(exampleData$x))
#' if (requireNamespace("nnet", quietly = TRUE)) {
#'   fit = neuralRE(y ~ x + (1 | cluster), exampleData, weights = exposure,
#'                  architecture = "additive", maxiter = 2, epsilon = 0.1)
#'   head(predict(fit, exampleData))
#'   ranef(fit)
#' }
neuralRE <- function(formula, data, weights, method = c("map", "vb", "ad_hoc", "none"),
                     p = 1, prior.var = 1, dispersion = 1, seed = 1L,
                     maxiter = 200L, epsilon = 1e-5, control = list(), verbose = FALSE,
                     architecture = c("interacting", "hierarchical", "rnn", "transformer", "additive"),
                     embedding.dim = 2L) {
  exposure = if (missing(weights)) rep(1, nrow(data)) else eval(substitute(weights), data, parent.frame())
  architecture = match.arg(architecture)
  if (architecture != "additive")
    return(.re_embedding_fit(formula, data, exposure, match.arg(method), p, prior.var, dispersion,
          seed, maxiter, epsilon, control, verbose, architecture, embedding.dim, match.call()))
  .re_fit(formula, data, exposure, match.arg(method), p, prior.var, dispersion,
          seed, maxiter, epsilon, control, verbose, "neural", match.call())
}

#' @rdname neuralRE
boostingRE <- function(formula, data, weights, method = c("map", "vb", "ad_hoc", "none"),
                       p = 1, prior.var = 1, dispersion = 1, seed = 1L,
                       maxiter = 20L, epsilon = 1e-5, control = list(), verbose = FALSE) {
  exposure = if (missing(weights)) rep(1, nrow(data)) else eval(substitute(weights), data, parent.frame())
  .re_fit(formula, data, exposure, match.arg(method), p, prior.var, dispersion,
          seed, maxiter, epsilon, control, verbose, "boosting", match.call())
}

.re_fit <- function(formula, data, weights, method, p, prior.var, dispersion,
                    seed, maxiter, epsilon, control, verbose, engine, call) {
  dependency = if (engine == "neural") "nnet" else "xgboost"
  if (!requireNamespace(dependency, quietly = TRUE))
    stop("Install the optional package '", dependency, "' to fit this model.")
  .re_positive(maxiter, "maxiter", TRUE)
  .re_positive(epsilon, "epsilon")
  .re_positive(dispersion, "dispersion")
  if (!is.numeric(p) || length(p) != 1L || !is.finite(p) || p < 1 || p >= 2)
    stop("p must be 1 (Poisson) or strictly between 1 and 2 (Tweedie).")
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 0 || seed > .Machine$integer.max || seed != floor(seed))
    stop("seed must be a nonnegative integer.")
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose))
    stop("verbose must be TRUE or FALSE.")
  prepared = .re_prepare(formula, data, weights, engine)
  effects = prepared$effects
  if (!is.numeric(prior.var) || !length(prior.var) %in% c(1L, length(effects)) ||
      any(!is.finite(prior.var) | prior.var <= 0))
    stop("prior.var must be positive, with length one or the number of grouping terms.")
  prior.var = rep(prior.var, length.out = length(effects))
  stochastic = method %in% c("vb", "ad_hoc")
  if (stochastic) for (position in seq_along(effects))
    effects[[position]]$variance[] = prior.var[position]
  had.seed = exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old.seed = if (had.seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  old.kind = RNGkind()
  on.exit({
    do.call(RNGkind, as.list(old.kind))
    if (had.seed) assign(".Random.seed", old.seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  if (getRversion() >= "3.6.0")
    set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  else set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion")
  count = length(prepared$response)
  intercept = log(sum(weights * prepared$response) / sum(weights * exp(prepared$offset)))
  fixed = rep(intercept, count)
  learner = NULL
  if (engine == "neural") {
    control = .re_control(control, list(size = 10L, maxit = 50L, rang = 0.1, MaxNWts = 10000L))
    for (name in c("size", "maxit", "MaxNWts")) .re_positive(control[[name]], name, TRUE)
    .re_positive(control$rang, "rang")
    learner = nnet::nnet(prepared$design, fixed, size = control$size, linout = TRUE,
                         maxit = 0, rang = control$rang, MaxNWts = control$MaxNWts, trace = FALSE)
    learner$wts[length(learner$wts) - control$size:0] = c(intercept, rep(0, control$size))
    fixed = as.numeric(stats::predict(learner, prepared$design))
  } else {
    control = .re_control(control, list(nrounds = 10L, eta = 0.05, max_depth = 4L,
                         min_child_weight = 1, subsample = 1, colsample_bytree = 1,
                         lambda = 1, alpha = 0, max_bin = 256L))
    for (name in c("nrounds", "max_depth", "max_bin")) .re_positive(control[[name]], name, TRUE)
    for (name in c("eta", "subsample", "colsample_bytree")) {
      .re_positive(control[[name]], name)
      if (control[[name]] > 1) stop(name, " must not exceed 1.")
    }
    for (name in c("min_child_weight", "lambda", "alpha"))
      if (!is.numeric(control[[name]]) || length(control[[name]]) != 1L ||
          !is.finite(control[[name]]) || control[[name]] < 0)
        stop(name, " must be a finite nonnegative number.")
    training = xgboost::xgb.DMatrix(prepared$design, label = prepared$response, nthread = 1)
    parameters = c(control[setdiff(names(control), "nrounds")],
                   list(tree_method = "hist", nthread = 1L,
                        base_score = 0, seed = seed, disable_default_eval_metric = 1))
  }
  history = .re_objective(fixed, effects, prepared, method, prior.var, dispersion, p)
  if (!is.finite(history)) stop("Initial objective is non-finite; rescale offsets or prior variances.")
  converged = FALSE
  for (iteration in seq_len(maxiter)) {
    mean = .re_total(effects, "mean", count)
    variance = .re_total(effects, "variance", count)
    if (engine == "neural") {
      moments = .re_moments(fixed + prepared$offset + mean, variance,
                             prepared$response, weights, p)
      working.weights = pmax(moments$curvature, 1e-12)
      target = fixed - pmax(-5, pmin(5, moments$gradient / working.weights))
      candidate = nnet::nnet(prepared$design, target, weights = working.weights,
                              size = control$size, linout = TRUE, Wts = learner$wts,
                              maxit = control$maxit, MaxNWts = control$MaxNWts, trace = FALSE)
      old.objective = tail(history, 1)
      candidate.weights = candidate$wts
      for (fraction in 2^-(0:20)) {
        candidate$wts = learner$wts + fraction * (candidate.weights - learner$wts)
        prediction = as.numeric(stats::predict(candidate, prepared$design))
        objective = .re_objective(prediction, effects, prepared, method, prior.var, dispersion, p)
        if (is.finite(objective) && objective <= old.objective) {
          learner = candidate
          fixed = prediction
          break
        }
      }
    } else {
      xgboost::setinfo(training, "base_margin", intercept + prepared$offset + mean)
      objective = function(preds, dtrain) {
        moments = .re_moments(preds, variance, prepared$response, weights, p)
        list(grad = moments$gradient, hess = pmax(moments$curvature, 1e-12))
      }
      candidate = xgboost::xgb.train(params = parameters, data = training,
                        nrounds = control$nrounds, obj = objective, xgb_model = learner, verbose = 0)
      prediction = intercept + as.numeric(stats::predict(candidate, prepared$design, outputmargin = TRUE))
      value = .re_objective(prediction, effects, prepared, method, prior.var, dispersion, p)
      if (is.finite(value) && value <= tail(history, 1)) {
        learner = candidate
        fixed = prediction
      }
    }
    effects = .re_update(fixed, effects, prepared, method, prior.var, dispersion, p, 100L)
    value = .re_objective(fixed, effects, prepared, method, prior.var, dispersion, p)
    history = c(history, value)
    if (verbose) message("Iteration ", iteration, ": objective = ", signif(value, 8))
    change = abs(diff(tail(history, 2))) / (1 + abs(history[length(history) - 1L]))
    if (change < epsilon) {
      converged = TRUE
      break
    }
  }
  if (!converged) warning("Maximum outer iterations reached; inspect history and increase maxiter.")
  boundary = any(vapply(effects, function(effect) any(abs(effect$mean) > 29.99) ||
                        (stochastic && any(log(effect$variance) < -19.99 | log(effect$variance) > 4.99)), logical(1)))
  if (boundary) warning("A random-effect estimate reached a numerical bound; inspect boundary and ranef().")
  link = fixed + prepared$offset + .re_total(effects, "mean", count)
  structure(list(call = call, formula = formula, engine = engine, method = method, p = p,
       prior.var = prior.var, dispersion = dispersion, learner = learner,
       intercept = if (engine == "boosting") intercept else 0,
       effects = effects, terms = prepared$terms, xlevels = prepared$xlevels,
       contrasts = prepared$contrasts, columns = prepared$columns, levels = prepared$levels,
       center = prepared$center, scale = prepared$scale, fitted.values = exp(link),
       linear.predictors = link, prior.weights = weights, y = prepared$response,
       history = data.frame(iteration = 0:iteration, objective = history),
       iter = iteration, Converged = converged, boundary = boundary, control = control,
       reproducibility = list(seed = seed, RNGkind = RNGkind(), R = R.version.string,
         backend = dependency, backend.version = as.character(utils::packageVersion(dependency)),
         Matrix.version = as.character(utils::packageVersion("Matrix")),
         nthread = if (engine == "boosting") 1L else NA_integer_)),
       class = c(if (engine == "neural") "neuralRE" else "boostingRE", "learningRE"))
}

#' Predict from neural-network or boosting random-intercept models
#' @param object A fitted learningRE model.
#' @param newdata Prediction data. Omit for training predictions.
#' @param type response (rate) or link (log rate).
#' @param re.form NULL includes known effects; NA excludes all effects.
#' @param marginal If TRUE, integrate Gaussian uncertainty (including the prior
#'   for unseen groups). If FALSE, use effect means, with zero for unseen groups.
#' @param nsim Positive Monte Carlo sample count for marginal embedding predictions.
#' @param seed Prediction seed for reproducible embedding integration.
#' @param ... Unused.
#' @return A numeric prediction vector. link is the logarithm of the returned
#'   rate, including the half-variance adjustment when marginal is TRUE.
predict.learningRE <- function(object, newdata = NULL, type = c("response", "link"),
                                re.form = NULL, marginal = FALSE, nsim = 100L,
                                seed = object$reproducibility$seed, ...) {
  if (identical(object$engine, "embedding"))
    return(.re_embedding_predict(object, newdata, type, re.form, marginal, nsim, seed))
  type = match.arg(type)
  if (!is.null(re.form) && !(length(re.form) == 1L && is.na(re.form)))
    stop("re.form must be NULL or NA.")
  if (!is.logical(marginal) || length(marginal) != 1L || is.na(marginal))
    stop("marginal must be TRUE or FALSE.")
  if (is.null(newdata)) {
    count = length(object$y)
    mean = .re_total(object$effects, "mean", count)
    link = object$linear.predictors
    if (!is.null(re.form)) link = link - mean
    variance = if (is.null(re.form)) .re_total(object$effects, "variance", count) else
      rep(sum(object$prior.var), count)
  } else {
    newdata = as.data.frame(newdata)
    if (!nrow(newdata)) return(numeric())
    frame = stats::model.frame(object$terms, newdata, xlev = object$xlevels, na.action = stats::na.fail)
    design = Matrix::sparse.model.matrix(object$terms, frame, contrasts.arg = object$contrasts)
    if (identical(object$columns, ".constant")) {
      design = Matrix::Matrix(1, nrow = nrow(newdata), ncol = 1, sparse = TRUE)
      colnames(design) = ".constant"
    }
    design = design[, object$columns, drop = FALSE]
    if (any(!is.finite(design@x))) stop("The prediction design must contain finite values.")
    if (object$engine == "neural") {
      design = sweep(sweep(as.matrix(design), 2, object$center), 2, object$scale, "/")
      link = as.numeric(stats::predict(object$learner, design))
    } else {
      link = if (is.null(object$learner)) rep(0, nrow(newdata)) else
        as.numeric(stats::predict(object$learner, design, outputmargin = TRUE))
      link = link + object$intercept
    }
    offset = stats::model.offset(frame)
    if (!is.null(offset)) link = link + offset
    variance = rep(0, nrow(newdata))
    for (position in seq_along(object$effects)) {
      effect = object$effects[[position]]
      index = if (is.null(re.form)) match(.re_key(newdata, effect$variables, object$levels), effect$keys) else
        rep(NA_integer_, nrow(newdata))
      known = !is.na(index)
      link[known] = link[known] + effect$mean[index[known]]
      variance = variance + ifelse(known, effect$variance[index], object$prior.var[position])
    }
  }
  if (marginal) link = link + variance / 2
  if (type == "link") link else exp(link)
}

fitted.learningRE <- function(object, ...) object$fitted.values

weights.learningRE <- function(object, ...) object$prior.weights

ranef.learningRE <- function(object, ...) {
  lapply(object$effects, function(effect) {
    result = effect$labels
    if (identical(object$engine, "embedding")) {
      for (coordinate in seq_len(object$embedding.dim)) {
        result[[paste0("U", coordinate)]] = effect$mean[, coordinate]
        result[[paste0("sd", coordinate)]] = if (object$method %in% c("vb", "ad_hoc"))
          sqrt(effect$variance[, coordinate]) else NA_real_
      }
    } else {
      result$U = effect$mean
      result$sd = if (object$method %in% c("vb", "ad_hoc")) sqrt(effect$variance) else NA_real_
    }
    result
  })
}

print.learningRE <- function(x, ...) {
  if (identical(x$engine, "embedding"))
    cat("Neural random-effects embeddings:", x$architecture, " Dimension:", x$embedding.dim, "\n")
  else cat(if (x$engine == "neural") "Neural-network" else "Gradient-boosting", "random-intercept model\n")
  cat("Method:", x$method, " Power:", x$p, " Observations:", length(x$y), "\n")
  cat("Iterations:", x$iter, " Converged:", x$Converged, " Boundary:", x$boundary, "\n")
  invisible(x)
}

summary.learningRE <- function(object, ...) {
  print(object)
  cat("Final objective:", tail(object$history$objective, 1), "\n")
  cat("Exposure-weighted observed rate:", stats::weighted.mean(object$y, object$prior.weights), "\n")
  cat("Exposure-weighted fitted rate:", stats::weighted.mean(fitted(object), object$prior.weights), "\n")
  invisible(object)
}