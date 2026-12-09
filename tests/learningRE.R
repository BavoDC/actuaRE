library(actuaRE)

moments = getFromNamespace(".re_moments", "actuaRE")
penalty = getFromNamespace(".re_penalty", "actuaRE")
eta = c(-0.4, 0.2, 0.8)
variance = c(0.1, 0.3, 0.2)
response = c(0, 1, 2)
exposure = c(0.5, 2, 1)
step = 1e-6
for (power in c(1, 1.5, 1.9)) {
  value = moments(eta, variance, response, exposure, power)
  numerical = (moments(eta + step, variance, response, exposure, power)$loss -
                 moments(eta - step, variance, response, exposure, power)$loss) / (2 * step)
  stopifnot(max(abs(numerical - value$gradient)) < 1e-6)
  numerical = (moments(eta, variance + step, response, exposure, power)$loss -
                 moments(eta, variance - step, response, exposure, power)$loss) / (2 * step)
  stopifnot(max(abs(numerical - value$variance.gradient)) < 1e-6)
}
stopifnot(isTRUE(all.equal(moments(log(2), 0, 3, 4, 1)$gradient, -4)))
for (method in c("map", "vb", "ad_hoc")) {
  value = penalty(eta, variance, method, 2, 0.4)
  numerical = (penalty(eta, variance + step, method, 2, 0.4)$loss -
                 penalty(eta, variance - step, method, 2, 0.4)$loss) / (2 * step)
  stopifnot(abs(numerical - sum(value$variance)) < 1e-6)
}

set.seed(430)
exampleData = data.frame(x = runif(80), cluster = rep(letters[1:8], each = 10),
                         branch = rep(rep(c("a", "b"), each = 5), 8),
                         exposure = runif(80, 0.5, 2), category = factor(rep(c("A", "B"), 40)))
exampleData$y = rpois(80, exampleData$exposure * exp(0.3 + exampleData$x)) / exampleData$exposure
fails = function(expression) inherits(tryCatch(force(expression), error = identity), "error")
for (engine in c("nnet", "xgboost")) {
  if (!requireNamespace(engine, quietly = TRUE)) next
  fitFunction = if (engine == "nnet") function(...) neuralRE(..., architecture = "additive") else boostingRE
  control = if (engine == "nnet") list(size = 3, maxit = 15) else list(nrounds = 2, max_depth = 2)
  for (power in c(1, 1.5)) for (method in c("map", "vb", "ad_hoc", "none")) {
    oldSeed = .Random.seed
    fit = suppressWarnings(fitFunction(y ~ x + category + (1 | cluster / branch),
                 exampleData, weights = exposure, method = method, p = power,
                 seed = 12, maxiter = 3, control = control))
    stopifnot(identical(oldSeed, .Random.seed), all(is.finite(fitted(fit))),
               all(diff(fit$history$objective) <= 1e-6),
               max(abs(predict(fit, exampleData) - fitted(fit))) < 1e-6,
               max(abs(exp(predict(fit, exampleData, type = "link")) - fitted(fit))) < 1e-6,
               isTRUE(all.equal(weights(fit), exampleData$exposure)),
               length(ranef(fit)) == 2, nrow(ranef(fit)[[2]]) == 16)
    repeated = suppressWarnings(fitFunction(y ~ x + category + (1 | cluster / branch),
                 exampleData, weights = exposure, method = method, p = power,
                 seed = 12, maxiter = 3, control = control))
    stopifnot(identical(fitted(fit), fitted(repeated)), identical(fit$history, repeated$history))
    heldout = exampleData[1:3, ]
    heldout$cluster = "unseen"
    stopifnot(isTRUE(all.equal(predict(fit, heldout), predict(fit, heldout, re.form = NA))),
               all(predict(fit, heldout, marginal = TRUE) > predict(fit, heldout)),
               isTRUE(all.equal(predict(fit, exampleData, marginal = TRUE), predict(fit, marginal = TRUE))))
    heldout = exampleData[1:3, ]
    heldout$branch = "newbranch"
    knownMean = ranef(fit)[[1]]$U[match(heldout$cluster, ranef(fit)[[1]]$cluster)]
    stopifnot(max(abs(predict(fit, heldout, type = "link") -
                 predict(fit, heldout, type = "link", re.form = NA) - knownMean)) < 1e-6)
    restored = unserialize(serialize(fit, NULL))
    stopifnot(isTRUE(all.equal(predict(fit, exampleData), predict(restored, exampleData))))
    stopifnot(length(predict(fit, exampleData[FALSE, ])) == 0)
  }
  fit = suppressWarnings(fitFunction(y ~ x + offset(log(exposure)) + (1 | cluster),
                    exampleData, maxiter = 2, control = control))
  stopifnot(max(abs(predict(fit, exampleData) - fitted(fit))) < 1e-6)
  fit = suppressWarnings(fitFunction(y ~ 1 + (1 | cluster), exampleData, maxiter = 2, control = control))
  stopifnot(max(abs(predict(fit, exampleData) - fitted(fit))) < 1e-6)
  stopifnot(fails(fitFunction(y ~ x + (x | cluster), exampleData)),
             fails(fitFunction(y ~ x + (1 | cluster) + (1 | branch), exampleData)),
             fails(fitFunction(y ~ x + (1 | cluster), exampleData, weights = 0)),
             fails(fitFunction(y ~ cluster + (1 | cluster), exampleData)),
             fails(fitFunction(y ~ x + (1 | cluster), exampleData, p = 2)),
             fails(fitFunction(y ~ x + (1 | cluster), exampleData, control = list(unknown = 1))))
}

prepare = getFromNamespace(".re_prepare", "actuaRE")
update = getFromNamespace(".re_update", "actuaRE")
prepared = prepare(y ~ 1 + (1 | cluster), exampleData, exampleData$exposure, "neural")
updated = update(rep(0, nrow(exampleData)), prepared$effects, prepared, "map", 1, 1, 1, 200)
for (position in seq_along(updated[[1]]$mean)) {
  selected = prepared$effects[[1]]$index == position
  observed = sum(exampleData$exposure[selected] * exampleData$y[selected])
  volume = sum(exampleData$exposure[selected])
  root = uniroot(function(value) volume * exp(value) - observed + value, c(-30, 30), tol = 1e-10)$root
  stopifnot(abs(root - updated[[1]]$mean[position]) < 1e-4)
}

if (requireNamespace("torch", quietly = TRUE)) {
  runtime = tryCatch({torch::torch_tensor(0); TRUE}, error = function(error) FALSE)
  if (runtime) {
    set.seed(91)
    control = list(hidden = c(5, 3), batch_size = 16, learning_rate = 0.01)
    for (architecture in c("interacting", "hierarchical", "rnn", "transformer"))
      for (method in c("map", "vb", "ad_hoc", "none")) {
        oldSeed = .Random.seed
        oldTorch = as.array(torch::torch_get_rng_state())
        oldThreads = torch::torch_get_num_threads()
        fit = neuralRE(y ~ x + category + (1 | cluster / branch), exampleData,
              weights = exposure, architecture = architecture, method = method,
              embedding.dim = 2, maxiter = 3, seed = 12, control = control)
        stopifnot(identical(oldSeed, .Random.seed),
                   identical(oldTorch, as.array(torch::torch_get_rng_state())),
                   identical(oldThreads, torch::torch_get_num_threads()),
                   max(abs(fitted(fit) - predict(fit, exampleData))) < 1e-5,
                   all(is.finite(fit$history$objective)),
                   all(c("U1", "U2", "sd1", "sd2") %in% names(ranef(fit)[[1]])))
        repeated = neuralRE(y ~ x + category + (1 | cluster / branch), exampleData,
              weights = exposure, architecture = architecture, method = method,
              embedding.dim = 2, maxiter = 3, seed = 12, control = control)
        stopifnot(identical(fitted(fit), fitted(repeated)), identical(fit$history, repeated$history))
        restored = unserialize(serialize(fit, NULL))
        stopifnot(identical(predict(fit, exampleData), predict(restored, exampleData)))
        future = exampleData[1:4, ]
        future$cluster = "unknown"
        stopifnot(all(is.finite(predict(fit, future, marginal = TRUE, nsim = 5))),
                   identical(predict(fit, future, marginal = TRUE, nsim = 5),
                             predict(fit, future, marginal = TRUE, nsim = 5)),
                   max(abs(predict(fit, future) - predict(fit, future, re.form = NA))) < 1e-5)
        stopifnot(identical(oldSeed, .Random.seed),
                   identical(oldTorch, as.array(torch::torch_get_rng_state())),
                   all(is.finite(predict(fit, exampleData[c("x", "category")], re.form = NA))))
      }
    slopes = expand.grid(x = seq(-1, 1, length.out = 30), cluster = c("a", "b"))
    slopes$y = exp(ifelse(slopes$cluster == "a", 2, -2) * slopes$x)
    fit = neuralRE(y ~ x + (1 | cluster), slopes, prior.var = 10,
          maxiter = 300, seed = 12, control = list(hidden = c(8, 6), batch_size = 60,
          learning_rate = 0.02, patience = 60))
    future = expand.grid(x = c(-0.8, 0.8), cluster = c("a", "b"))
    predicted = predict(fit, future)
    stopifnot(predicted[2] - predicted[1] > 1, predicted[4] - predicted[3] < -1,
               sqrt(mean((fitted(fit) - slopes$y)^2)) / mean(slopes$y) < 0.1)
    for (method in c("map", "vb", "ad_hoc", "none")) {
      fit = neuralRE(y ~ x + (1 | cluster), exampleData, p = 1.5,
            method = method, maxiter = 2, control = control)
      stopifnot(all(is.finite(fitted(fit))))
    }
    exampleData$detail = rep(1:2, 40)
    fit = neuralRE(y ~ x + (1 | cluster / branch / detail), exampleData,
          architecture = "rnn", control = control, maxiter = 2)
    stopifnot(length(ranef(fit)) == 3)
    fit = neuralRE(y ~ x + (1 | cluster) + (1 | category), exampleData,
          control = control, maxiter = 2)
    stopifnot(length(ranef(fit)) == 2)
    stopifnot(fails(neuralRE(y ~ x + (1 | cluster) + (1 | category), exampleData,
                            architecture = "rnn", maxiter = 1)),
               fails(neuralRE(y ~ x + (1 | cluster), exampleData, embedding.dim = 1,
                              architecture = "transformer", maxiter = 1)))
    scope = getFromNamespace(".re_embedding_scope", "actuaRE")
    factory = getFromNamespace(".re_embedding_module", "actuaRE")
    objective = getFromNamespace(".re_embedding_loss", "actuaRE")
    cleanup = scope(12)
    model = factory(1, c(2), 2, c(4), "interacting", TRUE, 0.2, 0)
    indices = list(torch::torch_tensor(c(1L, 1L, 2L), dtype = torch::torch_long()))
    weights = c(1, 3, 2)
    for (method in c("map", "vb", "ad_hoc", "none")) {
      loss = objective(model, torch::torch_zeros(c(3, 1)), indices,
           torch::torch_zeros(3), torch::torch_tensor(weights), torch::torch_zeros(3),
           list(torch::torch_tensor(c(4, 4, 2))), 1, method, 0.3, 1, TRUE, 1,
           method %in% c("vb", "ad_hoc"))
      expected = sum(weights) + penalty(as.array(model$means[[1]]$weight),
           matrix(0.2^2, 2, 2), method, 1 / (2 * 0.3), 0.3)$loss
      stopifnot(abs(as.numeric(loss) * 3 - expected) < 1e-5)
    }
    cleanup()
  }
}
