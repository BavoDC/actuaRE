\name{neuralRE}
\alias{neuralRE}
\alias{boostingRE}
\alias{learningRE}
\alias{fitted.learningRE}
\alias{weights.learningRE}
\alias{ranef.learningRE}
\alias{print.learningRE}
\alias{summary.learningRE}
\title{Neural Random-Effects Embeddings and Gradient-Boosting Random Intercepts}
\description{Fit log-link Poisson or Tweedie models using the random-effects
regularization objectives of Richman and Wuthrich (2024). The default neural
model uses jointly trained multidimensional embeddings through \pkg{torch}.
The scalar additive network uses \pkg{nnet}; CPU histogram boosting uses
\pkg{xgboost}. These backends are optional dependencies.}
\usage{
neuralRE(formula, data, weights, method = c("map", "vb", "ad_hoc", "none"),
         p = 1, prior.var = 1, dispersion = 1, seed = 1L,
         maxiter = 200L, epsilon = 1e-5, control = list(), verbose = FALSE,
         architecture = c("interacting", "hierarchical", "rnn", "transformer", "additive"),
         embedding.dim = 2L)

boostingRE(formula, data, weights, method = c("map", "vb", "ad_hoc", "none"),
           p = 1, prior.var = 1, dispersion = 1, seed = 1L,
           maxiter = 20L, epsilon = 1e-5, control = list(), verbose = FALSE)

\method{fitted}{learningRE}(object, ...)
\method{weights}{learningRE}(object, ...)
\method{ranef}{learningRE}(object, ...)
\method{print}{learningRE}(x, ...)
\method{summary}{learningRE}(object, ...)
}
\arguments{
\item{formula}{Two-sided formula, e.g. \code{y ~ x + (1 | cluster / branch)}.
For embedding models, each grouping term specifies a trainable embedding.
The interacting architecture also allows separate, non-nested categorical
terms; the hierarchy-specific variants require nested terms and can use more
than two levels. Scalar additive models support one or two nested intercepts.
Random slopes are not supported. Grouping variables must not also enter the
fixed predictor.}
\item{data}{Data frame containing the model variables. Missing values fail.}
\item{weights}{Positive exposure weights, evaluated in \code{data}. Defaults
to unit exposure. Supply a rate response, not an unadjusted total.}
\item{method}{\code{"map"}, \code{"vb"}, \code{"ad_hoc"} or \code{"none"}.}
\item{p}{Variance power: 1 for Poisson, or strictly between 1 and 2 for Tweedie.}
\item{prior.var}{Positive Gaussian prior variance, scalar or one value per
grouping term, outermost first. Fixed by the user, not estimated.}
\item{dispersion}{Positive fixed dispersion; default 1. Changes the relative
strength of the Gaussian regularizer. Standard Poisson likelihood uses 1.}
\item{seed}{Nonnegative integer seed. The caller's RNG kind and state are restored.}
\item{maxiter}{Maximum epochs for embedding networks, or alternating
learner/random-effect updates for scalar additive models.}
\item{epsilon}{Relative objective improvement tolerance. For embedding networks
this defines meaningful progress for the patience rule; for additive models
it defines the outer stopping tolerance.}
\item{control}{Named learner controls; see Details. Unrecognized names fail.}
\item{verbose}{Report objective values at each iteration.}
\item{architecture}{\code{"interacting"} concatenates embeddings with contract
covariates before hidden layers; \code{"hierarchical"} sums hierarchical
embeddings first; \code{"rnn"} processes the hierarchy with a recurrent layer;
\code{"transformer"} uses self-attention and residual feed-forward processing.
\code{"additive"} selects scalar random intercepts outside the network.}
\item{embedding.dim}{Common positive embedding dimension. Transformers need at least 2.}
\item{object, x}{A fitted model.}
\item{...}{Unused.}
}
\details{
The default neural model generalizes the vignette's scalar \eqn{U_j} to
\eqn{\boldsymbol{U}_j\in R^d} and models
\deqn{\log E[Y_{ijt}|\boldsymbol{U}_j]=f_\theta(x_{ijt},\boldsymbol{U}_j).}
Embedding coordinates interact with contract covariates inside the network;
they are not additive log-rate shifts or directly exponentiable relativities.
The embedding scale is not separately identified from the network weights,
which are not regularized. In the interacting and hierarchical architectures,
shrinking embeddings while increasing first-layer weights can preserve
predictions and reduce the MAP penalty. Treat \code{prior.var} as a tuning
parameter, not an interpretable or estimated variance component.
Nested models use separate vectors for each level. The hierarchical, recurrent
and Transformer processing follows the structures in the authors' reference
network definitions. CPU Torch and Adam are used instead of Keras and Nadam;
the authors' data splits, validation checkpoints and ensembles are not reproduced.

Boosting and \code{architecture="additive"} retain scalar additive effects:
\deqn{\log E[Y_{ijt}|U_j]=f_\theta(x_{ijt})+U_j.}
Offsets in the formula are added on the log scale. In rate models exposure
belongs in \code{weights}; do not also include its logarithm as an offset.
Nested models add a separate independent \eqn{U_{jk}}.

Let \eqn{\ell_p(y,\zeta)} be half the unit deviance, up to data-only terms,
\eqn{\phi} be \code{dispersion} and \eqn{\tau^2} be \code{prior.var}.
For Poisson it is \eqn{\exp(\zeta)-y\zeta}; for Tweedie it is
\eqn{\exp((2-p)\zeta)/(2-p)-y\exp((1-p)\zeta)/(1-p)}.
MAP minimizes \eqn{\sum w\ell_p+\phi\sum_j U_j^2/(2\tau^2)};
for embeddings replace \eqn{U_j^2} by the sum of squared coordinates and
evaluate the loss at the interacting network predictor.
The prior is counted once per group, not once per record.

VB uses independent \eqn{q(U_j)=N(m_j,s_j^2)} and minimizes the expected
weighted loss plus
\eqn{\phi\sum_j[m_j^2+s_j^2-\tau^2-\tau^2\log(s_j^2/\tau^2)]/(2\tau^2)}.
The ad-hoc objective replaces its bracket by
\eqn{m_j^2+(s_j^2-\tau^2)^2/(2\tau^2)}. This is a regularized stochastic
model, not a posterior approximation with the VB interpretation.
For embeddings, sum the VB or ad-hoc brackets over coordinates and grouping
terms, using each term's prior variance. \code{none} minimizes the unpenalized
loss without stochastic effects.

Embedding controls default to \code{hidden=c(20,15,10)}, \code{batch_size=1024},
\code{learning_rate=0.001}, \code{mc_samples=1}, \code{monitor_samples=8},
\code{initial.sd=0.01}, \code{patience=20}, \code{penalized=TRUE}.
Hidden layers use tanh activations. VB and ad-hoc fitting use reparameterized
Gaussian samples and jointly optimize network weights, means and log standard
deviations. Training uses fresh noise; monitoring uses a fixed random stream.
Each record's penalty is weighted by its exposure divided by the group's
total exposure, exactly counting the prior once per group in a full pass.
\code{penalized} is logical, scalar or one value per grouping term. FALSE
gives a deterministic unpenalized embedding for that term, as for the
unregularized top-level variable in the reference code. Values are ordered
outermost first for nested terms. The default TRUE regularizes every term;
set the outermost value to FALSE to match the reference setup when applicable.
\code{initial.sd} initializes noise scales;
it is not the prior standard deviation. Unpenalized terms have zero fitted
noise variance. No fixed numerical bounds are imposed on embedding parameters;
non-finite objectives cause an error rather than returning a corrupted model.

Monitoring evaluates the training objective, not validation performance.
\code{history} reports the average per-observation objective; sampling means
it need not be monotone. The best monitored state is restored, with its epoch
in \code{best.epoch}. \code{Converged} means the patience criterion was reached,
not stationarity. Reaching maxiter is recorded as FALSE. Fixed Monte Carlo
monitoring still has sampling error; tune on separate held-out data.
CPU execution uses one thread and restores R and Torch RNG state and Torch
thread count. Models store ordinary R parameter arrays, suitable for saveRDS.

Gaussian expectations are analytic only in the scalar additive models.
The boosting combination is an extension, not an algorithm reported in the paper.

Additive neural controls default to \code{size=10}, \code{maxit=50}, \code{rang=0.1},
\code{MaxNWts=10000}. A single-hidden-layer sigmoid network with linear
log-rate output is updated by safeguarded weighted least squares (IRLS).
Neural inputs are dense and standardized using training statistics.

Boosting controls default to \code{nrounds=10}, \code{eta=0.05},
\code{max_depth=4}, \code{min_child_weight=1}, \code{subsample=1},
\code{colsample_bytree=1}, \code{lambda=1}, \code{alpha=0},
\code{max_bin=256}. Here \code{lambda} and \code{alpha} penalize tree
weights, not random effects. Each outer iteration proposes \code{nrounds}
additional trees using custom gradients and Hessians. Training uses sparse
fixed-effect matrices, histogram trees and one CPU thread. Grouping factors
are indexed, not expanded into dense dummy variables. This supports larger
in-memory data sets, but is not an out-of-core implementation.

Scalar additive random effects use L-BFGS-B, with means bounded to [-30,30] and stochastic
log variances to [-20,5]. The numerical bounds are safeguards, not statistical
constraints recommended by the paper. Inner optimizer status is retained in
\code{effects}. Objective stagnation is not proof of a global optimum.
No validation split, hyperparameter selection, automatic dispersion estimation
or balance correction is performed. Additive models do not use patience. Inspect
\code{history}, \code{Converged}, \code{boundary} and inner statuses.
\code{fixef} and \code{plotRE} do not apply to these models.
}
\value{An object of class \code{neuralRE} or \code{boostingRE}, inheriting
from \code{learningRE}, containing \code{learner}, \code{effects},
\code{fitted.values}, \code{linear.predictors}, \code{prior.weights},
\code{y}, preprocessing information, \code{history}, \code{iter},
\code{Converged}, \code{boundary}, controls and \code{reproducibility} metadata.
Embedding fits additionally store architecture, dimension, best epoch and
training design/index information for predictions without newdata.
\code{ranef} returns one data frame per grouping term, with group labels,
means \code{U} and \code{sd} for scalar models, or coordinate columns
\code{U1}, \code{U2}, etc. and \code{sd1}, \code{sd2}, etc. for embeddings.
Embedding coordinates are latent, not additive log relativities, and their
orientation is not intrinsically identifiable. Standard deviations are variational
standard
deviation for VB, an optimized noise scale for ad-hoc fitting, and missing for
MAP and none. It is not a frequentist standard error.}
\references{Richman, R. and Wuthrich, M.V. (2024). High-cardinality categorical
covariates in network regressions. \emph{Japanese Journal of Statistics and
Data Science} 7, 921--965. \doi{10.1007/s42081-024-00243-4}.}
\seealso{\code{\link{predict.learningRE}}, \code{\link{BalanceProperty}},
\code{vignette("learning-random-effects", package = "actuaRE")}}
\examples{
set.seed(12)
exampleData = data.frame(x = runif(80), cluster = rep(letters[1:8], each = 10))
exampleData$exposure = 1
exampleData$y = rpois(80, exp(exampleData$x))
if (requireNamespace("nnet", quietly = TRUE)) {
  fit = neuralRE(y ~ x + (1 | cluster), exampleData, weights = exposure,
                 architecture = "additive", maxiter = 2, epsilon = 0.1)
  head(predict(fit, exampleData))
  ranef(fit)
}
}
