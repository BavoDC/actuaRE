\name{predict.learningRE}
\alias{predict.learningRE}
\title{Predict from Neural Embeddings and Boosting Random-Intercept Models}
\description{Predict conditional rates or log rates, optionally integrating
Gaussian random-effect uncertainty.}
\usage{
\method{predict}{learningRE}(object, newdata = NULL,
    type = c("response", "link"), re.form = NULL, marginal = FALSE,
    nsim = 100L, seed = object$reproducibility$seed, ...)
}
\arguments{
\item{object}{A fitted \code{learningRE} model.}
\item{newdata}{Data frame containing predictors, offsets and grouping variables.
Omit for training predictions. No response column is required.}
\item{type}{\code{"response"} returns a rate; \code{"link"} returns its logarithm.}
\item{re.form}{\code{NULL} includes known group effects; \code{NA} excludes all effects.}
\item{marginal}{If \code{FALSE} (default), plug in fitted effect means, using
zero for unseen groups. If \code{TRUE}, integrate the independent Gaussian
effects by seeded Monte Carlo through the embedding network, or by adding
half their summed variance on the log scale for scalar additive models. Known groups
use fitted variances; unseen groups use the prior variance. With
\code{re.form=NA}, all effects are integrated under their priors.}
\item{nsim}{Positive number of Monte Carlo draws for marginal embedding predictions.}
\item{seed}{Nonnegative integer prediction seed; defaults to the fit seed.
R and Torch RNG states and Torch thread count are restored.}
\item{...}{Unused.}
}
\details{For VB, marginal prediction is a variational posterior predictive
mean. For ad-hoc fitting it averages the optimized Gaussian noise, without a
posterior interpretation. Known MAP and unregularized effects have no fitted
uncertainty; their variance contribution is zero. For unseen groups,
\code{prior.var} is used even for these methods if marginal prediction is
requested; this is a user-chosen extrapolation convention, not an uncertainty
estimate from an unregularized fit.

For a new branch in a known cluster, the cluster effect is retained and the
branch mean is zero. Reused branch labels in different clusters remain distinct.
Novel levels of ordinary fixed-effect factors, missing values and missing
required grouping columns fail instead of being silently encoded.
Exposure is not multiplied into predictions: multiply rates by future exposure
to obtain expected totals. Offsets explicitly present in the formula are included.
For embeddings, marginal prediction averages rates, not log rates. One vector
is drawn per group and Monte Carlo draw, shared by all its records; different
unseen groups have distinct draws. With re.form=NA, grouping columns may be
omitted and each record is integrated under its prior. Increasing nsim reduces
Monte Carlo error; no analytic half-variance adjustment applies inside a
nonlinear interacting network. Scalar additive predictions use no simulation.}
\value{A numeric vector. \code{type="link"} is the logarithm of the returned
rate, including any integration adjustment when \code{marginal=TRUE}.
\code{fitted(object)} equals default training prediction.}
\seealso{\code{\link{neuralRE}}}
