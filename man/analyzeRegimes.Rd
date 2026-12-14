\name{analyzeRegimes}
\alias{analyzeRegimes}
\title{Pre-specified analysis of the regime experiment}
\usage{
analyzeRegimes(results, outDir = NULL, nCovariatesAll, margin = 0.005,
    excludeRegimes = "RandomUnits", lossType = c("calibrated", "fitted"))
}
\arguments{
\item{results}{a data frame with one row per trained model and the columns documented in \code{\link{resultSchema}} (see also \code{\link{transvalToyResults}}).}
\item{outDir}{optional folder for the output tables (csv files); NULL writes nothing.}
\item{nCovariatesAll}{how many covariates Inf stands for.}
\item{margin}{equivalence margin of the slope test.}
\item{excludeRegimes}{regimes left out of the analysis.}
\item{lossType}{"calibrated" (default; falls back to fitted losses with a warning when absent) or "fitted".}
}
\description{
Takes the table of model results (one row per model; columns: typeValidation, splitId, numberOfCovariates, testYear, horizon, losses and sizes, see \code{\link{resultSchema}}), computes reported loss (on the regime's own validation set), realised loss (on the shared test set) and optimism (realised minus reported), and the paired contrasts between regimes. The independent unit is the forecast year: estimates are averaged within forecast year and tested across years with a t interval and an exact sign-flip p-value. Also analyses the covariate ladder (penalty against the simplest level, shape, slope, mixed model when lme4 is installed) and the choice of the number of covariates by each regime's own validation loss. The leaky LeakyRandom regime enters only the first hypothesis and is never compared with predictive validation.
}
\details{
Contrasts are negative when the first regime forecasts better. Contrasts are named \code{<first>_minus_<second>} after the two regimes they compare (for example \code{LaterYears_minus_RandomSplit}); the covariate-ladder tables start with \code{ladder_}.
}
\value{
Invisibly a list of tables (also written to \code{outDir} as csv files when it is given). Two more tables are attached as attributes (\code{\link{analysisTables}}): the model table and the paired contrasts per split, the inputs of \code{\link{compareValidationArms}}, \code{\link{compareRefit}} and \code{\link{compareAddedRegime}}.
}
\examples{
data(transvalToyResults)
res <- suppressWarnings(analyzeRegimes(transvalToyResults, nCovariatesAll = 50, excludeRegimes = character(0)))
res$contrasts_pooled[contrast == "LaterYears_minus_RandomSplit"]
}
