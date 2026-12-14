\name{generatePlan}
\alias{generatePlan}
\title{Experimental design: all splits, regimes and covariate levels}
\usage{
generatePlan(idx, startYear, endYear, minTrainYears = 2L, valYears = 1L, horizons = 1L, 
    covariateLevels = c(2, 5, 10, 15, 25, 35, 50, Inf), nReplicates = 1L, firstForecastYear = -Inf, 
    planRegimes = NULL, testFraction = 0.5, blockKm = 100, bufferKm = 10, nFolds = 4L, 
    regimes = REGIMES, minTrain = 200L, minVal = 100L, minTest = 100L, minTrainFraction = 0.8, 
    registryPath = NULL, arm = c("main", "newPlaces", "newUnits"), newPlacesTestShare = 0.25, 
    newPlacesValShare = 0.25, minValLaterBlocks = 10L, unitHeldOut = FALSE, matchUnits = FALSE, 
    splitSuffix = "", unitValShare = 0.15)
}
\arguments{
\item{idx}{case index.}
\item{startYear}{first analysis year.}
\item{endYear}{last analysis year.}
\item{minTrainYears}{minimum number of training years of predictive validation in a window.}
\item{valYears}{number of validation years.}
\item{horizons}{forecast distances to build.}
\item{covariateLevels}{complexity ladder (Inf = all covariates).}
\item{nReplicates}{independent replicates per cell.}
\item{firstForecastYear}{no split forecasts an earlier year.}
\item{planRegimes}{regimes that get models (default: all built); names ending in Refit use the base regime's split.}
\item{testFraction}{see \code{buildRegimeSplits}.}
\item{blockKm}{spatial block side in kilometres.}
\item{bufferKm}{spatial buffer in kilometres.}
\item{nFolds}{number of block folds.}
\item{regimes}{regimes to build.}
\item{minTrain}{see \code{buildRegimeSplits}.}
\item{minVal}{see \code{buildRegimeSplits}.}
\item{minTest}{see \code{buildRegimeSplits}.}
\item{minTrainFraction}{see \code{buildRegimeSplits}.}
\item{registryPath}{optional seed registry file (see \code{registerSeeds}).}
\item{arm}{"main", "newPlaces" or "newUnits".}
\item{newPlacesTestShare}{test share of the new-places arm.}
\item{newPlacesValShare}{validation share of the new-places arm.}
\item{minValLaterBlocks}{see \code{buildRegimeSplits}.}
\item{unitHeldOut}{also build validation on unseen units.}
\item{matchUnits}{see \code{buildRegimeSplits}.}
\item{splitSuffix}{suffix of the split identifiers (and so of the seeds).}
\item{unitValShare}{see \code{buildRegimeSplits}.}
}
\description{
Builds the grid of splits (window start, history end, forecast year), builds and verifies every split, and returns the plan with one row per model: split x regime x covariate level x replicate. Splits that cannot be built are dropped and listed with their reason. Seeds are made from split and model identifiers, so the plan is reproducible.
}
\details{
When no split at all can be built, the function currently stops with an uninformative error about a missing column.
}
\value{
A list with \code{plan}, \code{splitSummary}, \code{checks} (all gate results), \code{skipped}, \code{bundles} and \code{spatial}. Prints a one-line summary of the plan size.
}
\examples{
idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
pl <- generatePlan(idx, startYear = 2001, endYear = 2012, minTrainYears = 4L, horizons = 1:2, covariateLevels = c(1, 2), blockKm = 50, bufferKm = 10,
  minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L,
  regimes = c("LaterYears", "RandomSplit", "RandomBlocks", "LaterYearsBlocks", "LeakyRandom"))
head(pl$plan[, c("modelName", "typeValidation", "testYear", "horizon")])
}
