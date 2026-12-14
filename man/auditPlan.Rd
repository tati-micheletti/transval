\name{auditPlan}
\alias{auditPlan}
\title{Pre-launch audit of an experiment plan}
\usage{
auditPlan(x, expected = list(), settings = NULL, manifestDir = NULL, idx = NULL,
  matchUnits = FALSE, tolerance = 0.05, stopOnFail = FALSE)
}
\arguments{
\item{x}{the result of \code{generatePlan()} (a list with \code{plan}, \code{checks}, \code{spatial}), or only the plan table (then the stored gates and the block settings cannot be audited and are reported as not supplied)}

\item{expected}{a named list; any of \code{nModels} (total number of models), \code{nSplits}, \code{modelsPerArm}, \code{modelsPerRegime}, \code{modelsPerLevel} (named vectors of model counts; names are the arm, the regime or the covariate level, \code{"Inf"} for all covariates; a category present in the plan but absent from the vector is expected 0 times), \code{regimes}, \code{levels}, \code{testYears}, \code{horizons}, \code{arms} (the exact set of values the plan must contain), \code{blockKm}, \code{bufferKm} (the spatial block settings used to build the plan, read from \code{x$spatial}), \code{trainSizeMedian} (median training size in cases, compared with the relative \code{tolerance}) and \code{settings} (a named list of the settings the run is meant to use, compared with the list given in \code{settings})}

\item{settings}{a named list of the settings the run will actually use (see \code{expected$settings})}

\item{manifestDir}{folder of the stored split manifests (\code{writeManifests()}); when given, \code{idx} is required and every manifest is re-verified against the case index with \code{auditManifests()}}

\item{idx}{the case index (\code{buildCaseIndex()}), only needed with \code{manifestDir}}

\item{matchUnits}{the design setting passed to \code{auditManifests()} for plans that carry no \code{matchUnits} column}

\item{tolerance}{relative tolerance of \code{trainSizeMedian} (default 0.05)}

\item{stopOnFail}{TRUE stops with a message that lists the failed items}
}
\value{
a data.table with columns \code{item}, \code{expected}, \code{observed}, \code{pass}; the attribute \code{allPass} is TRUE only when every row passed.
}
\description{
Compares a plan with what the design says it must contain and returns a tidy table (one row per item: expected, observed, pass or fail) with an overall flag in \code{attr(result, "allPass")}.
Items that hold for every plan are always checked: every split has one training size in all regimes, model names are unique, and every leakage gate stored with the plan passed.
Every other item is checked only when an expectation for it is given.
}
\examples{
idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
pl <- suppressMessages(generatePlan(idx, startYear = 2001L, endYear = 2012L, minTrainYears = 4L, horizons = 1:2, covariateLevels = c(1, 2),
                                    blockKm = 50, bufferKm = 10, minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5,
                                    minValLaterBlocks = 5L))
a <- auditPlan(pl, expected = list(nModels = nrow(pl$plan), horizons = 1:2, levels = c(1, 2), blockKm = 50))
a
attr(a, "allPass")
}
