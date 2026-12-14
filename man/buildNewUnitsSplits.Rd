\name{buildNewUnitsSplits}
\alias{buildNewUnitsSplits}
\title{Splits for the new-units arm (forecasting for units never seen)}
\usage{
buildNewUnitsSplits(idx, s, e, testYear, seed, valShare = 0.3, minTrain = 200L, minVal = 50L, 
    minTest = 100L, minTrainFraction = 0.4, valYears = 1L, nFolds = 4L)
}
\arguments{
\item{idx}{case index.}
\item{s}{first year of the window.}
\item{e}{last year of the history.}
\item{testYear}{forecast year.}
\item{seed}{integer seed.}
\item{valShare}{validation size as a share of the validation-year cases.}
\item{minTrain}{minimum number of training cases.}
\item{minVal}{minimum number of validation cases.}
\item{minTest}{minimum number of test cases.}
\item{minTrainFraction}{minimum share of the status-quo training pool that grouping may leave.}
\item{valYears}{number of validation years.}
\item{nFolds}{number of folds for the held-out units.}
}
\description{
The test cases are the forecast-year cases of held-out units; all cases of those units, in every year, are removed from the pool of every regime. Regimes: LaterYearsUnits (validation on the last year and on unseen units), RandomSplit and RandomUnits (validation on as many whole units as predictive validation uses).
}
\value{
As \code{buildRegimeSplits}, with \code{heldUnits} and \code{testUnits}.
}
