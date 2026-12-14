\name{buildNewPlacesSplits}
\alias{buildNewPlacesSplits}
\title{Splits for the new-places arm (forecasting into new places)}
\usage{
buildNewPlacesSplits(idx, s, e, testYear, seed, spatial, testShare = 0.25, valShare = 0.25, 
    minTrain = 200L, minVal = 50L, minTest = 100L, minTrainFraction = 0.5, valYears = 1L, 
    withUnitHeldOut = FALSE)
}
\arguments{
\item{idx}{case index.}
\item{s}{first year of the window.}
\item{e}{last year of the history.}
\item{testYear}{forecast year.}
\item{seed}{integer seed.}
\item{spatial}{result of \code{assignBlocks}.}
\item{testShare}{share of the forecast year's cases that forms the test set (whole blocks).}
\item{valShare}{validation size as a share of the validation-year cases outside the test zone.}
\item{minTrain}{minimum number of training cases.}
\item{minVal}{minimum number of validation cases.}
\item{minTest}{minimum number of test cases.}
\item{minTrainFraction}{minimum share of the status-quo training pool that blocking may leave.}
\item{valYears}{number of validation years of predictive validation.}
\item{withUnitHeldOut}{also build LaterYearsUnits (validation on unseen units).}
}
\description{
The shared test cases lie in whole spatial blocks of the forecast year; those blocks and a buffer are removed from the pool of every regime, in every year, so nobody can use the memory of a place for the test cases. Regimes: LaterYears, RandomSplit, RandomBlocks, LaterYearsBlocks (and LaterYearsUnits when requested), all with the same validation size and the same training size.
}
\value{
As \code{buildRegimeSplits}, with the test, validation and combined blocks in addition.
}
