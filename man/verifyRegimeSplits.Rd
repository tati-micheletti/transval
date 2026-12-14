\name{verifyRegimeSplits}
\alias{verifyRegimeSplits}
\title{Hard gate against leakage and sampling bias for the regimes of one split}
\usage{
verifyRegimeSplits(idx, bundle, s, e, testYear, splitId, spatial = NULL, zMax = 5, minExpected = 20, 
    valYears = bundle$valYears \%||\% 1L)
}
\arguments{
\item{idx}{case index.}
\item{bundle}{result of \code{buildRegimeSplits} (must have \code{ok} TRUE).}
\item{s}{first year of the window.}
\item{e}{last year of the history.}
\item{testYear}{forecast year.}
\item{splitId}{split identifier used in messages.}
\item{spatial}{result of \code{assignBlocks}; needed when a spatial regime is present.}
\item{zMax}{largest absolute z-score allowed in the uniformity checks.}
\item{minExpected}{categories with fewer expected cases are ignored in the uniformity checks.}
\item{valYears}{number of validation years.}
}
\description{
Every check stops the run on failure: no case in two sets of a regime (L1); identical test set within the forecast year (L2); matched sizes across regimes (L3); the year rules of predictive validation (L4) and of the other regimes (L5, L6); no unit shared between training and validation of the grouped designs (L7); no training case in a validation block or its buffer (L8); and uniformity of the random draws (S1).
}
\value{
A data.table with one row per check (columns splitId, check, ok, detail); an error listing the failed checks otherwise.
}
\examples{
idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
sp <- assignBlocks(idx, 50, 10, 4L, seed = 1L)
b <- buildRegimeSplits(idx, 2001, 2008, 2009, 123L, sp, minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L)
all(verifyRegimeSplits(idx, b, 2001, 2008, 2009, "x", sp)$ok)
}
