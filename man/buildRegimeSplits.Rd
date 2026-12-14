\name{buildRegimeSplits}
\alias{buildRegimeSplits}
\title{Disjoint train/validation/test splits for the validation regimes, with equal training size}
\usage{
buildRegimeSplits(idx, s, e, testYear, seed, spatial = NULL, testFraction = 0.5, minTrain = 200L, 
    minVal = 100L, minTest = 100L, minTrainFraction = 0.8, regimes = REGIMES, 
    valYears = 1L, minValLaterBlocks = 10L, matchUnits = FALSE, unitValShare = 0.15)
}
\arguments{
\item{idx}{case index from \code{buildCaseIndex}.}
\item{s}{first year of the window.}
\item{e}{last year of the history (training plus validation).}
\item{testYear}{forecast year, later than \code{e}.}
\item{seed}{integer seed of the split.}
\item{spatial}{NULL or the result of \code{assignBlocks} (required for the spatial regimes).}
\item{testFraction}{share of the forecast year's cases used as the shared test set.}
\item{minTrain}{minimum number of training cases.}
\item{minVal}{minimum number of validation cases.}
\item{minTest}{minimum number of test cases.}
\item{minTrainFraction}{splits are skipped when the common training size is smaller than this share of the status-quo training pool.}
\item{regimes}{regimes to build (see \link{REGIMES}); LaterYears and RandomSplit are always built.}
\item{valYears}{number of validation years of predictive validation.}
\item{minValLaterBlocks}{minimum number of validation cases of the combined regimes (unseen places or unseen units).}
\item{matchUnits}{if TRUE, the LeakyRandom draw uses only units present in the pool.}
\item{unitValShare}{validation size of LaterYearsUnits as a share of the validation-year cases when LaterYearsBlocks does not set it.}
}
\description{
One split is defined by a window start s, a history end e and a forecast year testYear later than e. The pool is all cases of years s to e. One test set, a fixed random fraction of the forecast year's cases, is shared by all regimes. The regimes differ only in how training and validation are drawn from the pool: LaterYears validates on the last valYears years (predictive validation), RandomSplit re-allocates the pool at random (the usual random split), the grouped and spatial variants validate on whole units or blocks, and LeakyRandom is a leaky random reference. Every regime's training set is subsampled to the smallest training pool so that the contrast is not confounded by data amount.
}
\value{
A list with \code{ok} and \code{reason} (when a split cannot be built, \code{ok} is FALSE and the reason says why), \code{splits} (one data.table of \code{row} and \code{set} per regime), \code{sizes}, \code{valSizes}, \code{poolSizes}, \code{trainShare}, \code{pools} and the validation blocks.
}
\examples{
idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
sp <- assignBlocks(idx, 50, 10, 4L, seed = 1L)
b <- buildRegimeSplits(idx, 2001, 2008, 2009, seed = 123L, spatial = sp, minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L)
b$ok; b$sizes
verifyRegimeSplits(idx, b, 2001, 2008, 2009, "example", sp)[1:3]
}
