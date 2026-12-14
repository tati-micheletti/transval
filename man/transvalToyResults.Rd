\name{transvalToyResults}
\docType{data}
\alias{transvalToyResults}
\title{Synthetic table of model results with known effects}
\format{A data frame with 288 rows and 21 variables: splitId, typeValidation, numberOfCovariates, replicate, windowStart, historyEnd, testYear, horizon, nTrain, nVal, nTest, nUnitsTrain, nUnitsTest, trainLossBest, bestEpoch, epochsRun, epochCap, valLossBest, testLossMean, valLossCal and testLossCal (see \code{\link{resultSchema}}).}
\source{Simulated by data-raw/make_toy_results.R (seed 20261212).}
\usage{transvalToyResults}
\description{
A small, fully synthetic table in the format that \code{\link{analyzeRegimes}} takes (one row per trained model). The numbers are invented so that the answer is known; they are not results of any real analysis. Eight forecast years (2012 to 2019), horizons 1, 2 and 4 years, three covariate levels (2, 10, 50) and four regimes: LaterYears, RandomBlocks, RandomSplit and LeakyRandom. Built-in truth (also in \code{attr(transvalToyResults, "truth")}): realised loss at horizon 1 is 1.00 for LaterYears, 1.04 for RandomBlocks, 1.10 for RandomSplit and 0.90 for LeakyRandom (the best by construction, it is leaky); the reported loss understates the realised loss by 0.02, 0.06, 0.12 and 0.01, so the random split is the most optimistic; the loss of the random split grows with the horizon (0.03 per year) and has a hump over the covariate ladder.
}
\examples{
data(transvalToyResults)
res <- suppressWarnings(analyzeRegimes(transvalToyResults, nCovariatesAll = 50, excludeRegimes = character(0)))
res$contrasts_pooled[contrast == "LaterYears_minus_RandomSplit"]
}
\keyword{datasets}
