#' Synthetic units x years panel with known structure
#'
#' A small, fully synthetic data set for examples and tests: 60 units on a 200 km x 200 km square observed in each of 12 years, with a count response.
#' The structure is known because it was simulated (generator: \code{data-raw/make_toy.R}):
#' every unit has its own level (site memory, larger in the east); the level of each unit drifts as a random walk over the years (standard deviation 0.30 per year),
#' so memory of the past becomes outdated; \code{x1} has a stable effect (+0.5 on the log mean); the effect of \code{x2} flips sign with the year
#' (+0.4 in even years, -0.4 in odd years), so it does not transfer in time; \code{x3} is noise. The truth is stored in \code{attr(transvalToy, "truth")}: the true log level of every unit and year (\code{logLevel}, units in rows, years in columns), the true effects and the generator parameters.
#'
#' @format A data frame with 720 rows and 8 variables:
#' \describe{
#'   \item{unit}{unit identifier ("u01" to "u60"); one position per unit}
#'   \item{year}{year, 2001 to 2012}
#'   \item{x, y}{projected coordinates in metres (0 to 200000)}
#'   \item{x1}{covariate with a stable effect}
#'   \item{x2}{covariate whose effect changes sign between years}
#'   \item{x3}{covariate without effect}
#'   \item{count}{Poisson count}
#' }
#' @source Simulated by \code{data-raw/make_toy.R} (seed 20261211).
#' @examples
#' data(transvalToy)
#' head(transvalToy)
#' idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
#' table(idx$year)
"transvalToy"

#' Synthetic table of model results with known effects
#'
#' A small, fully synthetic table in the format that \code{\link{analyzeRegimes}} takes (one row per trained model; columns documented in \code{\link{resultSchema}}).
#' The numbers are invented so that the answer is known; they are not results of any real analysis (generator: \code{data-raw/make_toy_results.R}).
#' Eight forecast years (2012 to 2019), horizons 1, 2 and 4 years, three covariate levels (2, 10, 50) and four regimes: LaterYears, RandomBlocks, RandomSplit and LeakyRandom.
#' Built-in truth (also in \code{attr(transvalToyResults, "truth")}): realised loss at horizon 1 is 1.00 for LaterYears, 1.04 for RandomBlocks, 1.10 for RandomSplit
#' and 0.90 for LeakyRandom (the best by construction, it is leaky); the reported loss understates the realised loss by 0.02, 0.06, 0.12 and 0.01, so the random split is the most optimistic;
#' the loss of the random split grows with the horizon (0.03 per year) and has a hump over the covariate ladder.
#'
#' @format A data frame with 288 rows and 21 variables: splitId, typeValidation, numberOfCovariates, replicate, windowStart, historyEnd, testYear, horizon, nTrain, nVal, nTest,
#' nUnitsTrain, nUnitsTest, trainLossBest, bestEpoch, epochsRun, epochCap, valLossBest, testLossMean, valLossCal and testLossCal (see \code{\link{resultSchema}}).
#' @source Simulated by \code{data-raw/make_toy_results.R} (seed 20261212).
#' @examples
#' data(transvalToyResults)
#' res <- analyzeRegimes(transvalToyResults, nCovariatesAll = 50, excludeRegimes = character(0))
#' res$contrasts_pooled[contrast == "LaterYears_minus_RandomSplit"]
"transvalToyResults"
