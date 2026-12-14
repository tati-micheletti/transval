#' transval: transfer validation of ecological forecasts
#'
#' Splits, leakage gates, experiment plans and analysis for comparing validation designs
#' (later years, unseen places, unseen units, random split) with equal training size.
#' The package contains no modelling code.
#'
#' @name transval-package
#' @aliases transval
#' @import data.table
#' @keywords internal
"_PACKAGE"

# data.table is imported as a whole because the code uses its non-standard evaluation (j expressions, .N, .SD, :=).
.datatable.aware <- TRUE

# Column names used inside data.table expressions (R CMD check cannot see them).
utils::globalVariables(c(".", ".N", ".SD", ":=", "row", "set", "unit", "year", "splitId", "regime", "nCases", "typeValidation", "numberOfCovariates",
  "windowStart", "historyEnd", "testYear", "horizon", "replicate", "complexity", "realized", "reported", "optimism", "value", "slope", "penalty", "regret",
  "chosen", "realizedChosen", "oracle", "end", "peak", "peakMax", "d", "v", "m", "contrast", "horizonBin", "bin", "tercile", "b1", "b2", "DI", "lossCal", "lDI", "level",
  "ok", "k", "w", "b", "se", "Feature", "resid", "x", "y", "trainShare", "epochsRun", "epochCap", "numberOfCovariates", "nTrain", "nVal", "nTest",
  "nUnitsTrain", "nUnitsTest", "testLossCal", "valLossCal", "valLossBest", "testLossMean", "trainLossBest", "bestEpoch", "optGapTainted", "optimism_RandomSplit",
  "optimism_LaterYears", "optimism_LeakyRandom", "Optimism_RandomSplit_minus_LeakyRandom", "capBound", "windowLength", "lossType", "RandomSplit", "added", "scope",
  "estimate", "rn", "I2", "e", "s", "splitSeed", "groupId", "modelName", "modelSeed", "stratum", "groupKey", "nTrainS", "V1"))
