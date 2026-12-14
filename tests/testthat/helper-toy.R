# Shared helpers of the test suite: everything is built on the shipped synthetic data set `transvalToy` (60 units x 12 years, complete panel).
toyIdx <- function(tab = data.table::as.data.table(transvalToy)) buildCaseIndex(tab)
toySpatial <- function(idx) assignBlocks(idx, blockKm = 50, bufferKm = 10, nFolds = 4L, seed = 1L)
# one main-design split on the toy data (small minima: the defaults are made for thousands of cases)
toySplit <- function(idx, sp, s = 2001L, e = 2008L, testYear = 2009L, seed = 123L, ...) {
  args <- list(idx = idx, s = s, e = e, testYear = testYear, seed = seed, spatial = sp, minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L)
  args[names(list(...))] <- list(...)
  do.call(buildRegimeSplits, args)
}
# replace the k-th row of a set in one regime of a bundle (returns a modified COPY: a deliberately contaminated split)
contaminate <- function(bundle, regime, set, k, newRow) {
  m <- data.table::copy(bundle$splits[[regime]]); i <- which(m$set == set)[k]; m$row[i] <- newRow; bundle$splits[[regime]] <- m; bundle
}
rowsOf <- function(m, st) m$row[m$set == st]
# synthetic results table with KNOWN effects (as written by the model runner, one row per model); lower loss = better
# true forecast loss: predictive validation 1.00, Spatial 1.04, Grouped 1.07, Tainted 1.10, LeakyRandom 0.90; the status quo has a hump over the covariate ladder, predictive validation none
synthResults <- function(dir, tests = 2012:2023, ks = c(2, 5, 10, 15, 25, Inf), seed = 9L, shift = c(), extraRegimes = character(0)) {
  set.seed(seed); dir.create(dir, showWarnings = FALSE, recursive = TRUE); rows <- list(); i <- 0L
  base <- c(LaterYears = 1.00, RandomBlocks = 1.04, RandomUnits = 1.07, RandomSplit = 1.10, LeakyRandom = 0.90)
  valGap <- c(LaterYears = 0.02, RandomBlocks = 0.06, RandomUnits = 0.09, RandomSplit = 0.12, LeakyRandom = 0.01)
  for (T in tests) { sid <- sprintf("s2005_e%d_T%d", T - 1, T); ye <- rnorm(1, 0, 0.03)
    for (k in ks) for (rg in c(names(base), extraRegimes)) {
      b0 <- if (rg %in% names(base)) base[[rg]] else 1.00
      hump <- if (rg %in% c("RandomSplit", "RandomUnits")) 0.05 * dnorm(log2(ifelse(is.infinite(k), 50, k)), 3.5, 1) / dnorm(0, 0, 1) else 0
      sh <- if (rg %in% names(shift)) shift[[rg]] else 0
      i <- i + 1L; rep <- b0 + hump + ye + rnorm(1, 0, 0.01) + sh; vg <- if (rg %in% names(valGap)) valGap[[rg]] else 0.02
      rows[[i]] <- data.table::data.table(groupId = paste(sid, k), splitId = sid, typeValidation = rg, modelName = paste(sid, k, rg), numberOfCovariates = k, replicate = 1L,
        windowStart = 2005L, historyEnd = T - 1L, testYear = T, horizon = 1L, nTrain = 1000L, nVal = 200L, nTest = 300L, nUnitsTrain = 500L, nUnitsTest = 150L,
        trainLossBest = rep - 0.1, valLossBest = rep - vg, bestEpoch = 10L, epochsRun = 25L, epochCap = 100L, testLossMean = rep, valLossCal = rep - vg, testLossCal = rep) } }
  for (r in rows) data.table::fwrite(r, file.path(dir, paste0(r$modelName, "_finalDT.csv")))
  invisible(dir)
}
# analyzeRegimes fits mixed models (lme4) for the covariate-ladder interaction; on perfectly structured synthetic tables they warn about convergence: expected, not a defect
resultFiles <- function(dir) data.table::rbindlist(lapply(list.files(dir, pattern = "_finalDT\\.csv$", full.names = TRUE), data.table::fread), fill = TRUE)
analyze <- function(dir, outDir = NULL, nCovariatesAll, ...) suppressWarnings(analyzeRegimes(resultFiles(dir), outDir = outDir, nCovariatesAll = nCovariatesAll, ...))      # reads the one-file-per-model folder written by synthResults()
