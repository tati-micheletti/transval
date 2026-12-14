# Builds data/transvalToyResults.rda: a small, fully synthetic table of model results with KNOWN effects, in the format that
# analyzeRegimes() takes (resultSchema("results")). The numbers are invented to have a known answer; they are not results of any real analysis.
# Run from the package root:  Rscript data-raw/make_toy_results.R
set.seed(20261212)
tests <- 2012:2019; horizons <- c(1L, 2L, 4L); ks <- c(2, 10, 50)
trueLoss <- c(LaterYears = 1.00, RandomBlocks = 1.04, RandomSplit = 1.10, LeakyRandom = 0.90)    # realised loss on the shared test cases at horizon 1
optimism  <- c(LaterYears = 0.02, RandomBlocks = 0.06, RandomSplit = 0.12, LeakyRandom = 0.01)   # realised minus reported
perYear   <- c(LaterYears = 0.010, RandomBlocks = 0.010, RandomSplit = 0.030, LeakyRandom = 0.010)   # extra realised loss per forecast year beyond the first (outdated site memory under the random split)
rows <- list(); i <- 0L
for (T in tests) for (h in horizons) {
  sid <- sprintf("s2005_e%d_T%d", T - h, T); ye <- rnorm(1, 0, 0.03)       # forecast-year effect shared by all models of the split (the test cases are shared)
  for (k in ks) for (rg in names(trueLoss)) {
    hump <- if (rg == "RandomSplit") 0.04 * exp(-(log2(k) - 3.5)^2 / 2) else 0     # the random split has a hump over the covariate ladder, the others do not
    real <- trueLoss[[rg]] + perYear[[rg]] * (h - 1) + hump + ye + rnorm(1, 0, 0.008)
    rep <- real - optimism[[rg]] - 0.004 * (h - 1) * (rg == "RandomSplit") + rnorm(1, 0, 0.004)
    i <- i + 1L
    rows[[i]] <- data.frame(splitId = sid, typeValidation = rg, numberOfCovariates = k, replicate = 1L, windowStart = 2005L, historyEnd = T - h, testYear = T, horizon = h,
      nTrain = 1000L, nVal = 200L, nTest = 300L, nUnitsTrain = 500L, nUnitsTest = 150L, trainLossBest = real - 0.1, bestEpoch = 10L, epochsRun = 25L, epochCap = 100L,
      valLossBest = rep, testLossMean = real, valLossCal = rep, testLossCal = real)
  } }
transvalToyResults <- do.call(rbind, rows); rownames(transvalToyResults) <- NULL
attr(transvalToyResults, "truth") <- list(
  realisedLossAtHorizon1 = trueLoss, optimism = optimism, extraLossPerYearBeyondFirst = perYear,
  note = "invented numbers with a known answer: LaterYears < RandomBlocks < RandomSplit in realised loss; the random split is the most optimistic and its loss grows with the horizon; the random split has a hump over the covariate ladder; LeakyRandom is the best by construction (it is leaky)")
save(transvalToyResults, file = "data/transvalToyResults.rda", compress = "xz")
cat(nrow(transvalToyResults), "rows;", file.size("data/transvalToyResults.rda"), "bytes\n")
