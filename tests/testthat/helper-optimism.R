# Helper of test-toy-optimism.R: the demonstration model and the optimism computation. Base R only.
library(data.table)
optimismCheck <- function(tab = transvalToy, e = 2008L, tests = 2009:2012, nSeed = 30L, regimes = c("LaterYears", "RandomSplit")) {
  tab <- as.data.table(tab); idx <- buildCaseIndex(tab); sp <- assignBlocks(idx, blockKm = 50, bufferKm = 10, nFolds = 4L, seed = 1L)
  tab[, y := log1p(count)]; tab[, unit := factor(unit)]
  fitLoss <- function(tr, ev) { m <- lm(y ~ unit + x1 + x2 + x3, data = tab[tr]); p <- predict(m, newdata = tab[ev]); mean((tab$y[ev] - p)^2) }
  out <- list()
  for (T in tests) for (sd in seq_len(nSeed)) {
    b <- buildRegimeSplits(idx, s = 2001L, e = e, testYear = T, seed = 1000L + sd, spatial = sp, regimes = regimes,
                           minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L)
    if (!isTRUE(b$ok)) next
    for (rg in names(b$splits)) { m <- b$splits[[rg]]
      out[[length(out) + 1L]] <- data.table(horizon = T - e, seed = sd, regime = rg, reported = fitLoss(m$row[m$set == "train"], m$row[m$set == "val"]), realised = fitLoss(m$row[m$set == "train"], m$row[m$set == "test"])) }
  }
  d <- rbindlist(out); d[, optimism := realised - reported]
  d
}
summ <- function(d) d[, .(n = .N, reported = mean(reported), realised = mean(realised), optimism = mean(optimism), se = sd(optimism) / sqrt(.N), share_pos = mean(optimism > 0)), by = .(regime, horizon)][order(regime, horizon)]
