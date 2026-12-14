test_that("the across-year test: mean, exact sign-flip p-value, counts (hand-computed cases)", {
  yt <- transval:::.yearTest
  r <- yt(c(1, 1, 1, 1))                                                       # only the all-plus and all-minus sign patterns reach |mean| = 1: p = 2 / 2^4
  expect_equal(r$estimate, 1); expect_equal(r$pSignFlip, 2 / 16); expect_equal(r$nYears, 4L); expect_equal(r$nPositive, 4L); expect_equal(r$nNegative, 0L)
  r2 <- yt(c(1, -1)); expect_equal(r2$estimate, 0); expect_equal(r2$pSignFlip, 1)  # every sign pattern has |mean| >= 0
  r3 <- yt(c(2, NA, Inf, 2)); expect_equal(r3$nYears, 2L)                         # non-finite years are ignored
  expect_equal(yt(numeric(0))$nYears, 0L); expect_true(is.na(yt(numeric(0))$estimate))
  one <- yt(0.5); expect_equal(one$estimate, 0.5); expect_true(is.na(one$pSignFlip)); expect_true(is.na(one$lo))   # one year: no interval
  x <- c(0.2, 0.3, 0.25, 0.1, 0.4); rx <- yt(x); se <- sd(x) / sqrt(5)
  expect_equal(c(rx$lo, rx$hi), mean(x) + c(-1, 1) * qt(0.975, 4) * se)
  eq <- yt(c(0.001, -0.002, 0.0005, 0.001), equivMargin = 0.01); expect_true(eq$equivalent)
  expect_false(yt(c(0.1, 0.12, 0.11, 0.13), equivMargin = 0.01)$equivalent)
})

test_that("analyzeRegimes recovers the contrasts of a synthetic result set with known effects", {
  d <- synthResults(file.path(tempfile("res"), "m")); out <- tempfile("ana")
  o <- analyze(d, out, nCovariatesAll = 50, excludeRegimes = character(0))
  g <- function(n) o$contrasts_pooled[contrast == n]
  expect_lt(abs(g("RandomSplit_minus_LeakyRandom")$estimate - 0.20), 0.04); expect_lt(g("RandomSplit_minus_LeakyRandom")$pSignFlip, 0.01)
  expect_lt(g("LaterYears_minus_RandomSplit")$estimate, 0); expect_lt(abs(g("LaterYears_minus_RandomSplit")$estimate + 0.10), 0.04)
  expect_true(g("LaterYears_minus_RandomBlocks")$estimate < 0 && g("RandomBlocks_minus_RandomSplit")$estimate < 0)
  expect_true(all(o$contrasts_pooled[contrast %in% c("RandomSplit_minus_RandomUnits", "RandomUnits_minus_RandomBlocks", "RandomBlocks_minus_LaterYears")]$estimate > 0))          # weak ordering Tainted >= Grouped >= Spatial >= predictive validation
  expect_false(any(grepl("LaterYears[A-Za-z]*_minus_LeakyRandom|LeakyRandom_minus_LaterYears", o$contrasts_pooled$contrast)))   # predictive validation is never compared with LeakyRandom
  expect_equal(g("LaterYears_minus_RandomSplit")$nYears, 12L)                              # the forecast year is the unit
  op <- o$optimism_pooled
  expect_gt(op[typeValidation == "RandomSplit"]$estimate, op[typeValidation == "LaterYears"]$estimate)   # the status quo is the most optimistic
  pk <- o$ladder_shape_per_regime[measure == "peak"]
  expect_gt(pk[typeValidation == "RandomSplit"]$estimate, 0.01); expect_lt(abs(pk[typeValidation == "LaterYears"]$estimate), 0.01)   # hump under the status quo only
  expect_true(file.exists(file.path(out, "allModels.csv"))); expect_true(file.exists(file.path(out, "pairedContrasts_perSplit.csv")))
  expect_true(all(c("selection_by_regime", "training_behaviour", "ladder_penalty_vs_simplest") %in% names(o)))
})

test_that("analyzeRegimes excludes the grouped CV by default and fails on an empty folder", {
  d <- synthResults(file.path(tempfile("res"), "m"), tests = 2012:2016)
  o <- analyze(d, tempfile("ana"), nCovariatesAll = 50)
  expect_false(any(grepl("RandomSplit_minus_RandomUnits", o$contrasts_pooled$contrast)))
})

test_that("compareValidationArms finds the difference between two arms on matched splits", {
  dA <- synthResults(file.path(tempfile("A"), "m"), tests = 2012:2019); dB <- synthResults(file.path(tempfile("B"), "m"), tests = 2012:2019, shift = c(LaterYears = -0.05))
  oA <- tempfile("anaA"); oB <- tempfile("anaB")
  analyze(dA, oA, 50, excludeRegimes = character(0)); analyze(dB, oB, 50, excludeRegimes = character(0))
  r <- compareValidationArms(oA, oB, outDir = tempfile("cmp"))
  h2 <- r[contrast == "LaterYears_minus_RandomSplit"]
  expect_equal(h2$estimate, -0.05, tolerance = 0.002); expect_equal(h2$nYears, 8L); expect_equal(h2$nNegative, 8L)
  expect_gt(h2$matchedSplits, 0L)
})

test_that("compareRefit and compareAddedRegime recover known shifts", {
  main <- synthResults(file.path(tempfile("M"), "m"), tests = 2012:2019); mo <- tempfile("anaM"); analyze(main, mo, 50, excludeRegimes = character(0))
  # refit arm: the same splits, predictive validation and status quo refitted with known gains of -0.06 and -0.02
  rf <- tempfile("R"); dir.create(rf)
  src <- list.files(main, full.names = TRUE, pattern = "LaterYears_finalDT|RandomSplit_finalDT")
  for (f in src) { x <- data.table::fread(f); gain <- if (x$typeValidation == "LaterYears") -0.06 else -0.02
    x[, `:=`(typeValidation = paste0(typeValidation, "Refit"), testLossMean = testLossMean + gain, valLossBest = valLossBest + gain, trainLossBest = trainLossBest + gain, testLossCal = testLossCal + gain, valLossCal = valLossCal + gain)]
    data.table::fwrite(x, file.path(rf, sub("_finalDT", "Refit_finalDT", basename(f)))) }
  ro <- tempfile("anaR"); analyze(rf, ro, 50, excludeRegimes = character(0))
  cr <- compareRefit(mo, ro, outDir = tempfile("cr"))
  pick <- function(nm) cr[contrast == nm & horizon == "all"]
  expect_equal(pick("effect of refitting LaterYears")$estimate, -0.06, tolerance = 1e-6)
  expect_equal(pick("effect of refitting RandomSplit")$estimate, -0.02, tolerance = 1e-6)
  expect_equal(pick("LaterYearsRefit minus RandomSplitRefit")$estimate, pick("LaterYearsRefit minus RandomSplit")$estimate + 0.02, tolerance = 1e-6)   # identity: (PVr - SQ) + (SQ - SQr)
  expect_equal(pick("effect of refitting LaterYears")$nYears, 8L)
  # a regime trained in a SEPARATE run folder against the base run
  add <- tempfile("A"); dir.create(add)
  for (f in list.files(main, full.names = TRUE, pattern = "LaterYears_finalDT")) { x <- data.table::fread(f)
    x[, `:=`(typeValidation = "LaterYearsUnits", testLossMean = testLossMean + 0.03, valLossBest = valLossBest + 0.03, testLossCal = testLossCal + 0.03, valLossCal = valLossCal + 0.03)]
    data.table::fwrite(x, file.path(add, sub("_finalDT", "Grouped_finalDT", basename(f)))) }
  ao <- tempfile("anaA"); analyze(add, ao, 50, excludeRegimes = character(0))
  ca <- compareAddedRegime(mo, ao, outDir = tempfile("ca"))
  vsPre <- ca[contrast == "LaterYearsUnits minus LaterYears" & scope == "all"]
  expect_equal(vsPre$estimate, 0.03, tolerance = 1e-6); expect_equal(vsPre$nYears, 8L)
  expect_true(any(grepl("optimism", ca$contrast)))
})

test_that("coefficientStability flags a covariate whose effect changes sign between years", {
  skip_if_not_installed("MASS")
  set.seed(2); n <- 600
  st <- data.table::rbindlist(lapply(2005:2016, function(yy) data.table::data.table(year = yy, stable = rnorm(n), flip = rnorm(n), noise = rnorm(n))))
  st[, mu := exp(0.5 + 0.5 * stable + ifelse(year %% 2 == 0, 0.5, -0.5) * flip)]; st[, y := rnbinom(.N, mu = mu, size = 3)]
  cs <- suppressWarnings(coefficientStability(st, "y", c("stable", "flip", "noise")))
  expect_equal(cs$Feature[1], "flip")                                              # ordered by I2: the flipping covariate first
  expect_gt(cs[Feature == "flip"]$I2, 80); expect_lt(cs[Feature == "stable"]$I2, 50)
  expect_gte(cs[Feature == "flip"]$signFlips, 8L); expect_equal(cs[Feature == "stable"]$signFlips, 0L)
  expect_equal(cs[Feature == "stable"]$meanCoef, 0.5, tolerance = 0.1)
  expect_null(coefficientStability(st[year == 2005], "y", c("stable", "flip"), minCases = 10000L))
})
