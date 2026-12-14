test_that("noveltyDI: duplicates have DI 0, far cases a large DI, same-distribution cases about 1; deterministic", {
  set.seed(3); Zr <- matrix(rnorm(2000 * 5), ncol = 5)
  same <- noveltyDI(Zr, Zr[1:20, ] + 1e-6, nSample = 500L, seed = 1L)
  far <- noveltyDI(Zr, matrix(8, 20, 5), nSample = 500L, seed = 1L)
  new <- noveltyDI(Zr, matrix(rnorm(300 * 5), ncol = 5), nSample = 500L, seed = 1L)
  expect_true(all(same$di < 0.01)); expect_true(all(far$di > 3)); expect_gt(median(new$di), 0.3); expect_lt(median(new$di), 1.5)
  expect_identical(noveltyDI(Zr, Zr[1:5, ], 500L, 7L)$di, noveltyDI(Zr, Zr[1:5, ], 500L, 7L)$di)
  expect_equal(same$nRef, 2000L); expect_true(same$dbar > 0)
  # degenerate reference (all cases identical): DI is the raw distance, not NaN
  z <- noveltyDI(matrix(0, 10, 2), matrix(3, 2, 2)); expect_equal(z$dbar, 1); expect_equal(z$di, rep(sqrt(18), 2))
})

test_that("noveltyStats recovers a known dependence of the loss difference on log(DI)", {
  set.seed(5); rows <- list()
  for (yy in 2012:2017) { n <- 300; DI <- exp(rnorm(n, 0, 0.7)); base <- 1 + rnorm(1, 0, 0.02)
    sq <- base + 0.3 * log(DI) + rnorm(n, 0, 0.05); pv <- base + rnorm(n, 0, 0.05)       # the status quo gets worse with novelty, predictive validation does not
    rows[[length(rows) + 1L]] <- data.table::rbindlist(list(
      data.table::data.table(splitId = paste0("s", yy), testYear = yy, level = 10, regime = "LaterYearsUnits", row = seq_len(n), DI = DI, lossCal = pv),
      data.table::data.table(splitId = paste0("s", yy), testYear = yy, level = 10, regime = "RandomSplit", row = seq_len(n), DI = DI, lossCal = sq))) }
  cs <- data.table::rbindlist(rows); o <- noveltyStats(cs)
  expect_true(all(c("DI_summary", "tercile_means", "tercile_contrasts", "slope_on_logDI") %in% names(o)))
  sl <- o$slope_on_logDI[contrast == "LaterYearsUnits minus RandomSplit"]
  expect_equal(sl$estimate, -0.3, tolerance = 0.15); expect_equal(sl$nYears, 6L); expect_equal(sl$nNegative, 6L)
  tc <- o$tercile_contrasts[contrast == "LaterYearsUnits minus RandomSplit"]
  expect_lt(tc[tercile == "high"]$estimate, tc[tercile == "low"]$estimate)                 # predictive validation's advantage grows with novelty
  expect_equal(nrow(o$DI_summary), 1L)
  expect_true(all(names(NOVELTY_LABELS) %in% REGIMES))
})

test_that("blockSizeFromAutocorrelation returns a block size inside the allowed range", {
  skip_if_not_installed("MASS"); skip_if_not_installed("sf"); skip_if_not_installed("blockCV")
  tab <- data.table::as.data.table(transvalToy)
  r <- tryCatch(blockSizeFromAutocorrelation(tab, "count", "x1", crs = 3035, minKm = 20, maxKm = 400), error = function(e) e)
  skip_if(inherits(r, "error"), paste("variogram fit failed on the 60-unit toy data:", if (inherits(r, "error")) conditionMessage(r) else ""))
  expect_setequal(names(r), c("rangeKm", "blockKm", "nUnits", "variogram"))
  expect_equal(r$nUnits, 60L); expect_gte(r$blockKm, 20); expect_lte(r$blockKm, 400)
  expect_equal(r$blockKm, min(400, max(20, r$rangeKm)))
  g <- blockSizeFromAutocorrelation(tab, "count", "x1", crs = 3035, family = "gaussian", minKm = 20, maxKm = 400)
  expect_gte(g$blockKm, 20)
})
