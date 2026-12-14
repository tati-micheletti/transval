idx <- toyIdx()
RG <- c("LaterYears", "RandomSplit", "RandomBlocks", "LaterYearsBlocks", "LeakyRandom")
toyPlan <- function(...) {
  a <- list(idx = idx, startYear = 2001L, endYear = 2012L, minTrainYears = 4L, horizons = 1:2, covariateLevels = c(1, 2), blockKm = 50, bufferKm = 10,
            minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L, regimes = RG)
  a[names(list(...))] <- list(...)
  suppressMessages(utils::capture.output(res <- do.call(generatePlan, a))); res
}
# every (window start s, history end e, forecast year T) of the grid, enumerated independently of the package code
gridSize <- function(startYear, endYear, minTrainYears, valYears, horizons) {
  n <- 0L
  for (s in startYear:endYear) for (e in s:endYear) if (e - s + 1L >= minTrainYears + valYears) for (h in horizons) if (e + h <= endYear) n <- n + 1L
  n
}

test_that("plan size = built splits x regimes x covariate levels x replicates, and every split is accounted for", {
  pl <- toyPlan()
  nBuilt <- length(pl$bundles); nSkipped <- if (is.null(pl$skipped)) 0L else nrow(pl$skipped)
  expect_equal(nBuilt + nSkipped, gridSize(2001, 2012, 4, 1, 1:2))
  expect_equal(nrow(pl$plan), nBuilt * length(RG) * 2L * 1L)
  expect_equal(nrow(pl$plan), 490L)                                                   # known size of this toy plan (49 splits)
  expect_setequal(unique(pl$plan$typeValidation), RG)
  expect_equal(anyDuplicated(pl$plan$modelName), 0L)
  expect_equal(length(unique(pl$plan$splitId)), nBuilt)
  expect_true(all(pl$plan$horizon %in% 1:2)); expect_true(all(pl$plan$testYear - pl$plan$historyEnd == pl$plan$horizon))
  expect_true(all(pl$checks$ok)); expect_gt(nrow(pl$checks), 0L)                      # every kept split passed the gates
  # training size is the same for every regime of a split
  expect_true(all(pl$plan[, data.table::uniqueN(nTrainS), by = splitId]$V1 == 1L))
})

test_that("replicates and covariate levels multiply the plan; model seeds are unique", {
  p2 <- toyPlan(nReplicates = 2L, covariateLevels = c(1, 2, 3))
  nB <- length(p2$bundles)
  expect_equal(nrow(p2$plan), nB * length(RG) * 3L * 2L)
  expect_true(any(grepl("_r2$|_r2_", p2$plan$groupId)))
  u <- unique(p2$plan[, .(splitId, numberOfCovariates, replicate, modelSeed)])
  expect_equal(anyDuplicated(u$modelSeed), 0L)
  expect_identical(toyPlan()$plan$modelSeed, toyPlan()$plan$modelSeed)                 # seeds come from ids, not from chance
})

test_that("planRegimes selects what gets models; Refit names use the base regime's split", {
  expect_identical(refitBase(c("LaterYearsRefit", "RandomSplitPoolRefit", "LeakyRandom")), c("LaterYears", "RandomSplit", "LeakyRandom"))
  p <- toyPlan(planRegimes = c("LaterYears", "LaterYearsRefit"))
  expect_setequal(unique(p$plan$typeValidation), c("LaterYears", "LaterYearsRefit"))
  expect_equal(nrow(p$plan), length(p$bundles) * 2L * 2L)
  u <- p$plan[typeValidation == "LaterYearsRefit"]; expect_true(all(u$trainEndYear == u$historyEnd - 1L))      # refit regime: predictive validation's training end
})

test_that("the first forecast year can be restricted", {
  p <- toyPlan(firstForecastYear = 2010L)
  expect_true(all(p$plan$testYear >= 2010L)); expect_gt(nrow(p$plan), 0L)
})

test_that("splits that cannot be built are dropped and listed with their reason", {
  p <- toyPlan(minTest = 20L)                                                         # the test set is floor(0.5 * 60) = 30 cases: still fine
  expect_true(is.null(p$skipped) || nrow(p$skipped) < gridSize(2001, 2012, 4, 1, 1:2))
  ts <- unique(toyPlan()$plan$trainShare); expect_gt(diff(range(ts)), 0)                # splits keep between ~70% and ~85% of the status-quo training pool
  p2 <- toyPlan(minTrainFraction = mean(range(ts)))                                     # a threshold in the middle: some splits are kept, some dropped
  expect_gt(nrow(p2$skipped), 0L); expect_gt(length(p2$bundles), 0L)
  expect_true(all(c("splitId", "reason") %in% names(p2$skipped))); expect_true(all(grepl("blocking leaves only", p2$skipped$reason)))
  expect_equal(length(p2$bundles) + nrow(p2$skipped), gridSize(2001, 2012, 4, 1, 1:2))
})

test_that("FIX 1: a plan in which no split can be built stops with a clear message", {
  # (INSPECTION.md, oddity 1) before the fix the message said that an internal column ('windowStart' or 's') was missing
  expect_error(toyPlan(minTest = 1000L), "no split can be built: all [0-9]+ candidate splits were dropped")
  expect_error(toyPlan(minTest = 1000L), "test set too small")                           # the reasons of the dropped splits are part of the message
  expect_error(toyPlan(startYear = 2001L, endYear = 2003L), "no split can be built: the years 2001 to 2003 are too short")      # a window shorter than minTrainYears + valYears
})

test_that("the experiment can run on the other two arms", {
  ps <- toyPlan(arm = "newPlaces", regimes = NULL, minVal = 5L, minTrainFraction = 0.4, newPlacesTestShare = 0.25, newPlacesValShare = 0.25)
  expect_gt(nrow(ps$plan), 0L); expect_setequal(unique(ps$plan$typeValidation), NEW_PLACES_REGIMES); expect_true(all(ps$plan$arm == "newPlaces"))
  expect_true(all(ps$checks$ok))
  pn <- toyPlan(arm = "newUnits", regimes = NULL, minVal = 10L, minTest = 5L, minTrainFraction = 0.3, unitValShare = 0.3)
  expect_gt(nrow(pn$plan), 0L); expect_setequal(unique(pn$plan$typeValidation), NEW_UNITS_REGIMES); expect_true(all(pn$plan$arm == "newUnits"))
  expect_true(all(pn$checks$ok))
})

test_that("manifests: written once, read back, audited, and tampering is detected", {
  pl <- toyPlan(); d <- file.path(tempfile("manifests"))
  writeManifests(pl$bundles, d)
  expect_equal(length(list.files(d)), sum(vapply(pl$bundles, function(b) length(b$splits), integer(1))))
  sid <- names(pl$bundles)[1]; mf <- readManifest(d, sid, "RandomSplit")
  expect_equal(as.data.frame(mf[order(set, row)]), as.data.frame(pl$bundles[[sid]]$splits$RandomSplit[order(set, row)]))
  expect_error(readManifest(d, "no_such_split", "RandomSplit"), "Manifest not found")
  writeManifests(pl$bundles, d)                                                        # the same manifests again: allowed (idempotent)
  au <- auditManifests(idx, pl$plan, d, pl$spatial)
  expect_true(all(au$ok)); expect_gt(nrow(au), 100L)
  # a differing manifest is refused, not overwritten
  b2 <- pl$bundles[sid]; b2[[sid]]$splits$RandomSplit <- data.table::copy(b2[[sid]]$splits$RandomSplit)[-1]
  expect_error(writeManifests(b2, d), "Existing manifest differs")
  # a tampered file on disk (a test case moved into training) is caught by the audit
  mf2 <- data.table::copy(mf); mf2$row[which(mf2$set == "train")[1]] <- mf2$row[which(mf2$set == "test")[1]]
  saveRDS(mf2, file.path(d, paste0(sid, "__RandomSplit.rds")))
  expect_error(auditManifests(idx, pl$plan, d, pl$spatial), "FAILED")
})
