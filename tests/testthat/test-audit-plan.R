# auditPlan(): the pre-launch comparison of a plan with its expected content
idx <- toyIdx()
RG <- c("LaterYears", "RandomSplit", "RandomBlocks", "LaterYearsBlocks", "LeakyRandom")
toyPlan <- function(...) {
  a <- list(idx = idx, startYear = 2001L, endYear = 2012L, minTrainYears = 4L, horizons = 1:2, covariateLevels = c(1, 2), blockKm = 50, bufferKm = 10,
            minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L, regimes = RG)
  a[names(list(...))] <- list(...)
  suppressMessages(utils::capture.output(res <- do.call(generatePlan, a))); res
}
pl <- toyPlan()
exp_ok <- list(nModels = nrow(pl$plan), nSplits = length(unique(pl$plan$splitId)), regimes = RG, levels = c(1, 2), horizons = 1:2, testYears = sort(unique(pl$plan$testYear)),
               modelsPerRegime = table(pl$plan$typeValidation), modelsPerLevel = table(pl$plan$numberOfCovariates), blockKm = 50, bufferKm = 10,
               trainSizeMedian = stats::median(pl$plan$nTrainS))

test_that("a plan that matches its expectations passes every item", {
  a <- auditPlan(pl, exp_ok)
  expect_true(all(a$pass)); expect_true(attr(a, "allPass"))
  expect_named(a, c("item", "expected", "observed", "pass"))
  expect_true(all(c("number of models", "regimes present", "leakage gates stored with the plan", "one training size per split (equal in all regimes)") %in% a$item))
})

test_that("a deliberately wrong expectation is flagged, and only that item", {
  bad <- auditPlan(pl, utils::modifyList(exp_ok, list(nModels = nrow(pl$plan) + 1L)))
  expect_false(attr(bad, "allPass")); expect_identical(bad$item[!bad$pass], "number of models")
  for (w in list(list(regimes = setdiff(RG, "LeakyRandom")), list(levels = c(1, 2, 5)), list(horizons = 1:3), list(blockKm = 100), list(trainSizeMedian = 2 * stats::median(pl$plan$nTrainS)),
                 list(modelsPerRegime = c(LaterYears = 1L)), list(modelsPerLevel = c(`1` = 1L, `2` = 1L)))) {
    a <- auditPlan(pl, w); expect_false(attr(a, "allPass"), info = names(w))
  }
  expect_error(auditPlan(pl, list(nModels = nrow(pl$plan) + 1L), stopOnFail = TRUE), "failed: number of models")
  expect_error(auditPlan(pl, list(noSuchItem = 1)), "unknown expectation")
})

test_that("a plan without stored gates or block settings cannot pass on those items", {
  a <- auditPlan(pl$plan, list(blockKm = 50))
  expect_false(attr(a, "allPass"))
  expect_true(all(c("spatial setting blockKm", "leakage gates stored with the plan") %in% a$item[!a$pass]))
})

test_that("a failed stored gate, a split with two training sizes and duplicated model names are caught", {
  p2 <- pl; p2$checks <- data.table::copy(p2$checks); p2$checks$ok[1] <- FALSE
  expect_false(attr(auditPlan(p2), "allPass"))
  p3 <- pl; p3$plan <- data.table::copy(p3$plan); p3$plan$nTrainS[1] <- p3$plan$nTrainS[1] + 1
  a3 <- auditPlan(p3); expect_false(a3$pass[a3$item == "one training size per split (equal in all regimes)"])
  p4 <- pl; p4$plan <- data.table::copy(p4$plan); p4$plan$modelName[2] <- p4$plan$modelName[1]
  a4 <- auditPlan(p4); expect_false(a4$pass[a4$item == "model names unique"])
})

test_that("settings are compared one by one", {
  a <- auditPlan(pl, list(settings = list(lr = 0.001, epochs = 100L)), settings = list(lr = 0.001, epochs = 100L))
  expect_true(all(a$pass[grepl("^setting ", a$item)]))
  b <- auditPlan(pl, list(settings = list(lr = 0.001, epochs = 100L)), settings = list(lr = 0.01, epochs = 100L))
  expect_identical(b$item[grepl("^setting ", b$item) & !b$pass], "setting lr")
  expect_false(auditPlan(pl, list(settings = list(lr = 0.001)))$pass[grepl("^settings$", auditPlan(pl, list(settings = list(lr = 0.001)))$item)])
})

test_that("stored manifests are re-verified, and a contaminated manifest fails the audit", {
  d <- tempfile("manifests"); writeManifests(pl$bundles, d)
  ok <- auditPlan(pl, list(), manifestDir = d, idx = idx)
  expect_true(all(ok$pass)); expect_true("stored manifests re-verified against the case index" %in% ok$item)
  sid <- names(pl$bundles)[1]; mf <- readManifest(d, sid, "RandomSplit")
  mf2 <- data.table::copy(mf); mf2$row[which(mf2$set == "train")[1]] <- mf2$row[which(mf2$set == "test")[1]]      # a test case moved into training
  saveRDS(mf2, file.path(d, paste0(sid, "__RandomSplit.rds")))
  bad <- auditPlan(pl, list(), manifestDir = d, idx = idx)
  expect_false(attr(bad, "allPass")); expect_false(bad$pass[bad$item == "stored manifests re-verified against the case index"])
  expect_error(auditPlan(pl, list(), manifestDir = d), "idx")
})
