# Tests of the generalised functions (inputs are objects, settings are any named list, column names are arguments):
# noveltyCases, settingsStamp / checkSettingsStamp / checkLinkedStamp, buildStrataCaseIndex.
idx <- toyIdx()

# ---------------------------------------------------------------- featuresForLevel
test_that("featuresForLevel takes the first k features of a ranking, Inf takes all", {
  rk <- data.frame(Feature = c("a", "b", "c", "d"))
  expect_identical(featuresForLevel(rk, 2), c("a", "b")); expect_identical(featuresForLevel(rk, Inf), c("a", "b", "c", "d")); expect_identical(featuresForLevel(rk, 10), c("a", "b", "c", "d"))
})

# ---------------------------------------------------------------- noveltyCases
nvSetup <- function() {
  suppressMessages(utils::capture.output(pl <- generatePlan(idx, startYear = 2001L, endYear = 2012L, minTrainYears = 4L, horizons = 1L, covariateLevels = c(1, 2), blockKm = 50, bufferKm = 10,
    minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L, regimes = c("LaterYears", "RandomSplit", "RandomBlocks", "LaterYearsBlocks"))))
  sel <- unique(pl$plan$splitId)[1:2]; plan <- pl$plan[splitId %in% sel]
  md <- tempfile("man"); writeManifests(pl$bundles[sel], md)
  X <- as.matrix(as.data.frame(transvalToy)[, c("x1", "x2", "x3")])
  rk <- stats::setNames(lapply(seq_len(nrow(unique(plan[, .(windowStart, historyEnd)]))), function(i) data.frame(Feature = c("x1", "x2", "x3"), Importance = c(3, 2, 1))),
                        unique(plan[, sprintf("s%d_e%d", windowStart, historyEnd)]))
  set.seed(2); pc <- stats::setNames(lapply(plan$modelName, function(nm) { sid <- plan[modelName == nm]$splitId; rg <- plan[modelName == nm]$typeValidation
    m <- readManifest(md, sid, rg); data.table::data.table(row = m$row[m$set == "test"], set = "test", lossCal = stats::rnorm(sum(m$set == "test"))) }), plan$modelName)
  list(plan = plan, md = md, X = X, rk = rk, pc = pc, sel = sel)
}

test_that("noveltyCases: one DI per test case, equal across regimes, equal to the DI computed by hand, accessors and folder inputs agree", {
  s <- nvSetup()
  cs <- noveltyCases(s$plan, s$X, s$md, s$rk, s$pc, levels = c(1, 2), nSample = 200L, verbose = FALSE)
  expect_named(cs, c("splitId", "testYear", "level", "regime", "row", "lossCal", "DI"))
  expect_equal(nrow(cs), sum(vapply(s$pc, nrow, integer(1))))                       # one row per test case of every model
  expect_true(all(is.finite(cs$DI)) && all(cs$DI >= 0))
  expect_true(all(cs[, data.table::uniqueN(round(DI, 12)), by = .(splitId, level, row)]$V1 == 1L))   # ONE novelty value per test case, whatever the regime
  expect_setequal(unique(cs$regime), c("LaterYears", "RandomSplit", "RandomBlocks", "LaterYearsBlocks"))
  # by hand for one split and level
  sid <- s$sel[1]; k <- 2; ref <- readManifest(s$md, sid, "LaterYears"); r <- ref$row[ref$set == "train"]; t <- ref$row[ref$set == "test"]
  ff <- c("x1", "x2"); w <- c(3, 2) / mean(c(3, 2)); Xr <- s$X[r, ff]; mu <- colMeans(Xr); sg <- apply(Xr, 2, stats::sd)
  zs <- function(M) sweep(sweep(sweep(M, 2, mu), 2, sg, "/"), 2, w, "*")
  hand <- noveltyDI(zs(Xr), zs(s$X[t, ff]), nSample = 200L, seed = stringSeed(paste("novelty", sid, k)))$di
  got <- unique(cs[splitId == sid & level == k, .(row, DI)])[match(t, row)]$DI
  expect_equal(got, hand)
  # accessor functions give the same table as the list / folder inputs
  cs2 <- noveltyCases(s$plan, s$X, function(sid, rg) readManifest(s$md, sid, rg), function(ws, he) s$rk[[sprintf("s%d_e%d", ws, he)]], function(nm) s$pc[[nm]], levels = c(1, 2), nSample = 200L, verbose = FALSE)
  expect_identical(cs, cs2)
  expect_identical(cs, noveltyCases(s$plan, s$X, s$md, s$rk, s$pc, levels = c(1, 2), nSample = 200L, verbose = FALSE))     # deterministic
})

test_that("noveltyCases: a missing per-case result is skipped with a warning, a missing ranking or a wrong test set stops", {
  s <- nvSetup()
  pc <- s$pc; pc[[s$plan$modelName[1]]] <- NULL
  expect_warning(cs <- noveltyCases(s$plan, s$X, s$md, s$rk, pc, levels = c(1, 2), nSample = 200L, verbose = FALSE), "per-case results were missing")
  expect_false(s$plan$modelName[1] %in% character(0)); expect_lt(nrow(cs), sum(vapply(s$pc, nrow, integer(1))))
  expect_error(noveltyCases(s$plan, s$X, s$md, s$rk[-1], s$pc, levels = c(1, 2), verbose = FALSE), "no ranking for the window")
  bad <- s$pc; bad[[s$plan$modelName[1]]] <- data.table::copy(bad[[s$plan$modelName[1]]])[-1]
  expect_error(noveltyCases(s$plan, s$X, s$md, s$rk, bad, levels = c(1, 2), verbose = FALSE), "differ from the manifest's test set")
  expect_error(noveltyCases(s$plan, as.data.frame(s$X), s$md, s$rk, s$pc, verbose = FALSE), "numeric matrix")
})

# ---------------------------------------------------------------- settings stamp
test_that("settingsStamp: sorted, hashed, and the hash ignores order and storage type", {
  a <- settingsStamp(list(lr = 0.001, epochs = 100L, data = "v2")); b <- settingsStamp(list(data = "v2", epochs = 100L, lr = 0.001))
  expect_identical(names(a), c("data", "epochs", "lr")); expect_identical(attr(a, "hash"), attr(b, "hash")); expect_match(attr(a, "hash"), "^[0-9a-f]{32}$")
  expect_false(identical(attr(a, "hash"), attr(settingsStamp(list(lr = 0.01, epochs = 100L, data = "v2")), "hash")))
  expect_length(stampDifferences(a, settingsStamp(list(lr = 0.001, epochs = 100, data = "v2"))), 0L)         # integer vs double storage of the same number
  expect_identical(stampDifferences(a, settingsStamp(list(lr = 0.01, epochs = 100L, data = "v3"))), c("data", "lr"))
  expect_identical(stampDifferences(a, settingsStamp(list(lr = 0.001, epochs = 100L))), "data")             # a setting that is absent counts as a difference
  expect_error(settingsStamp(list(1, 2)), "fully named list")
})

test_that("checkSettingsStamp: written, match, refused on other settings, unstamped results, adoption, read-only stage", {
  withr_env <- Sys.getenv("TRANSVAL_ADOPT_STAMP"); Sys.setenv(TRANSVAL_ADOPT_STAMP = ""); on.exit(Sys.setenv(TRANSVAL_ADOPT_STAMP = withr_env), add = TRUE)
  st <- settingsStamp(list(lr = 0.001, epochs = 100L)); pat <- "_result[.]csv$"
  d <- file.path(tempfile("run"), "results")
  expect_identical(checkSettingsStamp(d, st, pat), "written"); expect_true(file.exists(file.path(d, "settingsStamp.rds")))
  expect_identical(checkSettingsStamp(d, st, pat), "match")
  expect_length(list.files(d, all.files = TRUE, pattern = "^\\.stamp_"), 0L)                                  # no temporary file left behind
  writeLines("x", file.path(d, "m1_result.csv")); expect_identical(checkSettingsStamp(d, st, pat), "match")
  expect_error(checkSettingsStamp(d, settingsStamp(list(lr = 0.01, epochs = 100L)), pat), "differs in: lr; lr: stamped 0.001, this run 0.01")
  expect_error(checkSettingsStamp(d, settingsStamp(list(lr = 0.001, epochs = 50L)), pat), "differs in: epochs")
  d2 <- file.path(tempfile("run"), "results"); dir.create(d2, recursive = TRUE); writeLines("x", file.path(d2, "old_result.csv"))
  expect_error(checkSettingsStamp(d2, st, pat), "no settingsStamp.rds")
  expect_identical(checkSettingsStamp(d2, st, pat, writeIfMissing = FALSE), "missing"); expect_false(file.exists(file.path(d2, "settingsStamp.rds")))
  expect_identical(checkSettingsStamp(d2, st, pat, adopt = TRUE), "adopted"); expect_identical(checkSettingsStamp(d2, st, pat), "match")
  Sys.setenv(TRANSVAL_ADOPT_STAMP = "1"); d3 <- file.path(tempfile("run"), "results"); dir.create(d3, recursive = TRUE); writeLines("x", file.path(d3, "old_result.csv"))
  expect_identical(checkSettingsStamp(d3, st, pat), "adopted")
})

test_that("checkLinkedStamp: the stamp of an intermediate product must agree with the current run", {
  withr_env <- Sys.getenv("TRANSVAL_ADOPT_STAMP"); Sys.setenv(TRANSVAL_ADOPT_STAMP = ""); on.exit(Sys.setenv(TRANSVAL_ADOPT_STAMP = withr_env), add = TRUE)
  st <- settingsStamp(list(lr = 0.001)); d <- tempfile("rank"); dir.create(d)
  expect_error(checkLinkedStamp(d, st, "covariate ranking"), "covariate ranking in .* has no settingsStamp.rds")
  expect_identical(checkLinkedStamp(d, st, adopt = TRUE), "adopted-unchecked")
  saveRDS(st, file.path(d, "settingsStamp.rds")); expect_identical(checkLinkedStamp(d, st), "match")
  expect_error(checkLinkedStamp(d, settingsStamp(list(lr = 0.01)), "covariate ranking"), "other settings than this run \\(differs in: lr\\)")
})

# ---------------------------------------------------------------- strata index
mkStrata <- function(nStrata = 6L, steps = 4L) {
  data.frame(stratum = rep(seq_len(nStrata), each = steps), chosen = rep(c(TRUE, rep(FALSE, steps - 1L)), nStrata), unit = rep(c("a", "b"), each = nStrata / 2 * steps),
             year = rep(2001L:2003L, each = 2L * steps), x = rep(seq_len(nStrata) * 10, each = steps), y = 5, burst = rep(c(1, 1, 2), each = 2 * steps))
}
test_that("buildStrataCaseIndex: one row per stratum, taken from the first row, same shape as buildCaseIndex", {
  tab <- mkStrata(); ix <- buildStrataCaseIndex(tab, steps = 4L)
  expect_equal(nrow(ix), 6L); expect_identical(ix$row, 1:6); expect_identical(ix$unit, c("a", "a", "a", "b", "b", "b")); expect_identical(ix$year, c(2001L, 2001L, 2002L, 2002L, 2003L, 2003L))
  expect_identical(ix$x, c(10, 20, 30, 40, 50, 60)); expect_identical(ix$stratum, as.character(1:6)); expect_identical(ix$groupKey, ix$stratum)
  expect_true(all(c("row", "unit", "year", "x", "y") %in% names(ix)))
  expect_identical(buildStrataCaseIndex(tab, steps = 4L, groupCol = "burst")$groupKey, paste(ix$unit, c(1, 1, 1, 1, 2, 2), sep = "_"))
  tab2 <- tab; names(tab2)[1:2] <- c("indiv_step_id", "case_"); names(tab2)[3] <- "id"
  expect_identical(buildStrataCaseIndex(tab2, steps = 4L, strataCol = "indiv_step_id", chosenCol = "case_", unitCol = "id"), ix)      # any column names can be passed
  # it feeds the split builders like any case index (a stratum is the case)
  expect_s3_class(ix, "data.table")
})
test_that("buildStrataCaseIndex: every structural problem stops with a message", {
  tab <- mkStrata()
  expect_error(buildStrataCaseIndex(tab[-1, ], steps = 4L), "multiple of 4")
  expect_error(buildStrataCaseIndex(tab[, setdiff(names(tab), "chosen")], steps = 4L), "missing columns: chosen")
  t2 <- tab; t2$chosen[1] <- FALSE; expect_error(buildStrataCaseIndex(t2, steps = 4L), "chosen item must be first and unique")
  t3 <- tab; t3$chosen[2] <- TRUE; expect_error(buildStrataCaseIndex(t3, steps = 4L), "chosen item must be first and unique")
  t4 <- tab[c(2, 1, 3:nrow(tab)), ]; expect_error(buildStrataCaseIndex(t4, steps = 4L), "chosen item")
  t5 <- tab; t5$stratum[4] <- 99L; expect_error(buildStrataCaseIndex(t5, steps = 4L), "contiguous blocks")
  t6 <- tab; t6$stratum[5:8] <- 1L; expect_error(buildStrataCaseIndex(t6, steps = 4L), "duplicated stratum ids")
  t7 <- tab; t7$x[1] <- NA; expect_error(buildStrataCaseIndex(t7, steps = 4L), "NA in unit, year or coordinates")
})
