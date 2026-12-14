# The analysis functions take a data.frame with documented columns (resultSchema()).
quiet <- function(x) suppressWarnings(suppressMessages(x))
fileTable <- resultFiles

test_that("the documented schema and the validator agree: every required column is checked, every type is checked", {
  s <- resultSchema("results"); expect_true(all(c("table", "column", "type", "required", "usedBy", "meaning") %in% names(resultSchema())))
  ok <- as.data.frame(transvalToyResults); expect_silent(transval:::.validateResults(ok))
  for (cl in s$column[s$required]) { bad <- ok[, setdiff(names(ok), cl), drop = FALSE]
    expect_error(transval:::.validateResults(bad), cl, fixed = TRUE, info = paste("required column", cl)) }
  for (i in seq_len(nrow(s))) if (s$column[i] %in% names(ok)) { bad <- ok
    bad[[s$column[i]]] <- if (s$type[i] == "numeric") as.character(bad[[s$column[i]]]) else as.numeric(seq_len(nrow(bad)))
    expect_error(transval:::.validateResults(bad), paste0("column `", s$column[i], "`"), fixed = TRUE, info = paste("type of", s$column[i])) }
  # the optional columns are exactly those that are not required, and the loss columns are optional in pairs
  expect_setequal(s$column[!s$required], c("valLossCal", "testLossCal", "valLossBest", "testLossMean", "trainShare"))
  for (tb in c("paired", "models")) { st <- resultSchema(tb); st <- st[st$column != "contrasts", ]
    d <- as.data.frame(matrix(1, 2, nrow(st), dimnames = list(NULL, st$column))); d[st$type == "character"] <- "a"
    for (cl in st$column[st$required]) expect_error(transval:::.validateTable(d[, setdiff(names(d), cl), drop = FALSE], tb, "f"), cl, fixed = TRUE) }
})

test_that("the schema listed in the manual page is the schema that is checked", {
  rdFile <- testthat::test_path("..", "..", "man", "resultSchema.Rd")
  txt <- if (file.exists(rdFile)) paste(readLines(rdFile, warn = FALSE), collapse = " ") else {
    db <- tryCatch(tools::Rd_db("transval"), error = function(e) NULL); skip_if(is.null(db) || is.null(db[["resultSchema.Rd"]]), "manual page not available")
    paste(utils::capture.output(tools::Rd2txt(db[["resultSchema.Rd"]], options = list(underline_titles = FALSE))), collapse = " ") }
  txt <- gsub("\\s+", " ", txt); m <- regmatches(txt, regexpr("The columns are: [^.]*\\.", txt))
  expect_length(m, 1L)
  listed <- strsplit(gsub("^The columns are: |\\.$", "", m), ", | and ")[[1]]
  expect_setequal(listed, setdiff(unique(resultSchema()$column), character(0)))
})

test_that("clear errors: not a table, empty table, missing columns, wrong types, unknown regimes, no losses, nothing left", {
  ok <- as.data.frame(transvalToyResults)
  expect_error(analyzeRegimes("some/folder", nCovariatesAll = 50), "must be a data.frame", fixed = TRUE)
  expect_error(analyzeRegimes(ok[0, ], nCovariatesAll = 50), "has no rows", fixed = TRUE)
  expect_error(analyzeRegimes(ok[, setdiff(names(ok), c("horizon", "testYear"))], nCovariatesAll = 50), "missing required column(s): testYear, horizon", fixed = TRUE)
  b <- ok; b$testYear <- as.character(b$testYear); expect_error(analyzeRegimes(b, nCovariatesAll = 50), "column `testYear` of `results` must be numeric but is character", fixed = TRUE)
  b <- ok; b$typeValidation[1] <- "FancyCV"; expect_error(analyzeRegimes(b, nCovariatesAll = 50), "unknown regime label(s) in `typeValidation`: FancyCV", fixed = TRUE)
  b <- ok[, setdiff(names(ok), c("valLossCal", "testLossCal", "valLossBest"))]; expect_error(analyzeRegimes(b, nCovariatesAll = 50), "needs the losses", fixed = TRUE)
  expect_error(analyzeRegimes(ok, nCovariatesAll = 50, excludeRegimes = unique(ok$typeValidation)), "no models are left", fixed = TRUE)
  expect_error(compareValidationArms(list(1), list(2)), "does not come from analyzeRegimes", fixed = TRUE)
  expect_error(compareRefit(ok[, setdiff(names(ok), "realized")], ok), "missing required column", fixed = TRUE)
  expect_error(compareValidationArms(1, 2), "expected a data.frame", fixed = TRUE)
})

test_that("a data.table and a data.frame give the same analysis: tables, written files, and the input is not modified", {
  skip_if_not_installed("lme4")
  d <- synthResults(file.path(tempfile("res"), "m"), tests = 2012:2019); tab <- fileTable(d); tab0 <- data.table::copy(tab)
  oF <- tempfile("anaF"); oD <- tempfile("anaD")
  rF <- quiet(analyzeRegimes(tab, oF, nCovariatesAll = 50, excludeRegimes = character(0)))
  rD <- quiet(analyzeRegimes(tab, oD, nCovariatesAll = 50, excludeRegimes = character(0)))
  expect_identical(rD, rF)                                                  # every returned table, and the two attached tables, bit-identical
  expect_identical(tab, tab0)                                               # the input was not changed by reference
  fF <- sort(list.files(oF, recursive = TRUE)); expect_identical(fF, sort(list.files(oD, recursive = TRUE)))
  expect_identical(unname(tools::md5sum(file.path(oF, fF))), unname(tools::md5sum(file.path(oD, fF))))      # every output file byte-identical
  rN <- quiet(analyzeRegimes(as.data.frame(tab), nCovariatesAll = 50, excludeRegimes = character(0)))       # outDir = NULL: nothing written, same tables
  expect_identical(rN, rF)
  expect_identical(analysisTables(rF)$models, attr(rF, "models")); expect_true(all(c("realized", "reported") %in% names(analysisTables(rF)$models)))
})

test_that("the comparisons take data frames, the analysis object or folders, and agree", {
  skip_if_not_installed("lme4")
  dA <- synthResults(file.path(tempfile("A"), "m"), tests = 2012:2019); dB <- synthResults(file.path(tempfile("B"), "m"), tests = 2012:2019, shift = c(LaterYears = -0.05))
  oA <- tempfile("oA"); oB <- tempfile("oB")
  rA <- quiet(analyze(dA, oA, 50, excludeRegimes = character(0))); rB <- quiet(analyze(dB, oB, 50, excludeRegimes = character(0)))
  viaFolder <- compareValidationArms(oA, oB)
  viaFrames <- compareValidationArms(data.table::fread(file.path(oA, "pairedContrasts_perSplit.csv")), as.data.frame(data.table::fread(file.path(oB, "pairedContrasts_perSplit.csv"))))
  expect_identical(viaFrames, viaFolder)                                    # a data.frame read from the same file: bit-identical
  viaObject <- compareValidationArms(rA, rB)
  expect_equal(viaObject, viaFolder, tolerance = 1e-10)                     # the in-memory table differs from its csv file only in the last digits that fwrite drops
  expect_equal(viaObject[contrast == "LaterYears_minus_RandomSplit"]$estimate, -0.05, tolerance = 0.002)
  # refit and added regime from data frames
  main <- rA; refit <- data.table::copy(analysisTables(rA)$models)[typeValidation %in% c("LaterYears", "RandomSplit")]
  refit[, `:=`(typeValidation = paste0(typeValidation, "Refit"), realized = realized + ifelse(typeValidation == "LaterYears", -0.06, -0.02), reported = reported - 0.01)]
  cr <- compareRefit(main, refit); one <- cr[contrast == "effect of refitting LaterYears" & horizon == "all"]
  expect_equal(one$estimate, -0.06, tolerance = 1e-8); expect_equal(one$nYears, 8L)
  crF <- compareRefit(data.table::fread(file.path(oA, "allModels.csv")), as.data.frame(refit)); expect_equal(crF, cr, tolerance = 1e-10)
  add <- data.table::copy(analysisTables(rA)$models)[typeValidation == "LaterYears"][, `:=`(typeValidation = "LaterYearsUnits", realized = realized + 0.03)]
  ca <- compareAddedRegime(main, add); expect_equal(ca[contrast == "LaterYearsUnits minus LaterYears" & scope == "all"]$estimate, 0.03, tolerance = 1e-8)
  expect_error(compareAddedRegime(main, add, regime = "NoSuchRegime"), "is not in `addDir`", fixed = TRUE)
  expect_error(compareAddedRegime(main, add[, setdiff(names(add), "reported"), with = FALSE]), "needs the column `reported`", fixed = TRUE)
})

test_that("known answer on the shipped toy results: the data.frame workflow recovers the built-in truth", {
  skip_if_not_installed("lme4")
  expect_true(is.data.frame(transvalToyResults)); expect_equal(nrow(transvalToyResults), 288L)
  r <- quiet(analyzeRegimes(transvalToyResults, nCovariatesAll = 50, excludeRegimes = character(0)))
  tr <- attr(transvalToyResults, "truth"); h <- c(1, 2, 4); k <- c(2, 10, 50)
  humpMean <- mean(0.04 * exp(-(log2(k) - 3.5)^2 / 2))
  expLY <- tr$realisedLossAtHorizon1[["LaterYears"]] + tr$extraLossPerYearBeyondFirst[["LaterYears"]] * mean(h - 1)
  expRS <- tr$realisedLossAtHorizon1[["RandomSplit"]] + tr$extraLossPerYearBeyondFirst[["RandomSplit"]] * mean(h - 1) + humpMean
  g <- r$contrasts_pooled[contrast == "LaterYears_minus_RandomSplit"]
  expect_equal(g$estimate, expLY - expRS, tolerance = 0.02); expect_equal(g$nYears, 8L); expect_equal(g$nNegative, 8L)       # the forecast year is the unit; later years win in every year
  op <- r$optimism_pooled; expect_gt(op[typeValidation == "RandomSplit"]$estimate, op[typeValidation == "LaterYears"]$estimate + 0.08)
  expect_lt(abs(op[typeValidation == "LaterYears"]$estimate - tr$optimism[["LaterYears"]]), 0.006)
  expect_lt(r$contrasts_pooled[contrast == "LaterYears_minus_RandomBlocks"]$estimate, 0)
  expect_true(all(r$contrasts_by_horizon[contrast == "LaterYears_minus_RandomSplit"]$estimate < 0))
  # the gap of the random split grows with the horizon, as built in
  hh <- r$contrasts_by_horizon_each[contrast == "LaterYears_minus_RandomSplit"][order(horizon)]; expect_true(all(diff(hh$estimate) < 0))
})

test_that("the toy results load with data() like in established packages", {
  skip_if(!"transval" %in% rownames(utils::installed.packages()), "package not installed (tests run with load_all)")
  e <- new.env(); utils::data("transvalToyResults", package = "transval", envir = e)
  expect_true(exists("transvalToyResults", envir = e)); expect_identical(dim(e$transvalToyResults), dim(transval::transvalToyResults))
})
