idx <- toyIdx(); sp <- toySpatial(idx)

test_that("a main-design split builds all regimes and passes every leakage gate", {
  b <- toySplit(idx, sp)
  expect_true(b$ok)
  expect_setequal(names(b$splits), REGIMES)
  v <- verifyRegimeSplits(idx, b, 2001, 2008, 2009, "toy", sp)
  expect_true(all(v$ok)); expect_gt(nrow(v), 25L)
  # every regime: the three sets are disjoint
  for (rg in names(b$splits)) expect_false(anyDuplicated(b$splits[[rg]]$row) > 0, label = rg)
})

test_that("one shared test set in the forecast year, identical in every regime", {
  b <- toySplit(idx, sp)
  tests <- lapply(b$splits, rowsOf, st = "test")
  for (t in tests) expect_identical(sort(t), sort(tests[[1]]))
  expect_true(all(idx$year[tests[[1]]] == 2009L))
  expect_equal(length(tests[[1]]), 30L)                                    # floor(0.5 * 60 cases of 2009)
  expect_equal(unname(b$sizes[["nTest"]]), 30L)
})

test_that("training size is matched across ALL regimes; validation size in all but the two by-design smaller ones", {
  b <- toySplit(idx, sp)
  sz <- vapply(b$splits, function(m) c(train = sum(m$set == "train"), val = sum(m$set == "val"), test = sum(m$set == "test")), numeric(3))
  expect_equal(length(unique(sz["train", ])), 1L); expect_equal(length(unique(sz["test", ])), 1L)
  expect_equal(unname(sz["train", 1]), unname(b$sizes[["nTrain"]]))
  eq <- setdiff(colnames(sz), c("LaterYearsBlocks", "LaterYearsUnits"))
  expect_equal(length(unique(sz["val", eq])), 1L)
  expect_lt(sz["val", "LaterYearsBlocks"], sz["val", "LaterYears"])
  expect_equal(b$valSizes[["LaterYearsBlocks"]], b$valSizes[["LaterYearsUnits"]])      # the grouped predictive validation takes the size of predictive validation + spatial
  # the common training size is the smallest pool (spatial blocking loses its buffer)
  expect_equal(unname(b$sizes[["nTrain"]]), min(b$poolSizes))
  expect_lte(b$poolSizes[["RandomBlocks"]], b$poolSizes[["RandomSplit"]])
  expect_equal(b$trainShare, min(b$poolSizes) / b$poolSizes[["RandomSplit"]])
})

test_that("year rules of each regime", {
  b <- toySplit(idx, sp); yr <- idx$year
  u <- b$splits$LaterYears
  expect_true(all(yr[rowsOf(u, "train")] <= 2007L) && all(yr[rowsOf(u, "val")] == 2008L))      # predictive validation: validate on the last year only
  tv <- c(rowsOf(b$splits$RandomSplit, "train"), rowsOf(b$splits$RandomSplit, "val"))
  expect_true(all(yr[tv] >= 2001L & yr[tv] <= 2008L))
  expect_true(any(yr[rowsOf(b$splits$RandomSplit, "val")] < 2008L))                          # the status quo validates on random years of the pool
  it <- c(rowsOf(b$splits$LeakyRandom, "train"), rowsOf(b$splits$LeakyRandom, "val"))
  expect_true(all(yr[it] <= 2009L)); expect_false(any(it %in% rowsOf(b$splits$LeakyRandom, "test")))
  g <- b$splits$LaterYearsUnits                                                           # predictive validation on unseen units
  expect_length(intersect(idx$unit[rowsOf(g, "train")], idx$unit[rowsOf(g, "val")]), 0L)
  expect_true(all(yr[rowsOf(g, "val")] == 2008L))
  gc <- b$splits$RandomUnits
  expect_length(intersect(idx$unit[rowsOf(gc, "train")], idx$unit[rowsOf(gc, "val")]), 0L)
})

test_that("two validation years move the validation window", {
  b <- toySplit(idx, sp, valYears = 2L, minVal = 40L)
  expect_true(b$ok)
  u <- b$splits$LaterYears
  expect_true(all(idx$year[rowsOf(u, "val")] %in% 2007:2008) && all(idx$year[rowsOf(u, "train")] <= 2006L))
  expect_equal(b$valYears, 2L)
  expect_true(all(verifyRegimeSplits(idx, b, 2001, 2008, 2009, "v2", sp)$ok))
})

test_that("the same seed gives identical splits, a different seed different ones", {
  a <- toySplit(idx, sp); b <- toySplit(idx, sp); d <- toySplit(idx, sp, seed = 124L)
  expect_identical(a$splits, b$splits)
  expect_false(identical(a$splits$RandomSplit, d$splits$RandomSplit))
  expect_identical(rowsOf(toySplit(idx, sp, seed = 5L)$splits$LaterYears, "train"), rowsOf(toySplit(idx, sp, seed = 5L)$splits$LaterYears, "train"))
  # building a split must not disturb the caller's RNG
  set.seed(3); r1 <- runif(1); set.seed(3); invisible(toySplit(idx, sp)); expect_identical(runif(1), r1)
})

test_that("a subset of regimes can be requested; the spatial regimes then need blocks", {
  b <- toySplit(idx, sp, regimes = c("LaterYears", "RandomSplit", "LeakyRandom"))
  expect_setequal(names(b$splits), c("LaterYears", "RandomSplit", "LeakyRandom"))
  sz <- vapply(b$splits, function(m) c(sum(m$set == "train"), sum(m$set == "val"), sum(m$set == "test")), numeric(3))
  expect_true(all(apply(sz, 1, function(v) length(unique(v)) == 1L)))
  expect_gt(b$sizes[["nTrain"]], toySplit(idx, sp)$sizes[["nTrain"]])                          # nothing is trimmed to the spatial pool
  expect_error(toySplit(idx, NULL, regimes = c("LaterYears", "RandomBlocks")), "need `spatial`")
})

test_that("matchUnits restricts the LeakyRandom draw to units of the pool", {
  tab <- data.table::as.data.table(transvalToy); tab2 <- tab[!(unit == "u60" & year <= 2008)]
  i2 <- buildCaseIndex(tab2); s2 <- assignBlocks(i2, 50, 10, 4L, 1L)
  b <- toySplit(i2, s2, matchUnits = TRUE, regimes = c("LaterYears", "RandomSplit", "LeakyRandom"))
  expect_true(b$ok); expect_true(b$matchUnits)
  it <- c(rowsOf(b$splits$LeakyRandom, "train"), rowsOf(b$splits$LeakyRandom, "val"))
  expect_false("u60" %in% i2$unit[it])
  expect_true(all(verifyRegimeSplits(i2, b, 2001, 2008, 2009, "mu", s2)$ok))
})

test_that("splits that cannot be built are reported with a reason, not built", {
  expect_match(toySplit(idx, sp, testYear = 2020L)$reason, "test set too small")                # no case in the forecast year
  b <- toySplit(idx, sp, minTest = 500L); expect_false(b$ok); expect_match(b$reason, "test set too small \\(30\\)")
  b <- toySplit(idx, sp, minTrain = 5000L); expect_false(b$ok); expect_match(b$reason, "train/val too small")
  b <- toySplit(idx, sp, minTrainFraction = 0.99); expect_false(b$ok); expect_match(b$reason, "blocking leaves only")
  expect_error(toySplit(idx, sp, s = 2008L, e = 2008L, testYear = 2009L), "s <= e - valYears")  # one year of history cannot be split into train and validation
  expect_error(toySplit(idx, sp, e = 2009L, testYear = 2009L), "e < testYear")                  # the forecast year must be later than the history
})

test_that("edge cases: a single unit and an empty case index", {
  one <- buildCaseIndex(data.table::as.data.table(transvalToy)[unit == "u01"])
  b <- buildRegimeSplits(one, 2001, 2008, 2009, 1L, regimes = c("LaterYears", "RandomSplit"), minTrain = 1L, minVal = 1L, minTest = 1L, testFraction = 1)
  expect_true(b$ok); expect_equal(unname(b$sizes[["nTest"]]), 1L)
  expect_equal(sort(rowsOf(b$splits$LaterYears, "val")), which(one$year == 2008L))
  # grouped designs need more than one unit: reported, not crashed
  g <- buildRegimeSplits(one, 2001, 2008, 2009, 1L, regimes = c("LaterYears", "RandomSplit", "RandomUnits"), minTrain = 1L, minVal = 1L, minTest = 1L, testFraction = 1)
  expect_false(g$ok); expect_match(g$reason, "training too small after blocking")
  empty <- buildCaseIndex(data.table::as.data.table(transvalToy)[0])
  e <- buildRegimeSplits(empty, 2001, 2008, 2009, 1L, regimes = c("LaterYears", "RandomSplit"), minTest = 1L)
  expect_false(e$ok); expect_match(e$reason, "test set too small")
})

test_that("summariseRegimeSplit gives the composition of each set", {
  b <- toySplit(idx, sp); s <- summariseRegimeSplit(idx, b$splits$LaterYears, "toy", "LaterYears")
  expect_setequal(s$set, c("train", "val", "test")); expect_equal(s[set == "test"]$yearMin, 2009L); expect_equal(s[set == "val"]$yearMax, 2008L)
  expect_equal(s[set == "train"]$nCases, unname(b$sizes[["nTrain"]]))
})
