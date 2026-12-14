# Tests of the four fixes made to edge cases found when the code was inspected. Each test fails on the code before the fix and passes on the fixed code.
# (FIX 1, generatePlan with no buildable split, is tested in test-plan-manifests.R.)

# reference implementation of the hash (the original formula), used to find strings whose hash lands in the overflow range and to prove that other hashes are unchanged
refHash <- function(x) { h <- 5381; for (cc in utf8ToInt(x)) h <- (h * 33 + cc) %% 2147483647; h }
findTopHashString <- function() {
  M <- 2147483647
  for (i in 1:50000) {
    pre <- sprintf("search_prefix_%d_%d", i, i * i); hp <- refHash(pre)      # long enough that the hash has wrapped around
    cc <- (2147483620 - (hp * 33) %% M) %% M                       # code point of a last character that moves the hash to 2147483620 (in the top range)
    if (cc >= 1 && cc <= 1114111 && !(cc >= 55296 && cc <= 57343)) return(paste0(pre, intToUtf8(cc)))
  }
  stop("no string found")
}

test_that("FIX 2: stringSeed never returns a value that overflows when the builders add their offsets", {
  x <- findTopHashString()
  expect_gt(refHash(x), 2147483597)                                       # the original hash of this string is in the overflow range
  s <- stringSeed(x)
  expect_false(is.na(suppressWarnings(s + 50L)))                           # seed + 50L is the largest offset of a split builder
  expect_true(s >= 1L && s <= 2147483597L)
  # an arithmetic check on the builders themselves: a split with such a seed can be built
  idx <- toyIdx(); sp <- toySpatial(idx)
  b <- toySplit(idx, sp, seed = s, regimes = c("LaterYears", "RandomSplit", "RandomUnits"))
  expect_true(isTRUE(b$ok))
})

test_that("FIX 2: all hashes below the overflow range are identical to the original hash", {
  strs <- c("spatialBlocks", "", sprintf("split%03d", 1:300), sprintf("s2005_e%d_T%d", 2010:2020, 2011:2021), paste("novelty", "s2005_e2010_T2011", c(10, 50)))
  expect_identical(vapply(strs, stringSeed, integer(1), USE.NAMES = FALSE), as.integer(vapply(strs, function(z) max(1, refHash(z)), numeric(1), USE.NAMES = FALSE)))
})

test_that("FIX 3: .pickGroups gives the same answer for numeric and character group labels", {
  g <- rep(c(101, 205, 307, 412), times = c(30, 20, 25, 15)); rows <- seq_along(g)
  a <- transval:::.pickGroups(rows, g, 40, 5L); b <- transval:::.pickGroups(rows, as.character(g), 40, 5L)
  expect_false(is.null(a))                                                 # before the fix: NULL, the counts were looked up by position (NA)
  expect_equal(as.character(a$groups), as.character(b$groups)); expect_identical(a$valRows, b$valRows)
  expect_equal(length(a$valRows), 40L)
})

test_that("FIX 4: an empty training pool gives empty training sets, not NA rows (main, new-places and new-units builders)", {
  tab <- data.table::as.data.table(transvalToy)[year %in% 2008:2009]; idx <- buildCaseIndex(tab)        # no case in the training years 2001..2007
  b <- buildRegimeSplits(idx, s = 2001L, e = 2008L, testYear = 2009L, seed = 5L, regimes = c("LaterYears", "RandomSplit"), minTrain = 0L, minVal = 10L, minTest = 10L, minTrainFraction = 0)
  expect_true(isTRUE(b$ok))
  expect_equal(length(b$pools$RandomSplit), 0L); expect_false(anyNA(b$pools$RandomSplit))
  expect_false(anyNA(b$splits$RandomSplit$row)); expect_equal(sum(b$splits$RandomSplit$set == "train"), 0L)
  expect_equal(sum(b$splits$LaterYears$set == "train"), 0L)
  sp <- assignBlocks(idx, blockKm = 50, bufferKm = 10, nFolds = 4L, seed = 1L)
  bs <- buildNewPlacesSplits(idx, 2001L, 2008L, 2009L, 5L, spatial = sp, testShare = 0.25, valShare = 0.5, minTrain = 0L, minVal = 5L, minTest = 5L, minTrainFraction = 0)
  if (isTRUE(bs$ok)) expect_false(anyNA(bs$splits$RandomSplit$row))
  bn <- buildNewUnitsSplits(idx, 2001L, 2008L, 2009L, 5L, valShare = 0.5, minTrain = 0L, minVal = 2L, minTest = 5L, minTrainFraction = 0)
  if (isTRUE(bn$ok)) expect_false(anyNA(bn$splits$RandomSplit$row))
})
