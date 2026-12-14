idx <- toyIdx(); sp <- toySpatial(idx); b <- toySplit(idx, sp)
fails <- function(bundle, pattern) expect_error(verifyRegimeSplits(idx, bundle, 2001, 2008, 2009, "x", sp), pattern)

test_that("the clean split passes (so the failures below come from the contamination)", {
  expect_true(all(verifyRegimeSplits(idx, b, 2001, 2008, 2009, "x", sp)$ok))
})

test_that("a test case moved into the training set is caught (no case in two sets)", {
  fails(contaminate(b, "RandomSplit", "train", 1, rowsOf(b$splits$RandomSplit, "test")[1]), "L1 disjoint sets \\[RandomSplit\\]")
  fails(contaminate(b, "LeakyRandom", "train", 1, rowsOf(b$splits$LeakyRandom, "test")[1]), "L6 LeakyRandom contains no test case")
})

test_that("a validation-year case in predictive validation's training set is caught", {
  fails(contaminate(b, "LaterYears", "train", 1, which(idx$year == 2008L)[1]), "L4 LaterYears train years")
})

test_that("a duplicated case inside a regime is caught", {
  fails(contaminate(b, "RandomSplit", "train", 1, rowsOf(b$splits$RandomSplit, "train")[2]), "L1 disjoint sets")
})

test_that("a unit shared by training and validation of the unit-grouped CV is caught", {
  g <- b$splits$RandomUnits; valUnits <- unique(idx$unit[rowsOf(g, "val")])
  cand <- which(idx$unit %in% valUnits & idx$year %in% 2001:2008 & !(seq_len(nrow(idx)) %in% g$row))        # a case of a validation unit that is in no set (the trimmed last unit)
  skip_if(length(cand) == 0L, "no unused case of a validation unit in this split")
  fails(contaminate(b, "RandomUnits", "train", 1, cand[1]), "L7 Grouped: no unit in both train and validation")
})

test_that("a training case inside a validation block of the spatial regime is caught", {
  g <- b$splits$RandomBlocks; vb <- unique(sp$key[rowsOf(g, "val")])
  cand <- which(blockZone(idx, vb, sp) & idx$year %in% 2001:2008 & !(seq_len(nrow(idx)) %in% g$row))        # a buffered case that the regime correctly excluded
  expect_gt(length(cand), 0L)
  fails(contaminate(b, "RandomBlocks", "train", 1, cand[1]), "L8 Spatial: no training case in a validation block or its buffer")
})

test_that("unequal sizes, a differing test set and a wrong test year are caught", {
  bb <- b; m <- data.table::copy(bb$splits$RandomSplit); bb$splits$RandomSplit <- m[-which(m$set == "train")[1]]
  fails(bb, "L3 equal train/val/test sizes")
  other <- setdiff(which(idx$year == 2009L), rowsOf(b$splits$LaterYears, "test"))[1]
  fails(contaminate(b, "LaterYears", "test", 1, other), "L2 test set identical across regimes")
  wrong <- b; for (rg in names(wrong$splits)) wrong <- contaminate(wrong, rg, "test", 1, which(idx$year == 2005L)[1])
  fails(wrong, "L2 test set lies entirely in the forecast year")
})

test_that("the spatial regimes' gate needs the blocks", {
  expect_error(verifyRegimeSplits(idx, b, 2001, 2008, 2009, "x", spatial = NULL), "no spatial blocks given")
})

test_that("verifyRegimeManifest re-checks ONE manifest before training", {
  m <- b$splits$LaterYears; ex <- c(nTrain = sum(m$set == "train"), nVal = sum(m$set == "val"), nTest = sum(m$set == "test"))
  expect_true(verifyRegimeManifest(idx, m, "LaterYears", 2001, 2008, 2009, ex))
  unused <- setdiff(which(idx$year == 2009L), m$row)[1]                                  # a case of the forecast year that is not a test case: it must never be trained on
  mm <- data.table::copy(m); mm$row[which(mm$set == "train")[1]] <- unused
  expect_error(verifyRegimeManifest(idx, mm, "LaterYears", 2001, 2008, 2009, ex), "year rules violated")
  expect_error(verifyRegimeManifest(idx, m, "LaterYears", 2001, 2008, 2009, ex + c(1, 0, 0)), "Manifest sizes differ")
  dup <- data.table::copy(m); dup$row[2] <- dup$row[1]; expect_error(verifyRegimeManifest(idx, dup, "LaterYears", 2001, 2008, 2009, ex))
  expect_error(verifyRegimeManifest(idx, m, "NoSuchRegime", 2001, 2008, 2009, ex), "Unknown regime")
})
