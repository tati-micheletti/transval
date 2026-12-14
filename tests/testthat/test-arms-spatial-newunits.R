idx <- toyIdx(); sp <- toySpatial(idx)
toyNewPlaces <- function(...) {
  a <- list(idx = idx, s = 2001L, e = 2008L, testYear = 2010L, seed = 77L, spatial = sp, testShare = 0.25, valShare = 0.25, minTrain = 100L, minVal = 5L, minTest = 10L, minTrainFraction = 0.4)
  a[names(list(...))] <- list(...); do.call(buildNewPlacesSplits, a)
}
toyNewUnits <- function(...) {
  a <- list(idx = idx, s = 2001L, e = 2008L, testYear = 2009L, seed = 5L, valShare = 0.3, minTrain = 100L, minVal = 10L, minTest = 5L, minTrainFraction = 0.3)
  a[names(list(...))] <- list(...); do.call(buildNewUnitsSplits, a)
}

test_that("spatial-test arm: the test cases lie in blocks that no regime trains or validates on", {
  st <- toyNewPlaces()
  expect_true(st$ok); expect_setequal(names(st$splits), NEW_PLACES_REGIMES)
  v <- verifyNewPlacesSplits(idx, st, 2001, 2008, 2010, "st", sp)
  expect_true(all(v$ok))
  testRows <- rowsOf(st$splits$LaterYears, "test"); zone <- blockZone(idx, st$testBlocks, sp)
  expect_true(all(idx$year[testRows] == 2010L)); expect_true(all(zone[testRows]))
  for (rg in names(st$splits)) {
    tv <- c(rowsOf(st$splits[[rg]], "train"), rowsOf(st$splits[[rg]], "val"))
    expect_false(any(zone[tv]), label = paste("no train/val case in the test zone:", rg))
    expect_false(anyDuplicated(st$splits[[rg]]$row) > 0)
  }
  sz <- vapply(st$splits, function(m) c(sum(m$set == "train"), sum(m$set == "val"), sum(m$set == "test")), numeric(3))
  expect_true(all(apply(sz, 1, function(v) length(unique(v)) == 1L)))                 # equal train, validation and test sizes in all four regimes
})

test_that("spatial-test arm: a training case inside the test zone is caught", {
  st <- toyNewPlaces(); zone <- blockZone(idx, st$testBlocks, sp)
  cand <- which(zone & idx$year <= 2008L)
  expect_gt(length(cand), 0L)
  bad <- contaminate(st, "RandomSplit", "train", 1, cand[1])
  expect_error(verifyNewPlacesSplits(idx, bad, 2001, 2008, 2010, "st", sp), "T3 RandomSplit")
  # a test set that differs between regimes
  other <- setdiff(which(idx$year == 2010L & zone), rowsOf(st$splits$LaterYears, "test"))
  if (length(other)) expect_error(verifyNewPlacesSplits(idx, contaminate(st, "LaterYears", "test", 1, other[1]), 2001, 2008, 2010, "st", sp), "T2")
})

test_that("spatial-test arm: reproducible, can also hold out whole units, reports when too small", {
  expect_identical(toyNewPlaces()$splits, toyNewPlaces()$splits)
  w <- toyNewPlaces(withUnitHeldOut = TRUE)
  expect_true(w$ok); expect_true("LaterYearsUnits" %in% names(w$splits))
  expect_true(all(verifyNewPlacesSplits(idx, w, 2001, 2008, 2010, "w", sp)$ok))
  expect_false(toyNewPlaces(valShare = 0.001)$ok)
  expect_match(toyNewPlaces(minTest = 1000L)$reason, "test set too small")
})

test_that("new-units arm: held-out units are absent from every training and validation set, in every year", {
  na <- toyNewUnits()
  expect_true(na$ok); expect_setequal(names(na$splits), NEW_UNITS_REGIMES)
  expect_true(all(verifyNewUnitsSplits(idx, na, 2001, 2008, 2009, "na")$ok))
  held <- na$heldUnits
  expect_true(length(held) > 0L && length(held) < 60L)
  testRows <- rowsOf(na$splits$RandomSplit, "test")
  expect_true(all(idx$unit[testRows] %in% held)); expect_true(all(idx$year[testRows] == 2009L))
  for (rg in names(na$splits)) expect_false(any(idx$unit[c(rowsOf(na$splits[[rg]], "train"), rowsOf(na$splits[[rg]], "val"))] %in% held), label = rg)
  # predictive validation validates on the last year and on units absent from its training; the unit-grouped CV on as many units as predictive validation does
  pv <- na$splits$LaterYearsUnits; gc <- na$splits$RandomUnits
  expect_length(intersect(idx$unit[rowsOf(pv, "train")], idx$unit[rowsOf(pv, "val")]), 0L)
  expect_true(all(idx$year[rowsOf(pv, "val")] == 2008L))
  expect_equal(length(unique(idx$unit[rowsOf(gc, "val")])), length(unique(idx$unit[rowsOf(pv, "val")])))
  expect_equal(length(rowsOf(na$splits$RandomSplit, "train")), length(rowsOf(gc, "train")))        # equal training size
})

test_that("new-units arm: held-out units depend on the window only; a held-out unit in training is caught", {
  expect_identical(newUnitsHeldOut(idx, 2001L, 2008L), newUnitsHeldOut(idx, 2001L, 2008L))
  expect_identical(toyNewUnits(testYear = 2009L)$heldUnits, toyNewUnits(testYear = 2010L)$heldUnits)     # same window, other forecast year: same held-out units
  expect_false(identical(newUnitsHeldOut(idx, 2001L, 2008L), newUnitsHeldOut(idx, 2002L, 2008L)))
  na <- toyNewUnits(); bad <- contaminate(na, "RandomSplit", "train", 1, which(idx$unit %in% na$heldUnits & idx$year <= 2008L)[1])
  expect_error(verifyNewUnitsSplits(idx, bad, 2001, 2008, 2009, "na"), "N3 RandomSplit")
  # a unit in both training and validation of the unit-grouped CV
  g <- na$splits$RandomUnits; vu <- unique(idx$unit[rowsOf(g, "val")])
  cand <- which(idx$unit %in% vu & idx$year %in% 2001:2008 & !(seq_len(nrow(idx)) %in% g$row))
  if (length(cand)) expect_error(verifyNewUnitsSplits(idx, contaminate(na, "RandomUnits", "train", 1, cand[1]), 2001, 2008, 2009, "na"), "N4")
  expect_false(toyNewUnits(minTest = 1000L)$ok)
})
