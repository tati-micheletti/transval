#' NEW-UNITS ARM: forecasting for UNITS the models have never seen. The shared test strata of a split are the forecast-year strata of a
#' held-out set of units; ALL strata of those units, in every year, are removed from the pool of EVERY regime (training and validation), so nobody can use the unit
#' embedding or the unit's earlier years for the test strata. There is no spatial buffer: the unit of separation is the unit.
#' A spatially blocked "new place" can still contain a unit that was trained on (a unit that is not tied to one place can move between blocks).
#'
#' HELD-OUT UNITS are a function of the WINDOW (s, e) only (newUnitsHeldOut: seeded unit folds, one fold of nFolds, about 25% of the units), identical for every forecast
#' year and every regime of the window. That is what keeps the per-window covariate ranking valid: the rank stage excludes the same units (rankCovariates(excludeUnits = ...)),
#' so neither the ranking nor any model has seen a unit of the test set in any year.
#'
#' One split = (s, e, T) as in buildRegimeSplits. Steps:
#'  1. TEST = the year-T strata of the held-out units (all of them). Pool U' = strata of years s..e of the units that are NOT held out.
#'  2. predictive validation's training years are s..e-v, its validation years e-v+1..e (v = valYears). m = floor(valShare * number of validation-year strata of U').
#'  3. Regimes (the SAME validation size m and the same training size):
#'     * LaterYearsUnits   predictive validation: validation = last-year strata of whole units (random order until m strata; the last unit trimmed); those units are absent from training in every year;
#'     * RandomSplit         status quo: U' re-allocated at random, validation = m strata;
#'     * RandomUnits  unit-grouped CV: validation = as many whole units of U' as predictive validation validates on (same NUMBER of units, random draw), with all their strata in all years; training excludes ALL strata of those units.
#'                             Its validation therefore has a DIFFERENT number of strata than m, larger or smaller depending on which units are drawn (training and test sizes are equal in all regimes; predictive validation and status quo validate on m strata).
#'  4. EQUAL TRAINING SIZE by random subsampling to the smallest training pool (as in the other designs); splits where that leaves less than minTrainFraction of the status-quo pool are skipped.
#' @export
NEW_UNITS_REGIMES <- c("LaterYearsUnits", "RandomSplit", "RandomUnits")

#' The units held out in window s..e: one seeded fold of nFolds over all units that appear from year s on (so the set does not depend on the forecast year).
#' @export
newUnitsHeldOut <- function(idx, s, e, nFolds = 4L) {
  ids <- sort(unique(as.character(idx$unit[idx$year >= s])))
  # NOTE: the two strings below are hashed into the fold seeds; changing them changes which units are held out
  fold <- withSeed(stringSeed(paste("newUnitsFolds", s, e)), sample(rep_len(seq_len(nFolds), length(ids))))
  k <- withSeed(stringSeed(paste("newUnitsFold", s, e)), sample.int(nFolds, 1L))
  ids[fold == k]
}

#' Splits for the new-units arm (forecasting for units never seen by any regime).
#'
#' @export
buildNewUnitsSplits <- function(idx, s, e, testYear, seed, valShare = 0.30, minTrain = 200L, minVal = 50L, minTest = 100L, minTrainFraction = 0.4, valYears = 1L, nFolds = 4L) {
  stopifnot(s <= e - valYears, e < testYear, valYears >= 1L)
  yr <- idx$year; held <- newUnitsHeldOut(idx, s, e, nFolds); isHeld <- as.character(idx$unit) %in% held
  test <- sort(which(yr == testYear & isHeld))
  if (length(test) < minTest) return(list(ok = FALSE, reason = sprintf("test set too small (%d)", length(test))))
  trainP <- which(yr >= s & yr <= e - valYears & !isHeld); valP <- which(yr > e - valYears & yr <= e & !isHeld); U <- c(trainP, valP)
  m <- floor(valShare * length(valP))
  if (length(trainP) < minTrain || m < minVal) return(list(ok = FALSE, reason = sprintf("train/val too small (%d/%d)", length(trainP), m)))
  pools <- list()
  pg <- .pickGroups(valP, idx$unit, m, seed + 50L); if (is.null(pg)) return(list(ok = FALSE, reason = "validation size larger than the validation years (unseen units)"))
  pools$LaterYearsUnits <- list(train = trainP[!idx$unit[trainP] %in% pg$groups], val = pg$valRows)
  perm <- withSeed(seed + 2L, sample(U)); pools$RandomSplit <- list(train = perm[seq_len(length(perm) - m) + m], val = perm[seq_len(m)])
  # unit-grouped CV (equal number of validation UNITS): as many whole units as predictive validation validates on, with ALL their strata of U (so its number of validation strata differs from m, up or down)
  nA <- length(pg$groups); unitsU <- unique(idx$unit[U]); if (length(unitsU) <= nA) return(list(ok = FALSE, reason = "fewer units than predictive validation's validation units (unit-grouped CV)"))
  vk <- withSeed(seed + 10L, sample(unitsU, nA))
  pools$RandomUnits <- list(train = U[!idx$unit[U] %in% vk], val = sort(U[idx$unit[U] %in% vk]))
  poolSizes <- vapply(pools, function(p) length(p$train), numeric(1)); nEq <- min(poolSizes)
  if (nEq < minTrain) return(list(ok = FALSE, reason = sprintf("training too small after grouping (%d)", nEq)))
  if (nEq < minTrainFraction * poolSizes[["RandomSplit"]]) return(list(ok = FALSE, reason = sprintf("blocking leaves only %d of %d status-quo training cases", nEq, poolSizes[["RandomSplit"]])))
  mk <- function(tr, va) data.table::rbindlist(list(data.table::data.table(row = sort(tr), set = "train"), data.table::data.table(row = sort(va), set = "val"),
                                                    data.table::data.table(row = test, set = "test")))
  splits <- list()
  for (k in seq_along(pools)) { nm <- names(pools)[k]; p <- pools[[nm]]
    tr <- if (length(p$train) > nEq) p$train[withSeed(seed + 30L + k, sample.int(length(p$train), nEq))] else p$train
    splits[[nm]] <- mk(tr, p$val) }
  splits <- splits[NEW_UNITS_REGIMES]
  list(ok = TRUE, reason = NA_character_, valYears = valYears, splits = splits, sizes = c(nTrain = nEq, nVal = m, nTest = length(test)),
       valSizes = vapply(splits, function(x) sum(x$set == "val"), numeric(1)), trainShare = nEq / poolSizes[["RandomSplit"]], poolSizes = poolSizes,
       pools = lapply(pools, function(p) p$train), heldUnits = held, testUnits = unique(as.character(idx$unit[test])), arm = "newUnits")
}

#' Gates of the new-units arm; every check STOPS the run on failure.
#'   N1 no case in two sets within a regime; N2 identical test set in year T, equal train/val/test sizes across regimes
#'   N3 NO training or validation case of ANY regime belongs to a held-out unit (recomputed from the window: the test units are new for everyone, in every year)
#'   N4 predictive validation: training years in [s, e-v], validation years in (e-v, e], and no unit in both training and validation
#'   N5 status quo and unit-grouped CV: train+val years in [s, e]; unit-grouped CV: no unit in both training and validation
#' @export
verifyNewUnitsSplits <- function(idx, bundle, s, e, testYear, splitId, valYears = bundle$valYears %||% 1L, nFolds = 4L) {
  sp <- bundle$splits; yr <- idx$year; res <- list()
  add <- function(check, ok, detail = "") res[[length(res) + 1L]] <<- data.table::data.table(splitId = splitId, check = check, ok = isTRUE(ok), detail = as.character(detail))
  rowsOf <- function(m, st) m$row[m$set == st]
  for (rg in names(sp)) add(paste0("N1 disjoint sets [", rg, "]"), !anyDuplicated(sp[[rg]]$row))
  tests <- lapply(sp, rowsOf, st = "test")
  add("N2 test set identical across regimes and entirely in the forecast year", all(vapply(tests, function(t) identical(sort(t), sort(tests[[1]])), logical(1))) && all(yr[tests[[1]]] == testYear))
  sz <- vapply(sp, function(m) c(sum(m$set == "train"), sum(m$set == "val"), sum(m$set == "test")), numeric(3))
  szEq <- sz[, colnames(sz) != "RandomUnits", drop = FALSE]      # the unit-grouped CV validates on whole units: its validation has a different number of strata (see N6)
  add("N2 equal train/val/test sizes across regimes (unit-grouped CV: train and test only)", all(apply(szEq, 1, function(v) length(unique(v)) == 1)) && length(unique(sz[1, ])) == 1 && length(unique(sz[3, ])) == 1, paste(apply(sz, 2, paste, collapse = "/"), collapse = " | "))
  if (all(c("LaterYearsUnits", "RandomUnits") %in% names(sp)))
    add("N6 unit-grouped CV validates on the same NUMBER of units as predictive validation", length(unique(as.character(idx$unit[rowsOf(sp$RandomUnits, "val")]))) == length(unique(as.character(idx$unit[rowsOf(sp$LaterYearsUnits, "val")]))),
        paste(length(unique(as.character(idx$unit[rowsOf(sp$RandomUnits, "val")]))), "vs", length(unique(as.character(idx$unit[rowsOf(sp$LaterYearsUnits, "val")])))))
  held <- newUnitsHeldOut(idx, s, e, nFolds); u <- function(r) as.character(idx$unit[r])
  add("N3 every test stratum belongs to a held-out unit of the window", all(u(tests[[1]]) %in% held))
  for (rg in names(sp)) add(sprintf("N3 %s: no training/validation stratum of a held-out unit (any year)", rg), !any(u(c(rowsOf(sp[[rg]], "train"), rowsOf(sp[[rg]], "val"))) %in% held))
  for (rg in intersect("LaterYearsUnits", names(sp))) {
    add(sprintf("N4 %s: train years in [s, e-v], validation years in (e-v, e]", rg), all(yr[rowsOf(sp[[rg]], "train")] >= s & yr[rowsOf(sp[[rg]], "train")] <= e - valYears) && all(yr[rowsOf(sp[[rg]], "val")] > e - valYears & yr[rowsOf(sp[[rg]], "val")] <= e))
  }
  for (rg in intersect(c("LaterYearsUnits", "RandomUnits"), names(sp)))
    add(sprintf("N4 %s: no unit appears in both training and validation", rg), !length(intersect(u(rowsOf(sp[[rg]], "train")), u(rowsOf(sp[[rg]], "val")))))
  for (rg in intersect(c("RandomSplit", "RandomUnits"), names(sp))) { tv <- c(rowsOf(sp[[rg]], "train"), rowsOf(sp[[rg]], "val")); add(sprintf("N5 %s years in [s, e]", rg), all(yr[tv] >= s & yr[tv] <= e)) }
  out <- data.table::rbindlist(res)
  if (any(!out$ok)) stop("verifyNewUnitsSplits FAILED for ", splitId, ":\n", paste(utils::capture.output(print(out[ok == FALSE])), collapse = "\n"))
  out
}
