#' Experimental design for the validation-regime experiment (dataset-agnostic).
#'
#' One SPLIT = (window start s, history end e, forecast year T > e). Each split is fitted under up to five regimes
#' (REGIMES) and every covariate level. All regimes and levels of a split are built from the SAME cases (buildRegimeSplits):
#' same pool, same shared test set, same validation size, same training size.
#' @param idx buildCaseIndex()
#' @param startYear,endYear analysis years (the data may start earlier; nothing before startYear is used)
#' @param minTrainYears minimum number of TRAINING years of predictive validation in a window (default 2); a window s..e has at least minTrainYears + valYears years
#' @param valYears number of validation years of predictive validation (default 1; 2 = the two-year-validation variant)
#' @param horizons forecast distances T - e to build (e.g. 1:3)
#' @param covariateLevels complexity ladder (Inf = all)
#' @param planRegimes regimes that get models in the plan (default: all built ones). Names ending in "Refit" (also "PoolRefit") use the base regime's split and need all
#'   base regimes to be BUILT (equal training size depends on all of them), so `regimes` stays the full set
#' @param nReplicates independent network initialisations per cell (same splits)
#' @param firstForecastYear no split forecasts an earlier year (the years before it form the pre-test history used by the network pilot)
#' @param blockKm,bufferKm,nFolds spatial blocks for the spatial regime (blockKm usually from blockSizeFromAutocorrelation())
#' @param regimes which regimes to build
#' @return list(plan, splitSummary, checks, skipped, bundles, spatial)
#' @export
generatePlan <- function(idx, startYear, endYear, minTrainYears = 2L, valYears = 1L, horizons = 1L, covariateLevels = c(2, 5, 10, 15, 25, 35, 50, Inf),
                         nReplicates = 1L, firstForecastYear = -Inf, planRegimes = NULL, testFraction = 0.5, blockKm = 100, bufferKm = 10, nFolds = 4L, regimes = REGIMES,
                         minTrain = 200L, minVal = 100L, minTest = 100L, minTrainFraction = 0.8, registryPath = NULL,
                         arm = c("main", "newPlaces", "newUnits"), newPlacesTestShare = 0.25, newPlacesValShare = 0.25, minValLaterBlocks = 10L, unitHeldOut = FALSE, matchUnits = FALSE, splitSuffix = "", unitValShare = 0.15) {      # splitSuffix is appended to every split id, and so enters the split and model seeds
  arm <- match.arg(arm)      # newPlaces: the test cases lie in blocks no regime sees; regimes = NEW_PLACES_REGIMES (newPlacesSplits.R)
  # unitHeldOut: also build LaterYearsUnits = predictive validation validated on UNSEEN UNITS (no spatial buffer); in the main arm it is added to the regimes, in the newPlaces arm it is passed on
  # newUnits: the test strata are of held-out UNITS that no regime trains or validates on in any year; regimes = NEW_UNITS_REGIMES (newUnitsSplits.R); unitValShare is its validation share
  if (arm == "newUnits") regimes <- NEW_UNITS_REGIMES
  else if (arm == "newPlaces") { regimes <- NEW_PLACES_REGIMES; if (minVal >= 100L) minVal <- 50L; if (minTrainFraction > 0.5) minTrainFraction <- 0.5 }
  else if (isTRUE(unitHeldOut)) regimes <- union(regimes, "LaterYearsUnits") else regimes <- setdiff(regimes, "LaterYearsUnits")
  spatialSeed <- stringSeed("spatialBlocks")
  spatial <- assignBlocks(idx, blockKm = blockKm, bufferKm = bufferKm, nFolds = nFolds, seed = spatialSeed)
  registerSeeds(registryPath, "transval::design", "spatialBlocks", spatialSeed, "random assignment of spatial blocks to folds")
  grid <- data.table::rbindlist(lapply(startYear:endYear, function(s) data.table::rbindlist(lapply(seq_len(max(0L, endYear - (s + minTrainYears + valYears - 1L))) + s + minTrainYears + valYears - 2L, function(e) {
    Ts <- e + horizons; Ts <- Ts[Ts <= endYear & Ts >= firstForecastYear]
    if (!length(Ts)) return(NULL)
    data.table::data.table(s = s, e = e, testYear = Ts)
  }))))
  if (!nrow(grid)) stop("generatePlan: no split can be built: the years ", startYear, " to ", endYear, " are too short for minTrainYears = ", minTrainYears, ", valYears = ", valYears,
                        " and horizons ", paste(horizons, collapse = ", "), " (a window needs at least minTrainYears + valYears years, followed by a forecast year >= firstForecastYear).", call. = FALSE)
  grid[, splitId := sprintf("s%d_e%d_T%d%s", s, e, testYear, splitSuffix)]
  grid[, splitSeed := vapply(splitId, stringSeed, integer(1))]
  if (anyDuplicated(grid$splitSeed)) stop("Hash collision between split seeds; change the id scheme.")
  bundles <- list(); checks <- list(); summaries <- list(); skipped <- list()
  for (i in seq_len(nrow(grid))) {
    g <- grid[i]
    b <- if (arm == "newUnits") buildNewUnitsSplits(idx, g$s, g$e, g$testYear, g$splitSeed, valShare = unitValShare, minTrain = minTrain, minVal = minVal, minTest = minTest, minTrainFraction = minTrainFraction, valYears = valYears, nFolds = nFolds)
         else if (arm == "newPlaces") buildNewPlacesSplits(idx, g$s, g$e, g$testYear, g$splitSeed, spatial = spatial, testShare = newPlacesTestShare, valShare = newPlacesValShare,
                                                         minTrain = minTrain, minVal = minVal, minTest = minTest, minTrainFraction = minTrainFraction, valYears = valYears, withUnitHeldOut = isTRUE(unitHeldOut))
         else buildRegimeSplits(idx, g$s, g$e, g$testYear, g$splitSeed, spatial = spatial, testFraction = testFraction, minTrain = minTrain,
                                minVal = minVal, minTest = minTest, minTrainFraction = minTrainFraction, regimes = regimes, valYears = valYears, minValLaterBlocks = minValLaterBlocks, matchUnits = matchUnits, unitValShare = unitValShare)
    if (!isTRUE(b$ok)) { skipped[[length(skipped) + 1L]] <- data.table::data.table(splitId = g$splitId, reason = b$reason); next }
    checks[[length(checks) + 1L]] <- if (arm == "newUnits") verifyNewUnitsSplits(idx, b, g$s, g$e, g$testYear, g$splitId, valYears = valYears, nFolds = nFolds)
                                      else if (arm == "newPlaces") verifyNewPlacesSplits(idx, b, g$s, g$e, g$testYear, g$splitId, spatial = spatial, valYears = valYears)
                                      else verifyRegimeSplits(idx, b, g$s, g$e, g$testYear, g$splitId, spatial = spatial, valYears = valYears)
    summaries[[length(summaries) + 1L]] <- data.table::rbindlist(lapply(names(b$splits), function(rg) summariseRegimeSplit(idx, b$splits[[rg]], g$splitId, rg)))
    bundles[[g$splitId]] <- b
    registerSeeds(registryPath, "transval::splits", g$splitId, g$splitSeed, "split seed (+1 test, +2 status-quo allocation, +3 LeakyRandom draw, +10/+20 grouped/spatial pick, +30+k subsample)")
  }
  keep <- grid[splitId %in% names(bundles)]
  if (!nrow(keep)) stop("generatePlan: no split can be built: all ", nrow(grid), " candidate splits were dropped. Reasons:\n",
                        paste(utils::capture.output(print(data.table::rbindlist(skipped))), collapse = "\n"), call. = FALSE)
  if (length(skipped)) message(sprintf("Dropped %d splits:\n%s", length(skipped), paste(utils::capture.output(print(data.table::rbindlist(skipped))), collapse = "\n")))
  rows <- data.table::rbindlist(lapply(seq_len(nrow(keep)), function(i) {
    g <- keep[i]; b <- bundles[[g$splitId]]
    planRg <- if (is.null(planRegimes)) names(b$splits) else planRegimes
    planRg <- planRg[refitBase(planRg) %in% names(b$splits)]
    data.table::rbindlist(lapply(planRg, function(rg) data.table::data.table(
      splitId = g$splitId, typeValidation = rg, windowStart = g$s, historyEnd = g$e, testYear = g$testYear, horizon = g$testYear - g$e,
      valYears = valYears, trainStartYear = g$s, trainEndYear = switch(refitBase(rg), LaterYears = , LaterYearsBlocks = , LaterYearsUnits = g$e - valYears, LeakyRandom = g$testYear, g$e),
      nTrainS = b$sizes[["nTrain"]], nValS = if (!is.null(b$valSizes) && refitBase(rg) %in% names(b$valSizes)) b$valSizes[[refitBase(rg)]] else b$sizes[["nVal"]],   # predictive validation + spatial has its own, smaller validation size
      nTestS = b$sizes[["nTest"]], trainShare = b$trainShare, splitSeed = g$splitSeed, arm = arm)))
  }))
  plan <- data.table::rbindlist(lapply(covariateLevels, function(k) data.table::rbindlist(lapply(seq_len(nReplicates), function(r) {
    x <- data.table::copy(rows); x[, `:=`(numberOfCovariates = k, replicate = r)]; x }))))
  plan[, groupId := paste0("Grp_", numberOfCovariates, "_", windowStart, "_", historyEnd, "_", testYear, ifelse(replicate > 1, paste0("_r", replicate), ""), ifelse(valYears > 1, paste0("_v", valYears), ""))]
  plan[, modelName := paste0(groupId, "_", typeValidation)]
  if (isTRUE(matchUnits)) plan[, matchUnits := TRUE]      # the post-hoc audit needs to know that LeakyRandom was drawn from the units of the pool only
  plan[, modelSeed := mapply(function(sid, k, r) stringSeed(paste(sid, "cov", k, "rep", r)), splitId, numberOfCovariates, replicate)]
  if (anyDuplicated(unique(plan[, .(splitId, numberOfCovariates, replicate, modelSeed)])$modelSeed)) stop("Hash collision between model seeds.")
  if (anyDuplicated(plan$modelName)) stop("Duplicated model names in the plan.")
  cat(sprintf("Plan: %d models = %d splits x %d regimes x %d covariate levels x %d replicate(s).\n", nrow(plan), nrow(keep),
              data.table::uniqueN(plan$typeValidation), length(covariateLevels), nReplicates))
  list(plan = plan[], splitSummary = data.table::rbindlist(summaries), checks = data.table::rbindlist(checks),
       skipped = if (length(skipped)) data.table::rbindlist(skipped) else NULL, bundles = bundles, spatial = spatial)
}

#' Write manifests (row, set) once; refuse to overwrite a different existing one.
#' @export
writeManifests <- function(bundles, manifestDir) {
  dir.create(manifestDir, recursive = TRUE, showWarnings = FALSE)
  for (sid in names(bundles)) for (rg in names(bundles[[sid]]$splits)) {
    m <- data.table::copy(bundles[[sid]]$splits[[rg]]); p <- file.path(manifestDir, paste0(sid, "__", rg, ".rds"))
    if (file.exists(p)) {
      if (!isTRUE(all.equal(readRDS(p)[order(set, row)], m[order(set, row)], check.attributes = FALSE)))
        stop("Existing manifest differs from the newly built one (code, data or seed changed): ", p)
    } else saveRDS(m, p)
  }
  invisible(manifestDir)
}
#' Read one stored split manifest (row, set).
#'
#' @export
readManifest <- function(manifestDir, splitId, regime) {
  p <- file.path(manifestDir, paste0(splitId, "__", regime, ".rds"))
  if (!file.exists(p)) stop("Manifest not found: ", p)
  readRDS(p)
}

#' Re-verify ALL manifests on disk against the case index (post-hoc audit of what was run).
#' @export
auditManifests <- function(idx, plan, manifestDir, spatial, matchUnits = FALSE) {      # matchUnits: the design setting, for plans that carry no matchUnits column
  out <- list()
  for (sid in unique(plan$splitId)) {
    p <- plan[splitId == sid][1]
    rgs <- sub(paste0("^", sid, "__(.*)[.]rds$"), "\\1", list.files(manifestDir, pattern = paste0("^", sid, "__.*[.]rds$")))   # every regime stored for this split
    splits <- stats::setNames(lapply(rgs, function(rg) readManifest(manifestDir, sid, rg)[, .(row, set)]), rgs)
    sv <- if ("RandomBlocks" %in% rgs) unique(spatial$key[splits$RandomBlocks[set == "val"]$row]) else NULL
    v <- if (!is.null(p$valYears) && !is.na(p$valYears)) p$valYears else 1L
    if (identical(p$arm, "newUnits")) {            # new-units arm: its own gates (the test strata are of held-out units)
      out[[sid]] <- verifyNewUnitsSplits(idx, list(ok = TRUE, splits = splits, valYears = v), p$windowStart, p$historyEnd, p$testYear, sid, valYears = v); next
    }
    if (identical(p$arm, "newPlaces")) {            # (also holds when LaterYearsUnits is present)            # new-places arm: its own gates (the pool is not a plain window, the test cases are in new places)
      out[[sid]] <- verifyNewPlacesSplits(idx, list(ok = TRUE, splits = splits, valYears = v), p$windowStart, p$historyEnd, p$testYear, sid, spatial = spatial, valYears = v); next
    }
    pools <- list(LaterYears = idx[year >= p$windowStart & year <= p$historyEnd - v]$row)
    out[[sid]] <- verifyRegimeSplits(idx, list(ok = TRUE, splits = splits, pools = pools, spatialValBlocks = sv, valYears = v, matchUnits = isTRUE(matchUnits) || ("matchUnits" %in% names(p) && isTRUE(as.logical(p$matchUnits)))),
                                     p$windowStart, p$historyEnd, p$testYear, sid, spatial = spatial, valYears = v)
  }
  data.table::rbindlist(out)
}
