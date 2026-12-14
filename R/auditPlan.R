#' Pre-launch audit of an experiment plan.
#'
#' Before hundreds of models are trained, the plan should be compared with what the design says it must contain. `auditPlan()` does that comparison and returns a tidy table
#' (one row per item: what was expected, what was observed, pass or fail) with an overall flag in `attr(result, "allPass")`. Items that hold for every plan are always checked:
#' every split has ONE training size in all regimes, model names are unique, and every leakage gate stored with the plan passed. Every other item is checked only when an
#' expectation for it is given, so the audit lists exactly what was asked for.
#'
#' @param x the result of [generatePlan()] (a list with `plan`, `checks`, `spatial`), or only the plan table (then the stored gates and the block settings cannot be audited and are reported as not supplied).
#' @param expected a named list; any of
#'   * `nModels` total number of models; `nSplits` number of splits;
#'   * `modelsPerArm`, `modelsPerRegime`, `modelsPerLevel` named vectors of model counts (names = arm, regime or covariate level, `"Inf"` for all covariates); categories that occur in the plan but not in the vector count as 0 expected;
#'   * `regimes`, `levels`, `testYears`, `horizons`, `arms` the exact SET of values the plan must contain;
#'   * `blockKm`, `bufferKm` the spatial block settings used to build the plan (read from `x$spatial`);
#'   * `trainSizeMedian` median training size (cases) of the plan, compared with the relative `tolerance`;
#'   * `settings` a named list of the settings the run is meant to use; compared with the list given in `settings`.
#' @param settings a named list of the settings the run will actually use (see `expected$settings`), e.g. read from the run script.
#' @param manifestDir folder of the stored split manifests ([writeManifests()]); when given, `idx` is required and every manifest is re-verified against the case index with [auditManifests()].
#' @param idx the case index ([buildCaseIndex()]), only needed with `manifestDir`.
#' @param matchUnits the design setting passed to [auditManifests()] for plans that carry no `matchUnits` column.
#' @param tolerance relative tolerance of `trainSizeMedian` (default 0.05).
#' @param stopOnFail TRUE stops with a message that lists the failed items.
#' @return a data.table with columns `item`, `expected`, `observed`, `pass`; the attribute `allPass` is TRUE only when every row passed.
#' @examples
#' idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
#' pl <- suppressMessages(generatePlan(idx, startYear = 2001L, endYear = 2012L, minTrainYears = 4L, horizons = 1:2, covariateLevels = c(1, 2),
#'                                     blockKm = 50, bufferKm = 10, minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5,
#'                                     minValLaterBlocks = 5L))
#' a <- auditPlan(pl, expected = list(nModels = nrow(pl$plan), horizons = 1:2, levels = c(1, 2), blockKm = 50))
#' a
#' attr(a, "allPass")
#' @export
auditPlan <- function(x, expected = list(), settings = NULL, manifestDir = NULL, idx = NULL, matchUnits = FALSE, tolerance = 0.05, stopOnFail = FALSE) {
  if (is.data.frame(x)) { plan <- data.table::as.data.table(x); checks <- NULL; spatial <- NULL }
  else if (is.list(x) && is.data.frame(x$plan)) { plan <- data.table::as.data.table(x$plan); checks <- x$checks; spatial <- x$spatial }
  else stop("auditPlan: `x` must be the result of generatePlan() or a plan table", call. = FALSE)
  need <- c("splitId", "typeValidation", "testYear", "horizon", "numberOfCovariates")
  if (length(miss <- setdiff(need, names(plan)))) stop("auditPlan: the plan lacks the column(s) ", paste(miss, collapse = ", "), call. = FALSE)
  known <- c("nModels", "nSplits", "modelsPerArm", "modelsPerRegime", "modelsPerLevel", "regimes", "levels", "testYears", "horizons", "arms", "blockKm", "bufferKm", "trainSizeMedian", "settings")
  if (length(bad <- setdiff(names(expected), known))) stop("auditPlan: unknown expectation(s): ", paste(bad, collapse = ", "), call. = FALSE)
  rows <- list()
  add <- function(item, exp, obs, pass) { rows[[length(rows) + 1L]] <<- data.table::data.table(item = item, expected = as.character(exp), observed = as.character(obs), pass = isTRUE(pass)); invisible(NULL) }
  fmtSet <- function(v) paste(sort(unique(as.character(v))), collapse = ", ")
  setItem <- function(item, exp, obs) add(item, fmtSet(exp), fmtSet(obs), setequal(as.character(exp), as.character(obs)))
  numSet <- function(v) as.character(sort(unique(as.numeric(v))))
  countItems <- function(item, exp, obs) {                      # named expected counts against the observed table of counts; a category absent from `exp` is expected 0
    tb <- table(as.character(obs)); e <- unlist(exp); cats <- union(names(e), names(tb))
    for (k in cats) { ev <- if (k %in% names(e)) e[[k]] else 0; ov <- if (k %in% names(tb)) as.integer(tb[[k]]) else 0L; add(sprintf("%s [%s]", item, k), ev, ov, ev == ov) }
  }
  # --- expectations given by the user
  if (!is.null(expected$nModels)) add("number of models", expected$nModels, nrow(plan), nrow(plan) == expected$nModels)
  if (!is.null(expected$nSplits)) add("number of splits", expected$nSplits, data.table::uniqueN(plan$splitId), data.table::uniqueN(plan$splitId) == expected$nSplits)
  if (!is.null(expected$modelsPerArm)) { if ("arm" %in% names(plan)) countItems("models per arm", expected$modelsPerArm, plan$arm) else add("models per arm", "-", "column `arm` not in the plan", FALSE) }
  if (!is.null(expected$modelsPerRegime)) countItems("models per regime", expected$modelsPerRegime, plan$typeValidation)
  if (!is.null(expected$modelsPerLevel)) countItems("models per covariate level", expected$modelsPerLevel, as.character(plan$numberOfCovariates))
  if (!is.null(expected$regimes)) setItem("regimes present", expected$regimes, plan$typeValidation)
  if (!is.null(expected$levels)) add("covariate levels present", paste(numSet(expected$levels), collapse = ", "), paste(numSet(plan$numberOfCovariates), collapse = ", "), setequal(numSet(expected$levels), numSet(plan$numberOfCovariates)))
  if (!is.null(expected$testYears)) setItem("forecast years present", expected$testYears, plan$testYear)
  if (!is.null(expected$horizons)) setItem("horizons present", expected$horizons, plan$horizon)
  if (!is.null(expected$arms)) { if ("arm" %in% names(plan)) setItem("arms present", expected$arms, plan$arm) else add("arms present", fmtSet(expected$arms), "column `arm` not in the plan", FALSE) }
  for (k in c("blockKm", "bufferKm")) if (!is.null(expected[[k]])) {
    ov <- if (!is.null(spatial) && !is.null(spatial[[k]])) spatial[[k]] else NA_real_
    add(paste("spatial setting", k), expected[[k]], if (is.na(ov)) "not supplied (pass the result of generatePlan())" else ov, !is.na(ov) && isTRUE(all.equal(as.numeric(expected[[k]]), as.numeric(ov))))
  }
  if (!is.null(expected$trainSizeMedian)) {
    if ("nTrainS" %in% names(plan)) { ov <- stats::median(plan$nTrainS); add("median training size (cases)", expected$trainSizeMedian, ov, abs(ov - expected$trainSizeMedian) <= tolerance * expected$trainSizeMedian) }
    else add("median training size (cases)", expected$trainSizeMedian, "column `nTrainS` not in the plan", FALSE)
  }
  if (!is.null(expected$settings)) {
    if (is.null(settings)) add("settings", "given", "not supplied (argument `settings`)", FALSE)
    else {
      ea <- settingsStamp(expected$settings); ob <- settingsStamp(settings); dif <- stampDifferences(ea, ob)
      for (k in union(names(ea), names(ob))) add(paste("setting", k), .fmtSetting(ea[[k]]), .fmtSetting(ob[[k]]), !(k %in% dif))
    }
  }
  # --- items that hold for every plan
  if ("nTrainS" %in% names(plan)) { nbad <- sum(plan[, data.table::uniqueN(nTrainS), by = splitId]$V1 > 1L); add("one training size per split (equal in all regimes)", "0 splits differ", sprintf("%d splits differ", nbad), nbad == 0L) }
  if ("modelName" %in% names(plan)) { nd <- sum(duplicated(plan$modelName)); add("model names unique", "0 duplicates", sprintf("%d duplicates", nd), nd == 0L) }
  if (!is.null(checks)) { nf <- sum(!checks$ok); add("leakage gates stored with the plan", "all passed", if (nf == 0L) sprintf("all %d passed", nrow(checks)) else sprintf("%d of %d failed", nf, nrow(checks)), nf == 0L) }
  else add("leakage gates stored with the plan", "all passed", "not supplied (pass the result of generatePlan())", FALSE)
  if (!is.null(manifestDir)) {
    if (is.null(idx)) stop("auditPlan: `idx` is required with `manifestDir`", call. = FALSE)
    r <- tryCatch(auditManifests(idx, plan, manifestDir, spatial, matchUnits), error = function(e) conditionMessage(e))
    if (is.character(r)) add("stored manifests re-verified against the case index", "all gates pass", substr(gsub("\\s+", " ", r), 1, 160), FALSE)
    else add("stored manifests re-verified against the case index", "all gates pass", if (all(r$ok)) sprintf("all %d passed", nrow(r)) else sprintf("%d of %d failed", sum(!r$ok), nrow(r)), all(r$ok))
  }
  res <- data.table::rbindlist(rows)
  attr(res, "allPass") <- nrow(res) > 0L && all(res$pass)
  if (stopOnFail && !isTRUE(attr(res, "allPass"))) stop("auditPlan: ", sum(!res$pass), " item(s) failed: ", paste(res$item[!res$pass], collapse = "; "), call. = FALSE)
  res
}
