#' Across-year test of a vector of yearly values: mean, t interval, exact sign-flip p-value, equivalence to +/- margin.
#' @noRd
.yearTest <- function(x, equivMargin = NULL) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n == 0) return(data.table::data.table(estimate = NA_real_, lo = NA_real_, hi = NA_real_, pSignFlip = NA_real_, nYears = 0L, nPositive = 0L, nNegative = 0L, equivalent = NA))
  est <- mean(x); se <- if (n > 1) stats::sd(x) / sqrt(n) else NA_real_
  tc <- if (n > 1) stats::qt(0.975, n - 1) else NA_real_
  p <- NA_real_
  if (n >= 2 && n <= 18) { sg <- as.matrix(expand.grid(rep(list(c(-1, 1)), n))); p <- mean(abs(sg %*% x / n) >= abs(est) - 1e-12) }   # exact up to 18 forecast years
  eq <- NA
  if (!is.null(equivMargin) && n > 1) { t90 <- stats::qt(0.95, n - 1); eq <- (est - t90 * se > -equivMargin) && (est + t90 * se < equivMargin) }
  # nPositive = years with a value > 0 and nNegative = years with a value < 0. For a contrast "A minus B" of LOSSES a positive year means A did WORSE (higher loss).
  data.table::data.table(estimate = est, lo = est - tc * se, hi = est + tc * se, pSignFlip = p, nYears = n, nPositive = sum(x > 0), nNegative = sum(x < 0), equivalent = eq)
}

#' Analysis of a multi-regime validation experiment. Everything is computed from the per-model
#' results table; nothing is tuned after seeing results.
#'
#' Quantities per model (loss = negative log-likelihood per case; lower = better):
#'   reported = loss on the regime's own validation set at the best epoch (what that regime would report)
#'   realized = loss on the shared test set (the forecast year)
#'   optimism = realized - reported
#' lossType: "calibrated" (default) = the negative-binomial dispersion is re-estimated on the regime's own validation cases
#'   after the best epoch is chosen (the fitted global theta is overconfident when unit intercepts have memorised the training counts, and by a regime-dependent
#'   amount because the regimes stop at different epochs); "fitted" = the loss with the dispersion learned on the training rows. Both are reported (two folders).
#' Inference: the independent unit is the FORECAST YEAR (splits sharing a forecast year share their test cases). Every estimate is first
#' averaged within forecast year; across years we report the mean, a t interval and an EXACT sign-flip p-value (no bootstrap over ~15 clusters; exact up to 18 forecast years).
#' Contrasts (all paired on identical test cases; negative = the first regime forecasts better). Each is named "<first>_minus_<second>" after the two regimes:
#'   RandomSplit_minus_LeakyRandom          (>0: the standard random split forecasts worse than the leaky reference. NOTE: LeakyRandom also trains on the rest of the forecast year
#'                                           and on the years between the window and the forecast, so this gap is leakage PLUS data recency, not a pure measure of what cross-validation claims.)
#'   Optimism_RandomSplit_minus_LeakyRandom (how much more the random split's reported loss understates its forecast loss than LeakyRandom's does; >0 = more optimistic)
#'   LaterYears_minus_RandomSplit           (<0: validation on later years forecasts better than the random split)
#'   LaterYears_minus_RandomBlocks and RandomBlocks_minus_RandomSplit   (both <0)
#'   RandomSplit_minus_RandomUnits, RandomUnits_minus_RandomBlocks, RandomBlocks_minus_LaterYears   (each >= 0: the weak ordering of the leak removal)
#'   LaterYearsBlocks_minus_{LaterYears, RandomBlocks, RandomSplit}; LaterYearsUnits_minus_{LaterYears, RandomSplit, RandomBlocks, LaterYearsBlocks}; LaterYearsUnits_minus_RandomUnits and RandomUnits_minus_RandomSplit
#'   optimism_gap_RandomSplit_minus_LaterYears   (optimism per regime; largest for the random split)
#'   ladder_*   covariate ladder: penalty vs the simplest level, END and PEAK per regime and the regime differences
#' Validation on later years is NEVER compared with LeakyRandom (LeakyRandom is leaky by construction and enters only the leak contrasts).
#' @param nCovariatesAll how many covariates `Inf` stands for (for the x axis and the log2 slope)
#' @export
analyzeRegimes <- function(results, outDir = NULL, nCovariatesAll, margin = 0.005, excludeRegimes = "RandomUnits", lossType = c("calibrated", "fitted")) {
  # `results` is a data.frame with the columns documented in resultSchema(); outDir = NULL writes nothing (the tables are only returned).
  lossType <- match.arg(lossType)
  .validateResults(results, "analyzeRegimes")
  if (!is.null(outDir)) dir.create(outDir, recursive = TRUE, showWarnings = FALSE)
  M <- data.table::copy(data.table::as.data.table(results))
  if (is.factor(M$typeValidation)) M[, typeValidation := as.character(typeValidation)]
  M <- M[!typeValidation %in% excludeRegimes]      # unit-grouped CV is excluded by default (excludeRegimes); its models stay on disk
  useCal <- lossType == "calibrated" && all(c("testLossCal", "valLossCal") %in% names(M)) && !anyNA(M$testLossCal) && !anyNA(M$valLossCal)
  if (lossType == "calibrated" && !useCal) warning("analyzeRegimes: no calibrated losses in these result files (older runs); using the fitted-dispersion losses.")
  if (!nrow(M)) stop("analyzeRegimes: no models are left after excluding the regimes ", paste(excludeRegimes, collapse = ", "), ".")
  M[, lossType := if (useCal) "calibrated" else "fitted"]
  if (useCal) M[, `:=`(reported = valLossCal, realized = testLossCal)] else M[, `:=`(reported = valLossBest, realized = testLossMean)]
  M[, `:=`(optimism = realized - reported, trainTestGap = realized - trainLossBest,
           complexity = ifelse(is.infinite(numberOfCovariates), nCovariatesAll, numberOfCovariates),
           windowLength = historyEnd - windowStart + 1L, capBound = epochsRun >= epochCap)]
  if (!is.null(outDir)) data.table::fwrite(M, file.path(outDir, "allModels.csv"))
  Msnap <- data.table::copy(M)      # the model table as written to allModels.csv, returned as attribute "models"
  out <- list()
  finish <- function(o) { attr(o, "models") <- Msnap; attr(o, "pairedContrasts") <- Wsnap; invisible(o) }      # tables for compareValidationArms / compareRefit / compareAddedRegime
  Wsnap <- NULL

  yearTest <- .yearTest
  byYear <- function(dt, col, by, equivMargin = NULL) { y <- dt[, .(v = mean(get(col), na.rm = TRUE)), by = c(by, "testYear")]; y[, yearTest(v, equivMargin), by = by] }
  perYear <- function(dt, col, by) dt[, .(value = mean(get(col), na.rm = TRUE)), by = c(by, "testYear")]

  if (!"trainShare" %in% names(M)) M[, trainShare := NA_real_]
  id <- c("splitId", "complexity", "replicate", "testYear", "horizon", "windowLength", "trainShare")
  W <- data.table::dcast(M, stats::as.formula(paste(paste(id, collapse = " + "), "~ typeValidation")), value.var = c("realized", "reported", "optimism"))
  has <- function(...) all(paste0("realized_", c(...)) %in% names(W))
  cn <- character(0)      # the contrasts built in this run, in creation order
  contrast <- function(name, a, b) if (has(a, b)) { W[, (name) := get(paste0("realized_", a)) - get(paste0("realized_", b))]; cn <<- c(cn, name) }
  contrast("RandomSplit_minus_LeakyRandom", "RandomSplit", "LeakyRandom")
  contrast("LaterYears_minus_RandomSplit", "LaterYears", "RandomSplit")
  contrast("LaterYears_minus_RandomBlocks", "LaterYears", "RandomBlocks")
  contrast("RandomBlocks_minus_RandomSplit", "RandomBlocks", "RandomSplit")
  contrast("RandomSplit_minus_RandomUnits", "RandomSplit", "RandomUnits")
  contrast("RandomUnits_minus_RandomBlocks", "RandomUnits", "RandomBlocks")
  contrast("RandomBlocks_minus_LaterYears", "RandomBlocks", "LaterYears")
  if (all(c("optimism_RandomSplit", "optimism_LeakyRandom") %in% names(W))) { W[, Optimism_RandomSplit_minus_LeakyRandom := optimism_RandomSplit - optimism_LeakyRandom]; cn <- c(cn, "Optimism_RandomSplit_minus_LeakyRandom") }
  # new-places arm (forecasting into new places): the predictive validation + spatial-block regime against the three others
  contrast("LaterYearsBlocks_minus_LaterYears", "LaterYearsBlocks", "LaterYears")
  contrast("LaterYearsBlocks_minus_RandomBlocks", "LaterYearsBlocks", "RandomBlocks")
  contrast("LaterYearsBlocks_minus_RandomSplit", "LaterYearsBlocks", "RandomSplit")
  # predictive validation on unseen units (validation units absent from training in every year)
  contrast("LaterYearsUnits_minus_LaterYears", "LaterYearsUnits", "LaterYears"); contrast("LaterYearsUnits_minus_RandomSplit", "LaterYearsUnits", "RandomSplit")
  contrast("LaterYearsUnits_minus_RandomBlocks", "LaterYearsUnits", "RandomBlocks"); contrast("LaterYearsUnits_minus_LaterYearsBlocks", "LaterYearsUnits", "LaterYearsBlocks")
  # new-units arm: predictive validation (validation on the future AND on unseen units) against the unit-grouped CV, which differs from the status quo only in validating on whole units
  contrast("LaterYearsUnits_minus_RandomUnits", "LaterYearsUnits", "RandomUnits"); contrast("RandomUnits_minus_RandomSplit", "RandomUnits", "RandomSplit")
  if (!is.null(outDir)) data.table::fwrite(W, file.path(outDir, "pairedContrasts_perSplit.csv"))
  Wsnap <- data.table::copy(W)      # transval
  if (!length(cn)) { message("analyzeRegimes: none of the standard regime contrasts is available in this run; writing the model table only."); return(finish(out)) }
  Wl <- data.table::melt(W, id.vars = id, measure.vars = cn, variable.name = "contrast", value.name = "diff")
  out$contrasts_pooled <- byYear(Wl, "diff", "contrast")
  out$contrasts_by_complexity <- byYear(Wl, "diff", c("contrast", "complexity"))
  if (any(!is.na(Wl$trainShare))) {      # sensitivity: only splits where blocking kept at least 80% of the status-quo training pool
    out$contrasts_pooled_share80 <- byYear(Wl[trainShare >= 0.8], "diff", "contrast")
    out$trainShare_summary <- W[, .(splits = .N, medianShare = stats::median(trainShare, na.rm = TRUE), minShare = min(trainShare, na.rm = TRUE), share80 = mean(trainShare >= 0.8, na.rm = TRUE))]
  }
  out$contrasts_perYear <- perYear(Wl, "diff", c("contrast", "complexity"))
  Wl[, horizonBin := cut(horizon, c(0, 1, 2, 4, 9, Inf), labels = c("1", "2", "3-4", "5-9", "10+"))]
  out$contrasts_by_horizon <- byYear(Wl, "diff", c("contrast", "horizonBin"))
  out$contrasts_by_horizon_each <- byYear(Wl, "diff", c("contrast", "horizon"))      # every forecast distance on its own
  # The pooled estimate depends on the weighting because the design has one split for the earliest forecast year and over a hundred for the latest, and long
  # horizons exist only for late years (the sign of the pooled contrast can flip between weightings). All are reported.
  yb <- Wl[, .(v = mean(diff, na.rm = TRUE)), by = .(contrast, testYear, horizonBin)]
  out$contrasts_pooled_weightings <- data.table::rbindlist(list(
    Wl[, .(estimate = mean(diff, na.rm = TRUE), weighting = "every split equal"), by = contrast],
    yb[, .(v = mean(v)), by = .(contrast, testYear)][, .(estimate = mean(v), weighting = "every forecast year equal (the pooled estimate above)"), by = contrast],
    yb[, .(v = mean(v)), by = .(contrast, testYear)][, .(estimate = mean(v), weighting = "horizon bins equal within a year, then years equal"), by = contrast],
    Wl[, .(v = mean(diff, na.rm = TRUE)), by = .(contrast, horizonBin)][, .(estimate = mean(v), weighting = "every horizon bin equal"), by = contrast]))

  out$table1_design <- M[, .(nTrain = mean(nTrain), nVal = mean(nVal), nTest = mean(nTest), unitsTrain = mean(nUnitsTrain), unitsTest = mean(nUnitsTest), models = .N), by = typeValidation]
  out$reported_realized <- data.table::rbindlist(lapply(c("reported", "realized", "optimism"), function(v) byYear(M, v, c("typeValidation", "complexity"))[, measure := v]))
  out$optimism_pooled <- byYear(M, "optimism", "typeValidation")
  if (all(c("optimism_RandomSplit", "optimism_LaterYears") %in% names(W))) {
    W[, optGapTainted := optimism_RandomSplit - optimism_LaterYears]
    out$optimism_gap_RandomSplit_minus_LaterYears <- byYear(W, "optGapTainted", "complexity")
  }

  # ---- covariate ladder ----------------------------------------------------------------------------------
  M2 <- data.table::copy(M)
  M2[, penalty := realized - realized[which.min(complexity)], by = .(typeValidation, splitId, replicate)]
  out$ladder_penalty_vs_simplest <- byYear(M2, "penalty", c("typeValidation", "complexity"))
  lv <- sort(unique(M$complexity))
  if (length(lv) >= 3) {
    kmin <- as.character(min(lv)); kmax <- as.character(max(lv)); kmid <- as.character(setdiff(lv, c(min(lv), max(lv))))
    wd <- data.table::dcast(M, typeValidation + splitId + replicate + testYear + horizon ~ complexity, value.var = "realized")
    wd[, end := get(kmax) - get(kmin)]
    wd[, peak := rowMeans(.SD) - get(kmin), .SDcols = kmid]                    # 'peak' = MEAN of the mid-ladder levels minus the smallest level (a hump summary, not the maximum)
    wd[, peakMax := do.call(pmax, .SD) - get(kmin), .SDcols = kmid]            # peakMax = the MAXIMUM over the mid-ladder levels minus the smallest level
    out$ladder_shape_per_regime <- data.table::rbindlist(lapply(c("end", "peak", "peakMax"), function(v) byYear(wd, v, "typeValidation")[, measure := v]))
    slopes <- M[, .(slope = if (.N >= 3) unname(stats::coef(stats::lm(realized ~ log2(complexity)))[2]) else NA_real_, testYear = testYear[1]),
                by = .(typeValidation, splitId, replicate)]
    out$ladder_slope_per_regime <- byYear(slopes[is.finite(slope)], "slope", "typeValidation", equivMargin = margin)
    sh <- data.table::dcast(wd, splitId + replicate + testYear ~ typeValidation, value.var = c("end", "peak", "peakMax"))
    dif <- list()
    for (m in c("end", "peak", "peakMax")) for (pr in list(c("LaterYears", "RandomSplit"), c("LaterYears", "RandomBlocks"), c("RandomBlocks", "RandomSplit"))) {
      a <- paste0(m, "_", pr[1]); b <- paste0(m, "_", pr[2])
      if (all(c(a, b) %in% names(sh))) { sh[, d := get(a) - get(b)]; dif[[paste(m, pr[1], "minus", pr[2])]] <- byYear(sh, "d", character(0))[, contrast := paste(m, pr[1], "minus", pr[2])] }
    }
    if (length(dif)) out$ladder_shape_difference <- data.table::rbindlist(dif)
    out$ladder_penalty_perSplit <- data.table::melt(wd, id.vars = c("typeValidation", "splitId", "replicate", "testYear", "horizon"), measure.vars = as.character(lv),
                                                variable.name = "complexity", value.name = "loss")
    # mixed model: regime x complexity interaction (partial pooling across forecast years)
    if (requireNamespace("lme4", quietly = TRUE)) {
      rows <- list()
      for (cmp in intersect(c("RandomSplit", "RandomBlocks", "RandomUnits"), unique(M$typeValidation))) {
        d <- M[typeValidation %in% c("LaterYears", cmp)]
        if (uniqueN(d$testYear) < 3 || uniqueN(d$splitId) < 10) next
        d[, `:=`(regime = factor(typeValidation, c("LaterYears", cmp), c("LaterYears", "Comparator")), k = factor(complexity))]
        fit <- tryCatch(lme4::lmer(realized ~ regime * k + (1 | testYear) + (1 | splitId), data = d), error = function(e) NULL)
        if (is.null(fit)) next
        cf <- summary(fit)$coefficients; x <- cf[grepl("regimeComparator:k", rownames(cf)), , drop = FALSE]
        rows[[cmp]] <- data.table::data.table(comparator = cmp, term = rownames(x), estimate = x[, 1], lo = x[, 1] - 1.96 * x[, 2], hi = x[, 1] + 1.96 * x[, 2], z = x[, 3])
      }
      if (length(rows)) out$ladder_mixed_interactions <- data.table::rbindlist(rows)
    }
  }
  # ---- Covariate-number choice (exploratory) ----------------------
  # Decision relevance: each regime picks, per split, the number of covariates with its own lowest REPORTED (validation) loss; we then look at the
  # REALIZED loss at that choice. The pre-specified analysis above compares regimes at the SAME fixed number of covariates.
  sel <- M[, { k <- which.min(reported); .(chosen = complexity[k], realizedChosen = realized[k], oracle = min(realized), testYear = testYear[1]) },
           by = .(splitId, replicate, typeValidation)]
  sel[, regret := realizedChosen - oracle]
  out$selection_by_regime <- sel[, .(medianChosen = stats::median(chosen), meanRegret = mean(regret), splits = .N), by = typeValidation]
  sw <- data.table::dcast(sel, splitId + replicate + testYear ~ typeValidation, value.var = "realizedChosen")
  sd <- list()
  for (cmp in intersect(c("LaterYears", "RandomBlocks", "RandomUnits"), names(sw))) if ("RandomSplit" %in% names(sw)) {
    sw[, d := get(cmp) - RandomSplit]; sd[[cmp]] <- byYear(sw, "d", character(0))[, contrast := paste(cmp, "minus RandomSplit (realized loss at each regime's own choice)")]
  }
  if (length(sd)) out$selection_contrasts <- data.table::rbindlist(sd)
  out$training_behaviour <- M[, .(share_stopped_at_cap = mean(capBound), median_best_epoch = stats::median(bestEpoch), median_epochs_run = stats::median(epochsRun), models = .N), by = typeValidation]
  if (!is.null(outDir)) for (nm in names(out)) data.table::fwrite(out[[nm]], file.path(outDir, paste0(nm, ".csv")))
  finish(out)      # the same list, with the two tables attached as attributes
}

#' Pre-declared diagnostic: per-year stability of each covariate's coefficient (negative-binomial GLM per year on standardised covariates).
#' A covariate whose coefficient changes sign or size across years (large I-squared) is the kind whose signal does not transfer in time.
#' @return data.table(Feature, meanCoef, I2, Q, pQ, nYears, signFlips, shareYearsPositive) ordered by I2
#' @export
coefficientStability <- function(tab, response, features, yearCol = "year", years = NULL, minCases = 200L) {
  d <- data.table::as.data.table(tab); yrs <- if (is.null(years)) sort(unique(d[[yearCol]])) else years
  Z <- d[, lapply(.SD, function(v) { s <- stats::sd(v); if (is.na(s) || s == 0) rep(0, length(v)) else (v - mean(v)) / s }), .SDcols = features]
  rows <- lapply(yrs, function(yy) {
    i <- which(d[[yearCol]] == yy); if (length(i) < minCases) return(NULL)
    dd <- cbind(y = d[[response]][i], Z[i]); fml <- stats::as.formula(paste("y ~", paste(sprintf("`%s`", features), collapse = " + ")))
    fit <- tryCatch(suppressWarnings(MASS::glm.nb(fml, data = dd, control = stats::glm.control(maxit = 100))), error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    cf <- summary(fit)$coefficients; f <- rownames(cf) != "(Intercept)"
    data.table::data.table(year = yy, Feature = gsub("`", "", rownames(cf)[f]), b = cf[f, 1], se = cf[f, 2])
  })
  r <- data.table::rbindlist(rows)
  if (!nrow(r)) return(NULL)
  r[, w := 1 / se^2]
  out <- r[, { bw <- sum(w * b) / sum(w); Q <- sum(w * (b - bw)^2); k <- .N
               .(meanCoef = bw, Q = Q, pQ = stats::pchisq(Q, k - 1, lower.tail = FALSE), I2 = max(0, (Q - (k - 1)) / Q) * 100, nYears = k,
                 signFlips = sum(diff(sign(b)) != 0), shareYearsPositive = mean(b > 0)) }, by = Feature]
  out[order(-I2)][]
}

#' Compare two arms that differ only in the number of predictive validation validation years (valYears 1 vs 2), on MATCHED splits: same window s..e, same
#' forecast year T, same pool of cases and the same shared test cases (the split seed comes from the split id); only the validation size and
#' the end of predictive validation's training years differ. Per contrast: difference (arm B minus arm A) per forecast year, then the across-year test.
#' A negative difference in "LaterYears_minus_RandomSplit" = predictive validation's advantage over the status quo is larger in arm B.
#' @param dirA,dirB the two arms: the object returned by analyzeRegimes(), a data.frame of paired contrasts (resultSchema("paired")), or an analysis folder (with pairedContrasts_perSplit.csv)
#' @export
compareValidationArms <- function(dirA, dirB, outDir = NULL, contrasts = c("LaterYears_minus_RandomSplit", "LaterYears_minus_RandomBlocks", "RandomBlocks_minus_LaterYears")) {
  A <- .asAnalysisTable(dirA, "pairedContrasts", "compareValidationArms"); B <- .asAnalysisTable(dirB, "pairedContrasts", "compareValidationArms")
  .validateTable(A, "paired", "compareValidationArms", "dirA"); .validateTable(B, "paired", "compareValidationArms", "dirB")
  keys <- c("splitId", "complexity", "replicate", "testYear", "horizon")
  out <- list()
  for (cn in intersect(contrasts, intersect(names(A), names(B)))) {
    m <- merge(A[, c(keys, cn), with = FALSE], B[, c(keys, cn), with = FALSE], by = keys, suffixes = c("_A", "_B"))
    m[, d := get(paste0(cn, "_B")) - get(paste0(cn, "_A"))]
    y <- m[, .(d = mean(d), a = mean(get(paste0(cn, "_A"))), b = mean(get(paste0(cn, "_B")))), by = testYear]
    r <- .yearTest(y$d); r[, `:=`(contrast = cn, matchedSplits = nrow(m), meanArmA = mean(y$a), meanArmB = mean(y$b))]
    out[[cn]] <- r
  }
  res <- data.table::rbindlist(out)
  if (!is.null(outDir)) { dir.create(outDir, recursive = TRUE, showWarnings = FALSE); data.table::fwrite(res, file.path(outDir, "arms_matched_comparison.csv")) }
  res[]
}

#' Refit arm versus the main run (post-hoc arm). Reads the allModels.csv of both analysis folders and compares, per forecast year (the unit),
#' the realized loss of: refit predictive validation vs refit status quo; refit predictive validation vs plain status quo; and what refitting itself changes in each regime.
#' @param mainDir,refitDir the main run and the refit arm: the object returned by analyzeRegimes(), a model table (resultSchema("models")), or an analysis folder (with allModels.csv)
#' @export
compareRefit <- function(mainDir, refitDir, outDir = NULL) {
  A <- .asAnalysisTable(mainDir, "models", "compareRefit"); B <- .asAnalysisTable(refitDir, "models", "compareRefit")
  .validateTable(A, "models", "compareRefit", "mainDir"); .validateTable(B, "models", "compareRefit", "refitDir")
  key <- c("splitId", "complexity", "replicate", "testYear", "horizon")
  lc <- if (all(c("realized") %in% names(A)) && "realized" %in% names(B)) "realized" else "testLossMean"        # the loss the analysis used (calibrated by default)
  w <- merge(data.table::dcast(A, splitId + complexity + replicate + testYear + horizon ~ typeValidation, value.var = lc),
             data.table::dcast(B, splitId + complexity + replicate + testYear + horizon ~ typeValidation, value.var = lc), by = key)
  prs <- list(c("LaterYearsRefit", "RandomSplitRefit", "LaterYearsRefit minus RandomSplitRefit"), c("LaterYearsRefit", "RandomSplit", "LaterYearsRefit minus RandomSplit"),
              c("LaterYearsRefit", "LaterYears", "effect of refitting LaterYears"), c("RandomSplitRefit", "RandomSplit", "effect of refitting RandomSplit"),
              c("LaterYearsBlocksRefit", "LaterYearsBlocks", "effect of refitting LaterYearsBlocks"), c("LaterYearsBlocksRefit", "LaterYearsRefit", "LaterYearsBlocksRefit minus LaterYearsRefit"),
              c("LaterYearsBlocksRefit", "RandomSplitRefit", "LaterYearsBlocksRefit minus RandomSplitRefit"))
  w[, bin := cut(horizon, c(0, 1, 2, 4, 9, Inf), labels = c("1", "2", "3-4", "5-9", "10+"))]
  res <- list()
  for (p in prs) if (all(p[1:2] %in% names(w))) {
    w[, d := get(p[1]) - get(p[2])]
    y <- w[, .(v = mean(d)), by = testYear]; res[[length(res) + 1L]] <- cbind(contrast = p[3], horizon = "all", .yearTest(y$v))
    for (b in levels(w$bin)) { y <- w[bin == b, .(v = mean(d)), by = testYear]; if (nrow(y) >= 3) res[[length(res) + 1L]] <- cbind(contrast = p[3], horizon = b, .yearTest(y$v)) }
  }
  out <- data.table::rbindlist(res)
  if (!is.null(outDir)) { dir.create(outDir, recursive = TRUE, showWarnings = FALSE); data.table::fwrite(out, file.path(outDir, "refit_vs_main.csv")) }
  out[]
}

#' A regime that was trained in a SEPARATE run folder (same splits, seeds, test sets and common training size) against the regimes of the base run, e.g. LaterYearsUnits
#' (predictive validation on unseen units) from the second run against the first. Paired on identical test cases; the forecast year is the unit. Negative = the added regime forecasts better.
#' @param baseDir,addDir the base run and the run that holds the added regime: the object returned by analyzeRegimes(), a model table with `realized` and `reported` (resultSchema("models")), or an analysis folder (with allModels.csv)
#' @export
compareAddedRegime <- function(baseDir, addDir, outDir = NULL, regime = "LaterYearsUnits", against = c("LaterYears", "RandomSplit", "RandomBlocks", "LaterYearsBlocks")) {
  A <- .asAnalysisTable(baseDir, "models", "compareAddedRegime"); B <- .asAnalysisTable(addDir, "models", "compareAddedRegime")
  .validateTable(A, "models", "compareAddedRegime", "baseDir"); .validateTable(B, "models", "compareAddedRegime", "addDir")
  if (!"reported" %in% names(B)) stop("compareAddedRegime: `addDir` needs the column `reported` (resultSchema(\"models\")).", call. = FALSE)
  B <- B[typeValidation == regime]
  if (!nrow(B)) stop("compareAddedRegime: the regime '", regime, "' is not in `addDir`.", call. = FALSE)
  key <- c("splitId", "complexity", "replicate", "testYear", "horizon")
  w <- merge(data.table::dcast(A, splitId + complexity + replicate + testYear + horizon ~ typeValidation, value.var = "realized"), B[, c(key, "realized"), with = FALSE], by = key)
  data.table::setnames(w, "realized", "added"); w[, bin := cut(horizon, c(0, 1, 2, 4, 9, Inf), labels = c("1", "2", "3-4", "5-9", "10+"))]
  res <- list()
  for (rg in intersect(against, names(w))) {
    w[, d := added - get(rg)]; nm <- paste(regime, "minus", rg)
    y <- w[, .(v = mean(d)), by = testYear]; res[[length(res) + 1L]] <- cbind(contrast = nm, scope = "all", .yearTest(y$v))
    for (b in levels(w$bin)) { y <- w[bin == b, .(v = mean(d)), by = testYear]; if (nrow(y) >= 3) res[[length(res) + 1L]] <- cbind(contrast = nm, scope = paste0("horizon ", b), .yearTest(y$v)) }
    for (k in sort(unique(w$complexity))) { y <- w[complexity == k, .(v = mean(d)), by = testYear]; res[[length(res) + 1L]] <- cbind(contrast = nm, scope = paste0("covariates ", k), .yearTest(y$v)) }
  }
  out <- data.table::rbindlist(res)
  ob <- B[, .(v = mean(realized - reported)), by = testYear]; out <- data.table::rbindlist(list(out, cbind(contrast = paste(regime, "optimism (realized minus reported)"), scope = "all", .yearTest(ob$v))), fill = TRUE)
  if (!is.null(outDir)) { dir.create(outDir, recursive = TRUE, showWarnings = FALSE); data.table::fwrite(out, file.path(outDir, paste0("added_regime_", regime, ".csv"))) }
  out[]
}
