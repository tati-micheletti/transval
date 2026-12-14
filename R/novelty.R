#' Covariate-novelty (out-of-distribution) analysis.
#'
#' For every test case of the models at the chosen covariate levels, novelty = DI after Meyer and Pebesma (2021, Methods in Ecology and Evolution; area of applicability):
#' the weighted-Euclidean distance (in the standardised covariates of the level, weighted by the window's permutation importance) from the test case to its nearest
#' REFERENCE case, divided by the mean nearest-neighbour distance among reference cases. The reference set is the TRAINING cases of one reference regime of that split (its manifest),
#' so a test case has ONE novelty value that does not depend on the regime. Per-case losses are the calibrated ones (lossCal).
# The regime labels of the novelty tables are the regime names themselves.
#' Regime labels used in the novelty tables (identity map from the regime name, kept as a named vector so that only regimes with a label enter the analysis).
#'
#' @export
NOVELTY_LABELS <- c(LaterYears = "LaterYears", RandomSplit = "RandomSplit", RandomBlocks = "RandomBlocks", LaterYearsBlocks = "LaterYearsBlocks", LaterYearsUnits = "LaterYearsUnits", RandomUnits = "RandomUnits")
#' Pairs of regimes contrasted in the novelty analysis (first minus second).
#'
#' @export
NOVELTY_PAIRS <- list(c("LaterYearsUnits", "RandomSplit"), c("RandomBlocks", "RandomSplit"), c("LaterYearsUnits", "RandomBlocks"), c("LaterYearsBlocks", "RandomBlocks"), c("LaterYearsBlocks", "RandomSplit"),
                      c("LaterYearsUnits", "LaterYears"), c("LaterYearsBlocks", "LaterYearsUnits"), c("LaterYears", "RandomSplit"), c("LaterYearsBlocks", "LaterYears"), c("LaterYearsUnits", "RandomUnits"), c("RandomUnits", "RandomSplit"))

#' Covariate-novelty index (DI, after Meyer and Pebesma 2021) of test cases against a reference set.
#'
#' @param Zref,Ztest standardised and importance-weighted covariate matrices (reference cases, test cases)
#' @param nSample number of reference cases (random, seeded) used to estimate the mean nearest-neighbour distance among reference cases (leave-one-out)
#' @return list(di, dbar, nRef)
#' @export
noveltyDI <- function(Zref, Ztest, nSample = 1000L, seed = 1L) {
  nn <- function(A, B, selfIdx = NULL) {
    d2 <- outer(rowSums(A^2), rowSums(B^2), "+") - 2 * tcrossprod(A, B)
    if (!is.null(selfIdx)) d2[cbind(seq_len(nrow(A)), selfIdx)] <- Inf          # a reference case is not its own neighbour
    sqrt(pmax(apply(d2, 1, min), 0))
  }
  n <- nrow(Zref); smp <- if (n > nSample) withSeed(seed, sample.int(n, nSample)) else seq_len(n)
  dbar <- mean(nn(Zref[smp, , drop = FALSE], Zref, selfIdx = smp))
  if (!is.finite(dbar) || dbar <= 0) dbar <- 1                                    # degenerate reference (all cases identical): DI is then the raw distance
  list(di = nn(Ztest, Zref) / dbar, dbar = dbar, nRef = n)
}

#' Features of one ladder level (Inf = all): the first k features of a ranking, which is ordered from the most to the least important.
#'
#' @param ranking data.frame with a column `Feature`, ordered by importance
#' @param k number of covariates (Inf = all)
#' @export
featuresForLevel <- function(ranking, k) ranking$Feature[seq_len(if (is.infinite(k)) nrow(ranking) else min(k, nrow(ranking)))]

#' Novelty and calibrated per-case loss of every test case of every regime, for the given covariate levels.
#'
#' Every input is an object
#' or an accessor, so any pipeline can supply them; the computation (standardisation by the reference cases, importance weights, DI, one DI per test case).
#' @param plan data.frame of the models (columns splitId, windowStart, historyEnd, testYear, typeValidation, numberOfCovariates, modelName), as written by generatePlan()
#' @param X numeric matrix of all candidate covariates, one row per case of the case index (rows aligned with the index), column names = covariate names
#' @param manifests a folder with the stored manifests (see writeManifests()) or a function(splitId, regime) returning a data.table(row, set)
#' @param rankings a named list of covariate rankings (data.frames with columns Feature and Importance, most important first), named "s<windowStart>_e<historyEnd>", or a function(windowStart, historyEnd)
#' @param perCase a named list (names = modelName) of data.tables(row, set, lossCal) with the calibrated per-case losses of each model, or a function(modelName) returning that table or NULL when the model is missing
#' @param levels covariate levels to analyse
#' @param nSample number of reference cases used to estimate the mean nearest-neighbour distance
#' @param verbose print progress
#' @param refRegime the regime whose training cases form the reference set
#' @return data.table(splitId, testYear, level, regime, row, lossCal, DI)
#' @export
noveltyCases <- function(plan, X, manifests, rankings, perCase, levels = c(10, 50), nSample = 1000L, verbose = TRUE, refRegime = "LaterYears") {
  plan <- data.table::as.data.table(plan)
  getManifest <- if (is.function(manifests)) manifests else function(sid, rg) readManifest(manifests, sid, rg)                                               # transval
  getRanking <- if (is.function(rankings)) rankings else function(ws, he) rankings[[sprintf("s%d_e%d", ws, he)]]                                              # transval
  getPerCase <- if (is.function(perCase)) perCase else function(nm) perCase[[nm]]                                                                              # transval
  if (!is.matrix(X) || !is.numeric(X)) stop("noveltyCases: X must be a numeric matrix with one row per case and the covariate names as column names")       # transval
  storage.mode(X) <- "double"
  plan <- plan[numberOfCovariates %in% levels & typeValidation %in% names(NOVELTY_LABELS)]
  splits <- unique(plan[, .(splitId, windowStart, historyEnd)]); res <- list(); nMissing <- 0L
  for (i in seq_len(nrow(splits))) {
    sid <- splits$splitId[i]; rk <- getRanking(splits$windowStart[i], splits$historyEnd[i])
    if (is.null(rk)) stop("noveltyCases: no ranking for the window s", splits$windowStart[i], "_e", splits$historyEnd[i])                                      # transval
    man <- getManifest(sid, refRegime); ref <- man$row[man$set == "train"]; tst <- man$row[man$set == "test"]
    for (k in levels) {
      pk <- plan[splitId == sid & numberOfCovariates == k]; if (!nrow(pk)) next
      ff <- featuresForLevel(rk, k); w <- pmax(rk$Importance[match(ff, rk$Feature)], 0); w <- if (mean(w) > 0) w / mean(w) else rep(1, length(ff))
      Xr <- X[ref, ff, drop = FALSE]; mu <- colMeans(Xr); sg <- apply(Xr, 2, stats::sd); sg[!is.finite(sg) | sg == 0] <- 1
      zs <- function(M) sweep(sweep(sweep(M, 2, mu), 2, sg, "/"), 2, w, "*")
      di <- noveltyDI(zs(Xr), zs(X[tst, ff, drop = FALSE]), nSample = nSample, seed = stringSeed(paste("novelty", sid, k)))$di
      dd <- data.table::data.table(row = tst, DI = di)
      for (j in seq_len(nrow(pk))) {
        pc <- getPerCase(pk$modelName[j])
        if (is.null(pc)) { nMissing <- nMissing + 1L; next }
        pc <- data.table::as.data.table(pc); pc <- pc[set == "test", .(row, lossCal)]
        if (!setequal(pc$row, tst)) stop("noveltyCases: the saved test cases of ", pk$modelName[j], " differ from the manifest's test set")
        res[[length(res) + 1L]] <- cbind(data.table::data.table(splitId = sid, testYear = pk$testYear[j], level = k, regime = unname(NOVELTY_LABELS[pk$typeValidation[j]])), merge(pc, dd, by = "row"))
      }
    }
    if (verbose && i %% 50 == 0) message(sprintf("novelty: %d of %d splits", i, nrow(splits)))
  }
  if (nMissing) warning("noveltyCases: ", nMissing, " per-case results were missing and skipped")
  data.table::rbindlist(res)
}

#' Statistics of the plan: terciles of DI, regime contrasts within terciles, slopes of the loss difference on log(DI); the forecast year is the unit.
#' @param cs noveltyCases() output (several arms/levels may be stacked; levels are analysed separately)
#' @export
noveltyStats <- function(cs, pairs = NOVELTY_PAIRS) {
  cs <- data.table::copy(cs)
  u <- unique(cs[, .(splitId, level, row, DI)])
  br <- u[, .(b1 = stats::quantile(DI, 1 / 3, names = FALSE), b2 = stats::quantile(DI, 2 / 3, names = FALSE)), by = level]
  cs <- merge(cs, br, by = "level"); cs[, tercile := factor(ifelse(DI <= b1, "low", ifelse(DI <= b2, "mid", "high")), c("low", "mid", "high"))][, c("b1", "b2") := NULL]
  out <- list()
  out$DI_summary <- u[, .(cases = .N, p10 = stats::quantile(DI, .1, names = FALSE), median = stats::median(DI), p90 = stats::quantile(DI, .9, names = FALSE), max = max(DI)), by = level]
  ym <- cs[, .(m = mean(lossCal)), by = .(level, tercile, regime, testYear)]
  out$tercile_means <- ym[, .yearTest(m), by = .(level, tercile, regime)]
  wide <- data.table::dcast(cs, splitId + testYear + level + row + DI + tercile ~ regime, value.var = "lossCal")
  wide[, lDI := log(pmax(DI, 1e-6))]
  tc <- list(); sl <- list()
  for (p in pairs) if (all(p %in% names(wide))) {
    nm <- paste(p[1], "minus", p[2]); wide[, d := get(p[1]) - get(p[2])]
    tc[[nm]] <- wide[, .(m = mean(d)), by = .(level, tercile, testYear)][, .yearTest(m), by = .(level, tercile)][, contrast := nm]
    sl[[nm]] <- wide[, .(slope = stats::cov(lDI, d) / stats::var(lDI)), by = .(level, testYear)][is.finite(slope), .yearTest(slope), by = level][, contrast := nm]
  }
  out$tercile_contrasts <- data.table::rbindlist(tc); out$slope_on_logDI <- data.table::rbindlist(sl)
  out
}
