# Result tables: the analysis functions take plain data.frames with documented columns (resultSchema()).

.knownRegimeLabels <- function() { b <- unique(c(REGIMES, NEW_PLACES_REGIMES, NEW_UNITS_REGIMES)); c(b, paste0(b, "Refit"), paste0(b, "PoolRefit")) }

#' Documented columns of the result tables
#'
#' The analysis functions take plain data frames. This function returns the schema they check: one row per column, for three tables.
#' \code{results}: one row per trained model (input of \code{\link{analyzeRegimes}}). \code{paired}: the paired contrasts per split that
#' \code{analyzeRegimes} computes (input of \code{\link{compareValidationArms}}). \code{models}: the model table that \code{analyzeRegimes} computes,
#' with the columns \code{realized} and \code{reported} (input of \code{\link{compareRefit}} and \code{\link{compareAddedRegime}}).
#' The columns are: typeValidation, numberOfCovariates, splitId, replicate, testYear, horizon, historyEnd, windowStart, trainLossBest, bestEpoch,
#' epochsRun, epochCap, nTrain, nVal, nTest, nUnitsTrain, nUnitsTest, valLossCal, testLossCal, valLossBest, testLossMean, trainShare, complexity, realized, reported and contrasts.
#' @param table which table: "results", "paired", "models" or NULL for all
#' @return a data frame with the columns table, column, type, required, usedBy, meaning
#' @examples
#' resultSchema("results")[, c("column", "type", "required")]
#' @export
resultSchema <- function(table = NULL) {
  s <- utils::read.csv(system.file("extdata", "result_schema.csv", package = "transval"), stringsAsFactors = FALSE)
  if (!is.null(table)) s <- s[s$table %in% table, , drop = FALSE]
  rownames(s) <- NULL
  s
}

# check a table against the schema; stops with a message that names the function, the table and what is wrong
.validateTable <- function(x, table, fn, arg = "results") {
  if (!is.data.frame(x)) stop(fn, ": `", arg, "` must be a data.frame (or data.table) with the columns of resultSchema(\"", table, "\"), not a ", class(x)[1],
                              ".", call. = FALSE)
  if (!nrow(x)) stop(fn, ": `", arg, "` has no rows.", call. = FALSE)
  s <- resultSchema(table); s <- s[s$column != "contrasts", , drop = FALSE]
  miss <- setdiff(s$column[s$required], names(x))
  if (length(miss)) stop(fn, ": `", arg, "` is missing required column(s): ", paste(miss, collapse = ", "), ". See resultSchema(\"", table, "\").", call. = FALSE)
  for (i in which(s$column %in% names(x))) {
    v <- x[[s$column[i]]]
    ok <- if (s$type[i] == "numeric") is.numeric(v) else is.character(v) || is.factor(v)
    if (!ok) stop(fn, ": column `", s$column[i], "` of `", arg, "` must be ", s$type[i], " but is ", class(v)[1], ".", call. = FALSE)
  }
  invisible(TRUE)
}

# the results table: schema, regime labels, and at least one complete loss pair
.validateResults <- function(x, fn = "analyzeRegimes") {
  .validateTable(x, "results", fn)
  base <- unique(c(REGIMES, NEW_PLACES_REGIMES, NEW_UNITS_REGIMES))
  lab <- unique(as.character(x$typeValidation)); bad <- setdiff(lab, .knownRegimeLabels())
  if (length(bad)) stop(fn, ": unknown regime label(s) in `typeValidation`: ", paste(bad, collapse = ", "), ". Known labels: ", paste(base, collapse = ", "),
                        " (each also with the suffix Refit or PoolRefit).", call. = FALSE)
  hasCal <- all(c("valLossCal", "testLossCal") %in% names(x)); hasFit <- all(c("valLossBest", "testLossMean") %in% names(x))
  if (!hasCal && !hasFit) stop(fn, ": `results` needs the losses: either valLossCal and testLossCal, or valLossBest and testLossMean (see resultSchema(\"results\")).", call. = FALSE)
  invisible(TRUE)
}

# the table an analysis function needs, from a data frame, from the object returned by analyzeRegimes(), or from an analysis folder (the files analyzeRegimes writes)
.asAnalysisTable <- function(x, kind = c("pairedContrasts", "models"), fn = "compare") {
  kind <- match.arg(kind)
  if (is.character(x) && length(x) == 1L) {                                  # an analysis folder (the files analyzeRegimes writes)
    f <- file.path(x, if (kind == "models") "allModels.csv" else "pairedContrasts_perSplit.csv")
    if (!file.exists(f)) stop(fn, ": no ", basename(f), " in ", x, call. = FALSE)
    return(data.table::fread(f))
  }
  if (is.list(x) && !is.data.frame(x)) {                                     # the object returned by analyzeRegimes()
    t <- attr(x, kind); if (is.null(t)) stop(fn, ": this list does not come from analyzeRegimes() (no attribute '", kind, "').", call. = FALSE)
    return(data.table::copy(data.table::as.data.table(t)))
  }
  if (!is.data.frame(x)) stop(fn, ": expected a data.frame, the object returned by analyzeRegimes(), or an analysis folder, not a ", class(x)[1], ".", call. = FALSE)
  data.table::copy(data.table::as.data.table(x))
}

#' The two tables behind an analysis
#'
#' \code{analyzeRegimes} returns a list of result tables; two more tables are attached to it as attributes. This function returns them:
#' the model table (every model with its reported and realised loss, input of \code{compareRefit} and \code{compareAddedRegime}) and the paired contrasts per split (input of \code{compareValidationArms}).
#' @param analysis the object returned by \code{\link{analyzeRegimes}}
#' @return a list with the data tables \code{models} and \code{pairedContrasts}
#' @export
analysisTables <- function(analysis) list(models = .asAnalysisTable(analysis, "models", "analysisTables"), pairedContrasts = .asAnalysisTable(analysis, "pairedContrasts", "analysisTables"))
