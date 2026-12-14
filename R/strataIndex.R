#' Case index of a long table of strata (a stratum = one chosen item plus its alternatives), ONE row per stratum.
#'
#' For data in which every case is a stratum of `steps` rows (for example an observed step plus available steps). The chosen item must be the
#' first row of each stratum and unique; strata must be stored in contiguous blocks of `steps` rows. The index has the same shape as buildCaseIndex() (row, unit, year, x, y), so
#' every split builder works on strata: a stratum is the case, the unit (for example an individual) repeats across strata.
#' @param tab long table, `steps` consecutive rows per stratum
#' @param steps rows per stratum (chosen item + alternatives)
#' @param strataCol column with the stratum identifier (equal within a stratum)
#' @param chosenCol logical column, TRUE for the chosen item (first row of each stratum)
#' @param unitCol,yearCol,xCol,yCol columns taken from the first row of each stratum
#' @param groupCol optional column (for example a burst of consecutive steps) that is pasted to the unit to form `groupKey`; without it `groupKey` is the stratum identifier
#' @return data.table(row, unit, year, x, y, stratum, groupKey)
#' @export
buildStrataCaseIndex <- function(tab, steps = 11L, strataCol = "stratum", chosenCol = "chosen", unitCol = "unit", yearCol = "year", xCol = "x", yCol = "y", groupCol = NULL) {
  miss <- setdiff(c(strataCol, unitCol, yearCol, xCol, yCol, chosenCol, groupCol), names(tab))
  if (length(miss)) stop("buildStrataCaseIndex: missing columns: ", paste(miss, collapse = ", "))
  nR <- nrow(tab); if (nR %% steps != 0) stop("buildStrataCaseIndex: number of rows is not a multiple of ", steps)
  first <- seq.int(1L, nR, by = steps); last <- first + steps - 1L; sid <- tab[[strataCol]]
  if (!all(sid[first] == sid[last])) stop("buildStrataCaseIndex: strata are not stored in contiguous blocks of ", steps)
  if (!all(tab[[chosenCol]][first] == TRUE) || sum(tab[[chosenCol]]) != length(first)) stop("buildStrataCaseIndex: the chosen item must be first and unique in every stratum")
  idx <- data.table::data.table(row = seq_along(first), unit = as.character(tab[[unitCol]][first]), year = as.integer(tab[[yearCol]][first]),
                                x = as.numeric(tab[[xCol]][first]), y = as.numeric(tab[[yCol]][first]), stratum = as.character(sid[first]))
  idx[, groupKey := if (!is.null(groupCol)) paste(unit, tab[[groupCol]][first], sep = "_") else stratum]
  if (anyDuplicated(idx$stratum)) stop("buildStrataCaseIndex: duplicated stratum ids")
  if (anyNA(idx[, .(unit, year, x, y)])) stop("buildStrataCaseIndex: NA in unit, year or coordinates")
  idx[]
}
