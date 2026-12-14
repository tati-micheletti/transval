#' Base regime of a refit regime name ("LaterYearsRefit" -> "LaterYears", "...PoolRefit" -> same base).
#' @param rg character vector of regime names
#' @return character vector with the "Refit" / "PoolRefit" suffix removed
#' @export
refitBase <- function(rg) sub("(Pool)?Refit$", "", rg)
