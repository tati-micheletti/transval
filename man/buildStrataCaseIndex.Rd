\name{buildStrataCaseIndex}
\alias{buildStrataCaseIndex}
\title{Case index of a long table of strata}
\usage{
buildStrataCaseIndex(tab, steps = 11L, strataCol = "stratum", chosenCol = "chosen",
  unitCol = "unit", yearCol = "year", xCol = "x", yCol = "y", groupCol = NULL)
}
\arguments{
\item{tab}{long table, \code{steps} consecutive rows per stratum}

\item{steps}{rows per stratum (chosen item + alternatives)}

\item{strataCol}{column with the stratum identifier (equal within a stratum)}

\item{chosenCol}{logical column, TRUE for the chosen item (first row of each stratum)}

\item{unitCol, yearCol, xCol, yCol}{columns taken from the first row of each stratum}

\item{groupCol}{optional column (for example a burst of consecutive steps) pasted to the unit to form \code{groupKey}; without it \code{groupKey} is the stratum identifier}
}
\value{
data.table(row, unit, year, x, y, stratum, groupKey)
}
\description{
A stratum is one chosen item plus its alternatives (for example an observed step plus 10 available steps). The chosen item must be the first row of each stratum and unique; strata must be stored in contiguous blocks of \code{steps} rows. The index has the same shape as \code{buildCaseIndex()}, so every split builder works on strata.
}
\examples{
tab <- data.frame(stratum = rep(1:4, each = 3), chosen = rep(c(TRUE, FALSE, FALSE), 4), unit = rep(c("a", "b"), each = 6),
                  year = 2001L, x = rep(1:4, each = 3), y = 1)
buildStrataCaseIndex(tab, steps = 3L)
}
