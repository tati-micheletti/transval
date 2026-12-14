\name{buildCaseIndex}
\alias{buildCaseIndex}
\title{Case index: one row per case of the final table}
\usage{
buildCaseIndex(tab, unitCol = "unit", yearCol = "year", xCol = "x", yCol = "y")
}
\arguments{
\item{tab}{table with one row per case (a data frame or data.table).}
\item{unitCol}{name of the column that identifies the unit that repeats across cases.}
\item{yearCol}{name of the year column.}
\item{xCol}{name of the x coordinate column (projected metres).}
\item{yCol}{name of the y coordinate column (projected metres).}
}
\description{
The splits only need to know which case (row), which unit repeats across cases (for example a site or an individual), when (year) and where (x, y in projected metres, used only to build spatial blocks). Everything else stays in the user's own table.
}
\value{
A data.table with columns \code{row}, \code{unit}, \code{year}, \code{x}, \code{y}. Stops if columns are missing, if a unit appears twice in the same year, or if there are missing values.
}
\examples{
idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
head(idx)
}
