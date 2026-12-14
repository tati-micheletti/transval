\name{transvalToy}
\docType{data}
\alias{transvalToy}
\title{Synthetic units x years panel with known structure}
\format{A data frame with 720 rows and 8 variables:
\describe{
\item{unit}{unit identifier (u01 to u60); one position per unit}
\item{year}{year, 2001 to 2012}
\item{x, y}{projected coordinates in metres (0 to 200000)}
\item{x1}{covariate with a stable effect}
\item{x2}{covariate whose effect changes sign between years}
\item{x3}{covariate without effect}
\item{count}{Poisson count}
}}
\source{Simulated by data-raw/make_toy.R (seed 20261211).}
\usage{transvalToy}
\description{
A small, fully synthetic data set for examples and tests: 60 units on a 200 km x 200 km square observed in each of 12 years, with a count response. The structure is known because it was simulated: every unit has its own level (site memory, larger in the east); the level of each unit drifts as a random walk over the years (standard deviation 0.30 per year), so memory of the past becomes outdated; x1 has a stable effect (+0.5 on the log mean); the effect of x2 flips sign with the year (+0.4 in even years, -0.4 in odd years), so it does not transfer in time; x3 is noise. The truth is stored in \code{attr(transvalToy, "truth")}: the true log level of every unit and year (\code{logLevel}, units in rows, years in columns), the true effects and the generator parameters.
}
\examples{
data(transvalToy)
head(transvalToy)
idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
table(idx$year)
}
\keyword{datasets}
