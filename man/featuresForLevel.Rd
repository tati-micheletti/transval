\name{featuresForLevel}
\alias{featuresForLevel}
\title{Features of one ladder level}
\usage{
featuresForLevel(ranking, k)
}
\arguments{
\item{ranking}{data.frame with a column \code{Feature}, ordered by importance}

\item{k}{number of covariates (Inf = all)}
}
\value{
Character vector with the first \code{k} features of the ranking.
}
\description{
The first k features of a ranking, which is ordered from the most to the least important.
}
\examples{
featuresForLevel(data.frame(Feature = c("a", "b", "c")), 2)
}
