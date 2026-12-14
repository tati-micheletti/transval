\name{registerSeeds}
\alias{registerSeeds}
\title{Append rows to a seed registry}
\usage{
registerSeeds(registryPath, stage, name, seed, purpose)
}
\arguments{
\item{registryPath}{path of the csv file, or NULL to do nothing.}
\item{stage}{pipeline stage label.}
\item{name}{name of the seed.}
\item{seed}{the seed.}
\item{purpose}{what the seed is used for.}
}
\description{
Writes one line per seed used in a pipeline (stage, name, seed, purpose, time) to a csv file, appending to an existing file.
}
\value{
Invisible data.table of the rows written (NULL when \code{registryPath} is NULL).
}
