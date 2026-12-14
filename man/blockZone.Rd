\name{blockZone}
\alias{blockZone}
\title{Cases inside given blocks or within the buffer around them}
\usage{
blockZone(idx, blocks, spatial)
}
\arguments{
\item{idx}{case index.}
\item{blocks}{block keys (as in \code{assignBlocks()$key}).}
\item{spatial}{result of \code{assignBlocks}.}
}
\description{
Returns, for every case of the index, whether it lies in one of the blocks or within \code{bufferKm} of them.
}
\value{
Logical vector with one element per case.
}
