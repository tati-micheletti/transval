\name{assignBlocks}
\alias{assignBlocks}
\title{Square spatial blocks with a random fold per block}
\usage{
assignBlocks(idx, blockKm, bufferKm = 0, nFolds = 4L, seed)
}
\arguments{
\item{idx}{case index from \code{buildCaseIndex}.}
\item{blockKm}{block side in kilometres.}
\item{bufferKm}{width of the buffer that spatial regimes remove around validation or test blocks, in kilometres.}
\item{nFolds}{number of folds.}
\item{seed}{integer seed of the fold assignment.}
}
\description{
Assigns every case to a square block of side \code{blockKm} (the key is "bx by") and every block to a random fold.
}
\value{
A list with the block key per case, block coordinates, the fold of each block and the settings.
}
\examples{
idx <- buildCaseIndex(data.table::as.data.table(transvalToy))
sp <- assignBlocks(idx, blockKm = 50, bufferKm = 10, nFolds = 4L, seed = 1L)
length(unique(sp$key))
}
