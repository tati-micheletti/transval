\name{readManifest}
\alias{readManifest}
\title{Read one stored manifest}
\usage{
readManifest(manifestDir, splitId, regime)
}
\arguments{
\item{manifestDir}{folder of the manifests.}
\item{splitId}{split identifier.}
\item{regime}{regime name.}
}
\description{
Reads the manifest of one regime of one split.
}
\value{
A data.table of \code{row} and \code{set}; an error if the file does not exist.
}
