\name{writeManifests}
\alias{writeManifests}
\title{Write split manifests once}
\usage{
writeManifests(bundles, manifestDir)
}
\arguments{
\item{bundles}{the \code{bundles} element of \code{generatePlan}.}
\item{manifestDir}{folder for the manifests.}
}
\description{
Stores the (row, set) table of every regime of every split as an rds file and refuses to overwrite an existing manifest with a different one.
}
\value{
The folder, invisibly.
}
