\name{auditManifests}
\alias{auditManifests}
\title{Re-verify all manifests on disk}
\usage{
auditManifests(idx, plan, manifestDir, spatial, matchUnits = FALSE)
}
\arguments{
\item{idx}{case index.}
\item{plan}{the \code{plan} element of \code{generatePlan}.}
\item{manifestDir}{folder of the manifests.}
\item{spatial}{result of \code{assignBlocks}.}
\item{matchUnits}{the design setting used when the plan was built.}
}
\description{
Post-hoc audit of what was run: every stored manifest is checked against the case index with the same gates as at build time.
}
\value{
A data.table of the gate results; an error if any gate fails.
}
