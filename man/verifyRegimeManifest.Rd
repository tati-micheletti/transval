\name{verifyRegimeManifest}
\alias{verifyRegimeManifest}
\title{Re-check one model's manifest before training}
\usage{
verifyRegimeManifest(idx, manifest, regime, s, e, testYear, expected, valYears = 1L)
}
\arguments{
\item{idx}{case index.}
\item{manifest}{data.table of \code{row} and \code{set}.}
\item{regime}{regime name.}
\item{s}{first year of the window.}
\item{e}{last year of the history.}
\item{testYear}{forecast year.}
\item{expected}{named vector with nTrain, nVal and nTest from the plan.}
\item{valYears}{number of validation years.}
}
\description{
Guards against stale or hand-edited manifests: sizes against the plan, test cases in the forecast year, the year rules of the regime and, for grouped regimes, no unit in both training and validation.
}
\value{
TRUE invisibly; an error otherwise.
}
