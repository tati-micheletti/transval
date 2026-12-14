\name{verifyNewPlacesSplits}
\alias{verifyNewPlacesSplits}
\title{Leakage gates of the new-places arm}
\usage{
verifyNewPlacesSplits(idx, bundle, s, e, testYear, splitId, spatial, valYears = bundle$valYears \%||\% 
    1L)
}
\arguments{
\item{idx}{case index.}
\item{bundle}{result of \code{buildNewPlacesSplits}.}
\item{s}{first year of the window.}
\item{e}{last year of the history.}
\item{testYear}{forecast year.}
\item{splitId}{split identifier.}
\item{spatial}{result of \code{assignBlocks}.}
\item{valYears}{number of validation years.}
}
\description{
Checks that sets are disjoint, that the test set is identical in every regime and entirely in the forecast year, that sizes match, that no training or validation case of any regime lies in the test blocks or their buffer, and the year and block rules of each regime. Stops on any failure.
}
\value{
A data.table of the checks (all TRUE), invisibly useful for the audit trail; an error otherwise.
}
