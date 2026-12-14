\name{verifyNewUnitsSplits}
\alias{verifyNewUnitsSplits}
\title{Leakage gates of the new-units arm}
\usage{
verifyNewUnitsSplits(idx, bundle, s, e, testYear, splitId, valYears = bundle$valYears \%||\% 
    1L, nFolds = 4L)
}
\arguments{
\item{idx}{case index.}
\item{bundle}{result of \code{buildNewUnitsSplits}.}
\item{s}{first year of the window.}
\item{e}{last year of the history.}
\item{testYear}{forecast year.}
\item{splitId}{split identifier.}
\item{valYears}{number of validation years.}
\item{nFolds}{number of folds used for the held-out units.}
}
\description{
Checks disjoint sets, identical test set, matched sizes, that no training or validation case of any regime belongs to a held-out unit (recomputed from the window), and the year and unit rules of each regime. Stops on any failure.
}
\value{
A data.table of the checks (all TRUE); an error otherwise.
}
