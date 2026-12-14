\name{summariseRegimeSplit}
\alias{summariseRegimeSplit}
\title{Composition of the sets of one regime's split}
\usage{
summariseRegimeSplit(idx, split, splitId, regime)
}
\arguments{
\item{idx}{case index.}
\item{split}{one element of \code{buildRegimeSplits()$splits}.}
\item{splitId}{split identifier.}
\item{regime}{regime name.}
}
\description{
Counts cases and units and gives the year range of each set (train, val, test) for the audit trail.
}
\value{
A data.table with one row per set.
}
