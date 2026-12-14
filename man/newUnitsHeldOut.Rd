\name{newUnitsHeldOut}
\alias{newUnitsHeldOut}
\title{Units held out in a window (new-units arm)}
\usage{
newUnitsHeldOut(idx, s, e, nFolds = 4L)
}
\arguments{
\item{idx}{case index.}
\item{s}{first year of the window.}
\item{e}{last year of the history.}
\item{nFolds}{number of folds (about 1/nFolds of the units are held out).}
}
\description{
One seeded fold of the units that appear from year s on; it depends on the window only, so the same units are held out for every forecast year and every regime of the window.
}
\value{
Character vector of held-out unit identifiers.
}
