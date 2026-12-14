\name{stringSeed}
\alias{stringSeed}
\title{Deterministic string to integer seed}
\usage{
stringSeed(x)
}
\arguments{
\item{x}{a string (or anything coerced to one).}
}
\description{
Hashes a string into an integer in [1, 2147483646] without any dependency; the same string gives the same seed everywhere. Split and model seeds are made from their identifiers with it.
}
\value{
An integer seed.
}
\examples{
stringSeed("s2001_e2008_T2009")
}
