\name{withSeed}
\alias{withSeed}
\title{Evaluate an expression under a pinned RNG and a seed}
\usage{
withSeed(seed, expr)
}
\arguments{
\item{seed}{integer seed.}
\item{expr}{expression to evaluate.}
}
\description{
Pins the RNG algorithms, sets the seed, evaluates the expression and then restores the caller's RNG kind and state, so that building a split never disturbs the random numbers of the calling code.
}
\value{
The value of \code{expr}.
}
\examples{
withSeed(1L, sample(10, 3))
withSeed(1L, sample(10, 3))   # identical
}
