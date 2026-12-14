\name{noveltyDI}
\alias{noveltyDI}
\title{Covariate-novelty index of test cases}
\usage{
noveltyDI(Zref, Ztest, nSample = 1000L, seed = 1L)
}
\arguments{
\item{Zref}{standardised, importance-weighted covariate matrix of the reference cases.}
\item{Ztest}{the same for the test cases.}
\item{nSample}{number of reference cases used to estimate the mean nearest-neighbour distance.}
\item{seed}{integer seed of that sample.}
}
\description{
Distance of every test case to its nearest reference case divided by the mean nearest-neighbour distance among reference cases (the dissimilarity index of Meyer and Pebesma, 2021).
}
\value{
A list with \code{di}, \code{dbar} and \code{nRef}.
}
\examples{
set.seed(1); Z <- matrix(rnorm(200), ncol = 2)
noveltyDI(Z, matrix(5, 3, 2))$di
}
