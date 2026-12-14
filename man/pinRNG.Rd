\name{pinRNG}
\alias{pinRNG}
\title{Pin R's random-number algorithms}
\usage{
pinRNG()
}
\description{
Sets the generator to Mersenne-Twister, the normal generator to Inversion and the sample generator to Rejection, so that a seed means the same thing on every machine and worker.
}
\value{
Invisible NULL.
}
