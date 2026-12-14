\name{regimes}
\docType{data}
\alias{regimes}
\alias{REGIMES}
\alias{NEW_PLACES_REGIMES}
\alias{NEW_UNITS_REGIMES}
\title{The validation regimes}
\format{Character vectors of regime names.}
\usage{
REGIMES
NEW_PLACES_REGIMES
NEW_UNITS_REGIMES
}
\description{
Names of the validation regimes of the three designs.
}
\details{
\itemize{
\item \code{LaterYears}: predictive validation; train on years s to e - v, validate on the last v years.
\item \code{RandomSplit}: the status quo; the same pool re-allocated at random to training and validation.
\item \code{RandomUnits}: validation on whole units (all their years), training on the other units.
\item \code{RandomBlocks}: validation on whole spatial blocks, training outside them and a buffer.
\item \code{LaterYearsBlocks}: predictive validation inside the spatial regime's validation blocks (later and in unseen places); its validation set is smaller by design.
\item \code{LaterYearsUnits}: predictive validation on units that are absent from training in every year.
\item \code{LeakyRandom}: leaky random draw from years s to the forecast year; a reference only, never compared with predictive validation.
}
\code{REGIMES} are the regimes of the main design, \code{NEW_PLACES_REGIMES} of the new-places arm and \code{NEW_UNITS_REGIMES} of the new-units arm.
}
\keyword{datasets}
