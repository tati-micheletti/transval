\name{noveltyCases}
\alias{noveltyCases}
\title{Novelty and calibrated per-case loss of every test case of every regime}
\usage{
noveltyCases(plan, X, manifests, rankings, perCase, levels = c(10, 50),
  nSample = 1000L, verbose = TRUE, refRegime = "LaterYears")
}
\arguments{
\item{plan}{data.frame of the models (columns splitId, windowStart, historyEnd, testYear, typeValidation, numberOfCovariates, modelName), as written by \code{generatePlan()}}

\item{X}{numeric matrix of all candidate covariates, one row per case of the case index, column names = covariate names}

\item{manifests}{a folder with the stored manifests (see \code{writeManifests()}) or a function(splitId, regime) returning a data.table(row, set)}

\item{rankings}{a named list of covariate rankings (data.frames with columns Feature and Importance, most important first), named "s<windowStart>_e<historyEnd>", or a function(windowStart, historyEnd)}

\item{perCase}{a named list (names = modelName) of data.tables(row, set, lossCal) with the calibrated per-case losses, or a function(modelName) returning that table or NULL when the model is missing}

\item{levels}{covariate levels to analyse}

\item{nSample}{number of reference cases used to estimate the mean nearest-neighbour distance}

\item{verbose}{print progress}

\item{refRegime}{the regime whose training cases form the reference set}
}
\value{
data.table(splitId, testYear, level, regime, row, lossCal, DI)
}
\description{
Every input is an object or an accessor, so any pipeline can supply them; the computation (standardisation by the reference cases, importance weights, DI after Meyer and Pebesma 2021, one DI per test case).
}
