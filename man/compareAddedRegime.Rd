\name{compareAddedRegime}
\alias{compareAddedRegime}
\title{A regime trained in a separate run against the base run}
\usage{
compareAddedRegime(baseDir, addDir, outDir = NULL, regime = "LaterYearsUnits", against = c("LaterYears", 
    "RandomSplit", "RandomBlocks", "LaterYearsBlocks"))
}
\arguments{
\item{baseDir}{the base run: the object returned by \code{analyzeRegimes}, a model table (\code{resultSchema("models")}), or an analysis folder (with allModels.csv).}
\item{addDir}{the run that holds the added regime, in the same forms; it needs the columns realized and reported.}
\item{outDir}{optional output folder.}
\item{regime}{the added regime.}
\item{against}{regimes of the base run to compare with.}
}
\description{
Paired on identical test cases; the forecast year is the unit; negative means the added regime forecasts better.
}
\value{
A data.table of contrasts overall, by distance and by covariate level, plus the optimism of the added regime.
}
