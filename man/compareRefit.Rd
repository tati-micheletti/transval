\name{compareRefit}
\alias{compareRefit}
\title{Refit arm against the main run}
\usage{
compareRefit(mainDir, refitDir, outDir = NULL)
}
\arguments{
\item{mainDir}{the main run: the object returned by \code{analyzeRegimes}, a model table (\code{resultSchema("models")}), or an analysis folder (with allModels.csv).}
\item{refitDir}{the refit run, in the same forms.}
\item{outDir}{optional output folder.}
}
\description{
Compares, per forecast year, the realised loss of refitted regimes with the other regime and with their non-refitted versions.
}
\value{
A data.table of contrasts by forecast distance.
}
