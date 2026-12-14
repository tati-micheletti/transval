\name{compareValidationArms}
\alias{compareValidationArms}
\title{Compare two arms that differ in the number of validation years}
\usage{
compareValidationArms(dirA, dirB, outDir = NULL, contrasts = c("LaterYears_minus_RandomSplit", 
    "LaterYears_minus_RandomBlocks", "RandomBlocks_minus_LaterYears"))
}
\arguments{
\item{dirA}{arm A: the object returned by \code{analyzeRegimes}, a data frame of paired contrasts (\code{resultSchema("paired")}), or an analysis folder (with pairedContrasts_perSplit.csv).}
\item{dirB}{arm B, in the same forms.}
\item{outDir}{optional output folder.}
\item{contrasts}{contrasts to compare.}
}
\description{
On matched splits (same window, forecast year, pool and test cases), computes the difference of a contrast between arm B and arm A per forecast year and tests it across years.
}
\value{
A data.table with one row per contrast.
}
