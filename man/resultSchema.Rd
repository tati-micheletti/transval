\name{resultSchema}
\alias{resultSchema}
\title{Documented columns of the result tables}
\usage{
resultSchema(table = NULL)
}
\arguments{
\item{table}{which table: "results", "paired", "models" or NULL for all.}
}
\description{
The analysis functions take plain data frames. This function returns the schema they check: one row per column, for three tables. \code{results}: one row per trained model (input of \code{\link{analyzeRegimes}}). \code{paired}: the paired contrasts per split that \code{analyzeRegimes} computes (input of \code{\link{compareValidationArms}}). \code{models}: the model table that \code{analyzeRegimes} computes, with the columns \code{realized} and \code{reported} (input of \code{\link{compareRefit}} and \code{\link{compareAddedRegime}}). The columns are: typeValidation, numberOfCovariates, splitId, replicate, testYear, horizon, historyEnd, windowStart, trainLossBest, bestEpoch, epochsRun, epochCap, nTrain, nVal, nTest, nUnitsTrain, nUnitsTest, valLossCal, testLossCal, valLossBest, testLossMean, trainShare, complexity, realized, reported and contrasts.
}
\value{
A data frame with the columns table, column, type, required, usedBy, meaning.
}
\examples{
resultSchema("results")[, c("column", "type", "required")]
}
