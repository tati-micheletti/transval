\name{coefficientStability}
\alias{coefficientStability}
\title{Per-year stability of covariate coefficients}
\usage{
coefficientStability(tab, response, features, yearCol = "year", years = NULL, minCases = 200L)
}
\arguments{
\item{tab}{table with the response, the covariates and the year.}
\item{response}{name of the count response.}
\item{features}{names of the covariates.}
\item{yearCol}{name of the year column.}
\item{years}{years to use (default all).}
\item{minCases}{years with fewer cases are skipped.}
}
\description{
Fits a negative-binomial GLM per year on standardised covariates and summarises how much each coefficient changes across years (Cochran's Q, I-squared, sign flips). A covariate with a large I-squared is of the kind whose signal does not transfer in time. Needs the package MASS.
}
\value{
A data.table ordered by I-squared (Feature, meanCoef, I2, Q, pQ, nYears, signFlips, shareYearsPositive), or NULL if no year could be fitted.
}
