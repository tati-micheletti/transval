\name{blockSizeFromAutocorrelation}
\alias{blockSizeFromAutocorrelation}
\title{Spatial block size from residual autocorrelation}
\usage{
blockSizeFromAutocorrelation(tab, response, baselineFeatures, unitCol = "unit", yearCol = "year", 
    xy = c("x", "y"), crs = 3035, family = c("nb", "gaussian"), minKm = 20, 
    maxKm = 400, numSample = 5000L)
}
\arguments{
\item{tab}{table restricted to the rows allowed (years before the test years).}
\item{response}{name of the response.}
\item{baselineFeatures}{names of the baseline covariates.}
\item{unitCol}{unit column.}
\item{yearCol}{year column.}
\item{xy}{names of the coordinate columns.}
\item{crs}{EPSG code of the coordinates.}
\item{family}{"nb" or "gaussian".}
\item{minKm}{lower bound of the block size.}
\item{maxKm}{upper bound.}
\item{numSample}{number of points for the variogram.}
}
\description{
Fits a baseline model, averages Pearson residuals per unit and fits a variogram with blockCV; the fitted range, bounded to [minKm, maxKm], is the block size. Needs the packages MASS (negative binomial), sf and blockCV. Use pre-test history only.
}
\value{
A list with rangeKm, blockKm, nUnits and the variograms.
}
