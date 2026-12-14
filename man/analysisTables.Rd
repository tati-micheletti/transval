\name{analysisTables}
\alias{analysisTables}
\title{The two tables behind an analysis}
\usage{
analysisTables(analysis)
}
\arguments{
\item{analysis}{the object returned by \code{\link{analyzeRegimes}}.}
}
\description{
\code{analyzeRegimes} returns a list of result tables; two more tables are attached to it as attributes. This function returns them: the model table (every model with its reported and realised loss, input of \code{compareRefit} and \code{compareAddedRegime}) and the paired contrasts per split (input of \code{compareValidationArms}).
}
\value{
A list with the data tables \code{models} and \code{pairedContrasts}.
}
