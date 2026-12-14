\name{settingsStamp}
\alias{settingsStamp}
\title{Settings stamp of a results folder}
\usage{
settingsStamp(settings)
}
\arguments{
\item{settings}{a named list of the settings that decide what a result means (numbers, strings, vectors, nested lists)}
}
\value{
The settings sorted by name, with the attribute \code{hash} (md5 of the serialised settings).
}
\description{
A pipeline that skips every model whose result file already exists does not know which settings made that file. A stamp (settingsStamp.rds) in every folder that holds results records the effective settings of the run; \code{checkSettingsStamp()} makes a later run with other settings stop instead of silently mixing old and new results.
}
\examples{
settingsStamp(list(learningRate = 0.001, epochs = 100L, data = "v2"))
}
