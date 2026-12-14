\name{checkSettingsStamp}
\alias{checkSettingsStamp}
\title{Check (and, the first time, write) the settings stamp of a results folder}
\usage{
checkSettingsStamp(dir, stamp, resultPattern, adopt = identical(Sys.getenv("TRANSVAL_ADOPT_STAMP"), "1"),
  writeIfMissing = TRUE)
}
\arguments{
\item{dir}{folder of the results; created if missing}

\item{stamp}{\code{settingsStamp()} of the current run}

\item{resultPattern}{regular expression of the result files that would be reused (to recognise results of an unstamped, older run)}

\item{adopt}{TRUE stamps existing unstamped results with the current settings (an explicit decision of the user); the default is TRUE only when the environment variable TRANSVAL_ADOPT_STAMP is "1"}

\item{writeIfMissing}{FALSE for read-only stages (analysis): a missing stamp is then reported and nothing is written}
}
\value{
"match", "written", "adopted" or "missing" (read-only stage, no stamp); the function stops when the stamp differs or when unstamped results exist and \code{adopt} is FALSE.
}
\description{
Check (and, the first time, write) the settings stamp of a results folder.
}
\examples{
d <- file.path(tempdir(), "stampDemo")
st <- settingsStamp(list(lr = 0.001, epochs = 100L))
checkSettingsStamp(d, st, "_result[.]csv$")   # "written"
checkSettingsStamp(d, st, "_result[.]csv$")   # "match"
}
