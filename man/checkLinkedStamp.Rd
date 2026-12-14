\name{checkLinkedStamp}
\alias{checkLinkedStamp}
\title{Check that a stamp stored in another folder agrees with the current one}
\usage{
checkLinkedStamp(dir, stamp, what = "intermediate result", adopt = identical(Sys.getenv("TRANSVAL_ADOPT_STAMP"), "1"))
}
\arguments{
\item{dir}{folder of the intermediate product (it holds settingsStamp.rds)}

\item{stamp}{\code{settingsStamp()} of the current run}

\item{what}{description used in the messages (for example "covariate ranking")}

\item{adopt}{accept a folder without a stamp (default only when TRANSVAL_ADOPT_STAMP is "1")}
}
\value{
"match" or "adopted-unchecked"; the function stops otherwise.
}
\description{
A ranking (or any intermediate product) that later models depend on must come from a run with the same settings as the models that use it.
}
