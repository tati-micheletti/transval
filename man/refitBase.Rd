\name{refitBase}
\alias{refitBase}
\title{Base regime of a refit regime name}
\usage{
refitBase(rg)
}
\arguments{
\item{rg}{character vector of regime names.}
}
\description{
Removes the suffix Refit or PoolRefit from a regime name.
}
\value{
Character vector of base regime names.
}
\examples{
refitBase("LaterYearsRefit")
}
