\name{stampDifferences}
\alias{stampDifferences}
\title{Names of the settings that differ between two stamps}
\usage{
stampDifferences(a, b)
}
\arguments{
\item{a, b}{stamps from \code{settingsStamp()}}
}
\value{
Character vector of the names of differing settings; \code{character(0)} when they agree.
}
\description{
Numbers are compared with a tolerance and the hash is ignored, so integer and double storage of the same number agree.
}
