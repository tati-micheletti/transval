\name{noveltyStats}
\alias{noveltyStats}
\title{Novelty statistics of regime contrasts}
\usage{
noveltyStats(cs, pairs = NOVELTY_PAIRS)
}
\arguments{
\item{cs}{table with columns splitId, testYear, level, regime, row, DI and lossCal (one row per test case and regime).}
\item{pairs}{pairs of regime labels to contrast (default \code{NOVELTY_PAIRS}).}
}
\description{
Terciles of the novelty index, regime contrasts within terciles and slopes of the loss difference on log novelty; the forecast year is the unit.
}
\value{
A list of data.tables: DI_summary, tercile_means, tercile_contrasts, slope_on_logDI.
}
