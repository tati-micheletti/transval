# Generator of the shipped test data set `transvalToy` (run from the package root: Rscript data-raw/make_toy.R).
# A synthetic units x years panel with KNOWN structure, so that tests and examples can check what a validation regime should find:
#   * 60 units on a 200 km x 200 km square (coordinates in metres), 12 years (2001-2012), one count per unit and year (all units every year);
#   * site memory: every unit has its own log-mean level a_i (sd `siteSd`) that is largest in the east (spatial gradient);
#   * drift: the level of every unit follows a random walk over the years (sd `rwSd` per year), so memory of the past becomes outdated;
#   * x1: a covariate with a stable effect (+0.5 on the log mean);
#   * x2: a covariate whose effect flips sign with the year (+flipSize in even years, -flipSize in odd years): it does not transfer in time;
#   * x3: pure noise (no effect);
#   * count: Poisson draw from exp(level + 0.5 * x1 + effect(year) * x2).
# The truth is stored in attr(transvalToy, "truth"): the true log level of every unit and year (site level + drift), the true effects and the parameters.
# makeToy() exposes the parameters (documented ranges: rwSd 0.05-0.30, siteSd 0.3-1.0, flipSize 0.2-0.6); the shipped data use rwSd = 0.30.
makeToy <- function(seed = 20261211L, rwSd = 0.30, siteSd = 0.6, flipSize = 0.4, nUnit = 60L, years = 2001:2012, meanLevel = 1.2) {
  set.seed(seed)
  unit <- sprintf("u%02d", seq_len(nUnit))
  x <- runif(nUnit, 0, 2e5); y <- runif(nUnit, 0, 2e5)
  a0 <- rnorm(nUnit, mean = meanLevel, sd = siteSd) + 0.8 * (x / 2e5)
  x1u <- rnorm(nUnit)                                        # x1 is mostly a property of the place
  lev <- matrix(NA_real_, nUnit, length(years), dimnames = list(unit, years))
  d <- do.call(rbind, lapply(seq_len(nUnit), function(i) {
    drift <- cumsum(c(0, rnorm(length(years) - 1L, 0, rwSd)))
    x1 <- x1u[i] + rnorm(length(years), 0, 0.3)
    x2 <- rnorm(length(years)); x3 <- rnorm(length(years))
    flip <- ifelse(years %% 2L == 0L, flipSize, -flipSize)
    lev[i, ] <<- a0[i] + drift
    mu <- exp(a0[i] + drift + 0.5 * x1 + flip * x2)
    data.frame(unit = unit[i], year = years, x = x[i], y = y[i], x1 = x1, x2 = x2, x3 = x3, count = rpois(length(years), mu), stringsAsFactors = FALSE)
  }))
  o <- order(d$year, d$unit); d <- d[o, ]; rownames(d) <- NULL
  d$x <- round(d$x); d$y <- round(d$y); d$x1 <- round(d$x1, 3); d$x2 <- round(d$x2, 3); d$x3 <- round(d$x3, 3)
  attr(d, "truth") <- list(logLevel = round(lev, 3), effects = c(x1 = 0.5, x2_even = flipSize, x2_odd = -flipSize, x3 = 0),
                           params = c(seed = seed, rwSd = rwSd, siteSd = siteSd, flipSize = flipSize, meanLevel = meanLevel),
                           note = "logLevel = unit level + random-walk drift (rows = units, columns = years); log mean = logLevel + 0.5 x1 + sign(year) * flipSize * x2")
  d
}
if (sys.nframe() == 0L) {
  transvalToy <- makeToy()
  stopifnot(nrow(transvalToy) == 720L, !anyNA(transvalToy), !anyDuplicated(transvalToy[, c("unit", "year")]))
  save(transvalToy, file = file.path("data", "transvalToy.rda"), compress = "xz")
  cat("rows:", nrow(transvalToy), " size on disk (kB):", round(file.size(file.path("data", "transvalToy.rda")) / 1024, 1), "\n")
}
