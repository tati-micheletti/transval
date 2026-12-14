# Demonstration, NOT evidence about real data: `transvalToy` was built with site memory and a drifting site level (random walk, sd 0.30 per year).
# With a trivial base-R model (log1p(count) ~ unit + x1 + x2 + x3), the standard check (random split of the past years, RandomSplit) reports a smaller loss than
# the model achieves on a later year, and its optimism (realised - reported) is larger than that of validating on the most recent year (LaterYears) and grows with the horizon.
# The directions asserted below were written into INSPECTION.md (section 8) before the check was run; only the parts that held with a margin of two standard errors
# over 30 split seeds are asserted (horizon 1 of RandomSplit did not hold: +0.016, se 0.019). The 30 seeds vary the splits only; the data are one fixed realisation.
test_that("on the toy data the standard check is optimistic, more so than validation on the latest year, and increasingly with horizon", {
  d <- optimismCheck(nSeed = 30L)
  z <- function(x) mean(x) / (sd(x) / sqrt(length(x)))
  tn <- d[regime == "RandomSplit"]; un <- d[regime == "LaterYears"]
  expect_true(all(c(tn$seed, un$seed) %in% 1:30))
  # T1: reported loss below realised loss for h = 2, 3, 4
  for (h in 2:4) expect_gt(z(tn[horizon == h]$optimism), 2)
  # T2: the standard check's optimism exceeds predictive validation's at every horizon (paired by split seed)
  for (h in 1:4) { a <- merge(tn[horizon == h, .(seed, o1 = optimism)], un[horizon == h, .(seed, o2 = optimism)], by = "seed"); expect_gt(z(a$o1 - a$o2), 2) }
  # T3: optimism of the standard check grows from horizon 1 to horizon 4
  a <- merge(tn[horizon == 4, .(seed, o4 = optimism)], tn[horizon == 1, .(seed, o1 = optimism)], by = "seed"); expect_gt(z(a$o4 - a$o1), 2)
  # T4: predictive validation's optimism also grows with horizon (it is not zero at horizon 1 in these data: the validation year is harder than the next year)
  a <- merge(un[horizon == 4, .(seed, o4 = optimism)], un[horizon == 1, .(seed, o1 = optimism)], by = "seed"); expect_gt(z(a$o4 - a$o1), 2)
  # the reported loss does not depend on the horizon (the validation set is fixed by e)
  expect_equal(as.vector(tapply(tn$reported, tn$horizon, mean)), rep(mean(tn[horizon == 1]$reported), 4), tolerance = 1e-12)
})
