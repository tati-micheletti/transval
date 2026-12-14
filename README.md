# transval

Transfer validation of ecological forecasts: build and check the data splits that decide **how** a forecast model is validated, before any model is trained.

A forecast is usually scored by randomly splitting the data. Because ecological data are spatiotemporally autocorrelated, a random split lets information leak from training into evaluation, and the forecast looks more reliable than it is for upcoming years or unseen places. `transval` builds, for one forecast, several validation regimes from **the same pool of cases, the same shared test cases and the same training size**, so differences between regimes reflect how the evaluation was organised and not how much data it used:

| Regime | Validation |
|---|---|
| `LaterYears` | the last year(s) of the history (predictive validation) |
| `RandomSplit` | random cases of the same pool (the usual random split) |
| `RandomUnits`, `RandomBlocks` | whole units, or whole spatial blocks |
| `LaterYearsBlocks`, `LaterYearsUnits` | the last year, inside held-out blocks, or on units absent from training |
| `LeakyRandom` | a leaky random draw, used only as a reference |

Every split passes hard leakage gates (no case in two sets, identical test set, matched sizes, year rules, no unit or block shared where it must not be) and stops the run on failure. The package also writes the experiment plan, stores and audits manifests, and analyses the resulting losses with the **forecast year** as the independent unit.

`transval` contains **no modelling code**. Train any model on the splits you get.

## Example

```r
library(transval)
tab <- data.table::as.data.table(transvalToy)        # 60 units x 12 years, synthetic
idx <- buildCaseIndex(tab)                           # unit, year, x, y of every case
sp  <- assignBlocks(idx, blockKm = 50, bufferKm = 10, nFolds = 4L, seed = 1L)

# one split: history 2001-2008, forecast year 2009
b <- buildRegimeSplits(idx, s = 2001, e = 2008, testYear = 2009, seed = 123L, spatial = sp,
                       minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L)
b$sizes                                              # common training, validation and test sizes
b$splits$LaterYears                                # data.table(row, set): train / val / test
verifyRegimeSplits(idx, b, 2001, 2008, 2009, "example", sp)   # stops if anything leaks

# a whole experiment: every window, forecast year and horizon
pl <- generatePlan(idx, startYear = 2001, endYear = 2012, minTrainYears = 4L, horizons = 1:2,
                   covariateLevels = c(1, 2), blockKm = 50, bufferKm = 10,
                   minTrain = 100L, minVal = 20L, minTest = 10L, minTrainFraction = 0.5, minValLaterBlocks = 5L,
                   regimes = c("LaterYears", "RandomSplit", "RandomBlocks", "LaterYearsBlocks", "LeakyRandom"))
head(pl$plan)                                        # one row per model to train
# before launching anything: compare the plan with what the design says it must contain
a <- auditPlan(pl, expected = list(nModels = nrow(pl$plan), horizons = 1:2, levels = c(1, 2), blockKm = 50))
a                                                    # one row per item: expected, observed, pass
attr(a, "allPass")                                   # TRUE only when every item passed
```

## Analysing results: one table, documented columns

After training the models, put one row per model into a data frame (the columns are listed by `resultSchema()`) and pass it to `analyzeRegimes()`. It computes reported loss, realised loss, optimism and the paired contrasts between regimes, with the forecast year as the independent unit.

```r
data(transvalToyResults)                                  # 288 invented models with a known answer
resultSchema("results")[, c("column", "type", "required")]  # what the table must contain
res <- analyzeRegimes(transvalToyResults, nCovariatesAll = 50, excludeRegimes = character(0))
res$contrasts_pooled[contrast == "LaterYears_minus_RandomSplit"]   # negative: validation on later years forecast better
res$optimism_pooled                                       # realised minus reported loss, by regime
tabs <- analysisTables(res)                               # model table and paired contrasts, for the comparison functions
# compareValidationArms(resA, resB), compareRefit(res, refitRes) and compareAddedRegime(res, addRes) take such objects (or the tables from analysisTables())
```

Missing columns, wrong types, an empty table and unknown regime labels stop with a message that names the problem.

## Test data

```r
data(transvalToy)     # 60 units x 12 years, synthetic; the true effects are in attr(transvalToy, "truth")
```

## How to cite

The license (GPL-3, or any later version) lets anyone use, change and share the code; modified versions that are distributed must stay under the same license. We ask that you cite the package when you use it; `citation("transval")` prints the reference, and `CITATION.cff` is read by GitHub and Zenodo.

> Micheletti, T. (2026). transval: Transfer Validation of Ecological Forecasts. R package version 0.0.0.9000. DOI: [to be added at the first release]

## Status

Version 0.0.0.9000, under development.
