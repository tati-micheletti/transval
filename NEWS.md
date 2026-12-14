# transval 0.0.0.9000

Initial release.

* Validation regimes for one forecast: validation on later years, random split, whole units, whole spatial blocks, later years inside held-out blocks or on unseen units, and a leaky random draw as a reference. All regimes of a split share the same case pool, the same test cases and the same training size.
* Leakage gates that stop the run when a case appears in two sets, the test set differs between regimes, sizes are not matched or a year rule is broken.
* Experiment plans (windows, forecast years, horizons, covariate levels), stored split manifests and a post-hoc audit of the manifests.
* New-places and new-units arms, and refit regimes.
* Analysis of the resulting losses with the forecast year as the independent unit: reported and realised loss, optimism, paired contrasts, covariate ladder, coefficient stability, novelty (distance to the training cases), and comparisons of arms. Results are passed as data frames with documented columns (`resultSchema()`).
* Settings stamps that stop a run whose settings differ from those of the stored results.
* Example data: `transvalToy` (an invented panel with known structure) and `transvalToyResults` (invented model results with a known answer).
* `auditPlan()`: a pre-launch audit that compares a plan with what the design says it must contain (model counts, regimes, levels, forecast years, horizons, block settings, training size, settings), re-verifies the stored manifests and the leakage gates, and returns a pass/fail table.
