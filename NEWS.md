
# multimedia 0.2.3

* `glmnet_model()` now defaults to `intercept = TRUE`. This changes glmnet results: fits absorb a nonzero outcome baseline instead of pushing it into the estimated coefficients. Pass `intercept = FALSE` to restore the previous behavior.

# multimedia 0.2.2

* Modify `mediation_data()` to support subclasses of `SummarizedExperiment`, motivated by Issue #7.

# multimedia 0.2.1

* Resolves [a bug](https://github.com/krisrs1128/multimedia/issues/2) in sensitivity analysis. Pretreatment variables were not being correctly read.

# multimedia 0.2.0

* Adds functions for sensitivity analysis: `sensitivity()`, `sensitivity_pathwise()`, and `sensitivity_perturb()`.
* Introduces test coverage and automated GitHub Actions.

# multimedia 0.1.0

* Initial BiorXiv submission
