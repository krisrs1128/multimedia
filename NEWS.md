
# multimedia 0.3.0

* `glmnet_model()` now defaults to `intercept = TRUE`. This does not change the direct or indirect effect estimates but does change the interpretation of the individual coefficients. To recover previous analysis results, you can set `intercept = FALSE`.
* We changed the `standard_deviations()` to use the square root of the deviance or prediction errors. This is the same bug from the 0.2.1 item but in the context of the sensitivity analysis.

# multimedia 0.2.2

* Modify `mediation_data()` to support subclasses of `SummarizedExperiment`, motivated by Issue #7.

# multimedia 0.2.1

* Resolves [a bug](https://github.com/krisrs1128/multimedia/issues/2) in sensitivity analysis. Pretreatment variables were not being correctly read.

# multimedia 0.2.0

* Adds functions for sensitivity analysis: `sensitivity()`, `sensitivity_pathwise()`, and `sensitivity_perturb()`.
* Introduces test coverage and automated GitHub Actions.

# multimedia 0.1.0

* Initial BiorXiv submission
