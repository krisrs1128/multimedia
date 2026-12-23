set.seed(20240826)

# Joy dataset example
exper <- mediation_data(demo_joy(), "PHQ", "treatment", starts_with("ASV"))

test_that("Estimation with RF works in a simple case.", {
    model <- multimedia(exper) |>
        estimate(exper)

    predictions <- predict(model)
    expect_equal(names(predictions), c("mediators", "outcomes"))
    expect_equal(colnames(predictions$mediators), mediators(model))
    expect_equal(mediators(model), paste0("ASV", 1:5))
})

test_that("Estimation with glmnet works in a simple case", {
    model <- multimedia(exper, glmnet_model(lambda = .1)) |>
        estimate(exper)

    predictions <- predict(model)
    expect_equal(names(predictions), c("mediators", "outcomes"))
    expect_equal(colnames(predictions$mediators), mediators(model))
    expect_equal(mediators(model), paste0("ASV", 1:5))
})

test_that("Can compile and estimate a BRMS model.", {
    model <- multimedia(exper, brms_model())
    expect_equal(outcome_model(model)@model_type, "brms_model()")
    model <- estimate(model, exper)
    expect_s4_class(model, "multimedia")
    y_hat <- predict(model)
    expect_named(y_hat, c("mediators", "outcomes"))
    expect_named(y_hat$mediators, paste0("ASV", 1:5))

    samples <- multimedia:::brms_sampler(model@outcome@estimates)
    expect_named(samples, "PHQ")
    expect_equal(dim(samples), c(100, 1))
})

test_that("glmnet null models absorb a nonzero outcome baseline", {
  set.seed(1)
  n <- 2000; trt <- rep(0:1, each = n / 2); m1 <- trt + rnorm(n); m2 <- trt + rnorm(n)
  d <- data.frame(trt = factor(trt), m1, m2, y1 = 5 + m1 + rnorm(n), y2 = 5 + 0.5 * trt + m2 + rnorm(n))
  exper <- mediation_data(d, c("y1", "y2"), "trt", c("m1", "m2"))
  fit <- multimedia(exper, glmnet_model(progress = FALSE)) |>
    estimate(exper)
  null <- nullify(fit, "T->Y") |>
    estimate(exper)
  f <- null@outcome@estimates$y1
  expect_lt(abs(sqrt(deviance(f) / f$nobs) - 1), 0.1)
})

test_that("users can still turn the glmnet intercept off", {
  fit <- estimator(glmnet_model(progress = FALSE, intercept = FALSE))(mpg ~ hp + wt, data = mtcars)
  expect_equal(unname(as.matrix(coef(fit$mpg))["(Intercept)", 1]), 0)
})
test_that("glmnet and rf samplers add noise with the residual SD, not its variance", {
  set.seed(1)
  d <- data.frame(x = rnorm(2000), z = rnorm(2000))
  d$y <- d$x + rnorm(2000, sd = 3)

  fit <- estimator(glmnet_model(progress = FALSE))(y ~ x + z, data = d)
  noise <- glmnet_sampler(fit, d)$y - predict(fit$y, newdata = d)[, 1]
  expect_equal(sd(noise), sqrt(deviance(fit$y) / fit$y$nobs), tolerance = 0.1)

  fit <- estimator(rf_model(progress = FALSE))(y ~ x + z, data = d)
  noise <- rf_sampler(fit, d)$y - predict(fit$y, data = d)$predictions
  expect_equal(sd(noise), sqrt(fit$y$prediction.error), tolerance = 0.1)
})
