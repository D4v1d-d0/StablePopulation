test_that("fit_weibull_free produces a finite unconstrained reference fit", {
  age <- 0:7
  lx <- weibull_survival(alpha = 4, beta = 1.2, age = age)
  lx[1] <- 1

  fit <- fit_weibull_free(
    lx_observed = lx,
    start_alpha = 4,
    start_beta = 1.2
  )

  expect_s3_class(fit, "stable_population_free_fit")
  expect_true(is.finite(fit$alpha))
  expect_true(is.finite(fit$beta))
  expect_lt(fit$RMSE, 1e-5)
})

test_that("free fit supports beta bounds excluding all standard starts", {
  lx <- weibull_survival(alpha = 5, beta = 4.5, age = 0:10)
  fit <- fit_weibull_free(lx, beta_bounds = c(4, 5))
  expect_true(fit$converged)
  expect_true(all(fit$attempts$start_beta >= 4 & fit$attempts$start_beta <= 5))
  expect_equal(fit$beta, 4.5, tolerance = 1e-3)
  expect_equal(fit$alpha, 5, tolerance = 1e-3)
  expect_lt(fit$RMSE, 1e-4)
  expect_error(fit_weibull_free(lx, beta_bounds = c(4, 5), start_beta = 1),
               "start_beta.*beta_bounds")
  expect_error(fit_weibull_free(lx, alpha_bounds = c(4, 6), start_alpha = 1),
               "start_alpha.*alpha_bounds")
})
