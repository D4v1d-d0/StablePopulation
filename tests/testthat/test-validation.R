test_that("internal validators accept coherent demographic vectors", {
  mx <- StablePopulation:::validate_fertility_rates(c(0, 0, 0.2, 0.5))
  lx <- StablePopulation:::validate_lx_observed(c(1, 0.9, 0.6, 0.2))

  expect_equal(mx, c(0, 0, 0.2, 0.5))
  expect_equal(lx, c(1, 0.9, 0.6, 0.2))
})

test_that("internal validators reject incoherent demographic vectors", {
  expect_error(
    StablePopulation:::validate_fertility_rates(c(0, -0.1, 0.2)),
    "negative"
  )
  expect_error(
    StablePopulation:::validate_fertility_rates(c(0, 0, 0)),
    "positive"
  )
  expect_error(
    StablePopulation:::validate_lx_observed(c(1, 0.7, 0.8)),
    "non-increasing"
  )
  expect_error(
    StablePopulation:::validate_lx_observed(c(0.9, 0.7, 0.4)),
    "must be 1"
  )
})

test_that("rounding corrections enforce a coherent survival profile", {
  lx <- c(a = 1 - 5e-9, b = 0.5, c = 0.5 + 5e-9, d = -5e-9)
  corrected <- StablePopulation:::validate_lx_observed(lx)
  expect_identical(corrected, c(a = 1, b = 0.5, c = 0.5, d = 0))
  expect_true(all(abs(lx - corrected) <= 1e-8))
  profile <- derive_demographic_profile(lx)
  expect_true(all(profile$D >= 0))
  expect_true(all(profile$D_relative >= 0))
  expect_true(all(profile$B[!is.na(profile$B)] >= 0 &
                    profile$B[!is.na(profile$B)] <= 1))
  expect_equal(sum(profile$D), unname(profile$R[1]), tolerance = 1e-12)

  # Each adjacent increase is small but the cumulative increase is too large.
  expect_error(
    StablePopulation:::validate_lx_observed(c(1, 0.5, 0.5 + 7e-9, 0.5 + 14e-9)),
    "non-increasing"
  )
})

test_that("historical population calculation handles one age class", {
  result <- calculate_population(1, 1, 0.4)
  expect_identical(result$population, 1)
  expect_equal(result$births, 0.4)
  expect_error(calculate_population(1, 1, numeric(0)), "at least one age class")
  expect_equal(calculate_population(4, 1.2, c(0, 0.3, 0.6))$population,
               weibull_survival(4, 1.2, 0:2))
})

test_that("a fixed beta argument is scalar even when values are repeated", {
  expect_error(reconstruct_population(c(0, 2), c(1, 1)), "exactly one")
})
