test_that("log-alpha solver resolves roots far outside historical bounds", {
  for (mx in list(c(0, 100), c(0, 1.01))) {
    for (beta in c(0.05, 0.1, 1, 100)) {
      sol <- StablePopulation:::solve_alpha(beta, mx)
      exact <- exp(-log(log(mx[2])) / beta)
      expect_true(sol$converged)
      expect_equal(sol$alpha / exact, 1, tolerance = 1e-10)
      expect_lt(abs(sol$residual), 1e-8)
      expect_equal(find_alphas(beta, mx) / exact, 1, tolerance = 1e-10)
    }
  }
})

test_that("a unique finite alpha requires fertility across the target", {
  for (mx in list(c(0, 1), c(0, 0.5), c(1, 0.2), c(1.1, 1))) {
    sol <- StablePopulation:::solve_alpha(1, mx)
    expect_false(sol$converged)
    expect_identical(sol$status, "no_finite_root")
    expect_true(is.na(sol$alpha))
    expect_error(find_alphas(1, mx), class = "stable_population_reconstruction_error")
    expect_error(reconstruct_population(mx, 1),
                 class = "stable_population_reconstruction_error")
  }
  sol <- StablePopulation:::solve_alpha(1, c(1, 0, 0))
  expect_identical(sol$status, "non_unique_root")
  expect_false(sol$converged)
})

test_that("failed beta candidates are excluded without stopping other candidates", {
  mx <- c(0, 2)
  grid <- c(1e-6, 0.5, 1, 1.5)
  sol <- scan_beta(mx, grid)
  expect_identical(sol$summary$stable, c(FALSE, TRUE, TRUE, TRUE))
  expect_true(is.na(sol$summary$alpha[1]))
  expect_true(all(is.na(sol$profiles[, 1])))
  expect_identical(sol$summary$status[1], "root_not_representable")
  expect_equal(sol$checks$n_stable, 3)
  expect_equal(select_beta(mx, c(1, 0.5), grid)$best_R0, 1, tolerance = 1e-8)
  expect_error(select_beta(mx, c(1, 0.5), beta_values = 1e-6),
               class = "stable_population_reconstruction_error")
})

test_that("Excel records failed sheets and continues in standard and full modes", {
  input <- tempfile(fileext = ".xlsx")
  mx <- c(0, 0.3, 0.75, 0.6)
  bad <- c(0, 0.1, 0.2, 0.3)
  lx <- reconstruct_population(mx, 1)$lx
  openxlsx::write.xlsx(list(
    fixed_bad = data.frame(mx = bad, beta = c(1, NA, NA, NA)),
    select_bad = data.frame(mx = bad, lx = lx),
    scan_bad = data.frame(mx = bad),
    fixed_good = data.frame(mx = mx, beta = c(1, NA, NA, NA))
  ), input)
  for (detail in c("standard", "full")) {
    output <- tempfile(fileext = ".xlsx")
    expect_warning(
      run <- run_reconstruction_excel(input, output, output_detail = detail,
                                      beta_values = c(0.5, 1, 1.5)),
      "3 sheet"
    )
    expect_identical(run$metadata$status, c("failed", "failed", "failed", "processed"))
    expect_true(file.exists(output))
    overview <- readxl::read_excel(output, sheet = "Overview", skip = 5L)
    expect_identical(overview$Status, c("Failed", "Failed", "Failed", "Processed"))
    expect_true(all(grepl("no_finite_root", overview$Notes[1:3])))
    expect_equal(run$results$fixed_good$R0, 1, tolerance = 1e-8)
    expect_true(all(is.na(run$metadata$selected_alpha[1:3])))
    if (detail == "full") {
      expect_true(all(!is.na(run$metadata$candidates_sheet[1:3])))
      fixed_diag <- readxl::read_excel(output, sheet = run$metadata$candidates_sheet[1])
      expect_identical(fixed_diag$status, "no_finite_root")
      expect_false(fixed_diag$converged)
    } else {
      expect_false(any(grepl("^(Candidates|Profiles|Metadata)", readxl::excel_sheets(output))))
    }
  }
})

test_that("a residual outside tolerance is retained only as a diagnostic", {
  mx <- c(0, 0.3, 0.75, 0.6)
  sol <- StablePopulation:::solve_alpha(1, mx, tol = 0.5)
  expect_false(sol$converged)
  expect_identical(sol$status, "root_outside_R0_tolerance")
  expect_true(is.finite(sol$alpha))
  expect_gt(abs(sol$residual), 1e-8)
  scan <- scan_beta(mx, 1, tol = 0.5)
  expect_true(is.na(scan$summary$alpha))
  expect_equal(scan$summary$alpha_approximation, sol$alpha)
  expect_equal(scan$summary$residual, sol$residual)
  expect_true(all(is.na(scan$profiles)))
  expect_error(reconstruct_population(mx, 1, tol = 0.5),
               class = "stable_population_reconstruction_error")
})

test_that("standard Excel reports partial candidate failures without new sheets", {
  mx <- c(0, 0.3, 0.75, 0.6)
  lx <- reconstruct_population(mx, 1)$lx
  input <- tempfile(fileext = ".xlsx")
  output <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(list(
    scan = data.frame(mx = mx),
    select = data.frame(mx = mx, lx = lx)
  ), input)
  run <- run_reconstruction_excel(input, output,
                                   beta_values = c(1e-6, 0.5, 1, 1.5))
  expect_identical(run$metadata$status, rep("processed", 2))
  expect_true(all(grepl("root_not_representable", run$metadata$note)))
  expect_true(all(grepl("3 stable candidates", run$metadata$overview_candidate_status)))
  expect_equal(length(readxl::excel_sheets(output)), 3)
  expect_equal(run$results$select$best_beta, 1)
})

test_that("Excel still raises invalid input errors", {
  input <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(data.frame(mx = c(0, -0.5, 2)), input)
  expect_error(run_reconstruction_excel(input), "negative")
})
