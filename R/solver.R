# Internal alpha solver used by the StablePopulation workflow.
# The same conventional Weibull model is solved in log(alpha) for stability.
solve_alpha <- function(
  beta,
  fertility_rates,
  tol = 1e-12,
  r0_tolerance = 1e-8
) {
  fertility_rates <- validate_fertility_rates(fertility_rates)
  if (length(beta) != 1L) {
    stop("'beta' must contain exactly one positive value.", call. = FALSE)
  }
  beta <- validate_beta_values(beta)
  tol <- validate_positive_scalar(tol, "tol")
  r0_tolerance <- validate_positive_scalar(r0_tolerance, "r0_tolerance")

  age <- seq.int(0L, length(fertility_rates) - 1L)
  positive <- which(age > 0 & fertility_rates > 0)
  m0 <- fertility_rates[1L]
  mx <- fertility_rates[positive]
  M <- sum(mx)
  target <- 1 - m0

  answer <- function(status, alpha = NA_real_, residual = NA_real_,
                     bracket = c(NA_real_, NA_real_), converged = FALSE) {
    list(alpha = alpha, R0 = residual + 1, residual = residual,
         converged = converged, status = status, bracket = bracket, beta = beta)
  }

  # For positive beta the objective is strictly increasing whenever fertility
  # occurs at a positive age. A unique finite root requires 0 < 1 - m0 < M.
  if (m0 == 1 && length(positive) == 0L) {
    return(answer("non_unique_root", residual = 0))
  }
  if (target <= 0 || M <= target) {
    return(answer("no_finite_root"))
  }
  if (!is.finite(M)) {
    return(answer("non_finite_fertility_sum"))
  }

  log_age <- log(age[positive])
  objective <- function(z) {
    sum(mx * exp(-exp(beta * (log_age - z)))) - target
  }

  # At the two fertile-age extremes, the survival at that age equals target/M.
  # These endpoints bracket the unique root, since the remaining ages lie
  # between them. Compute log(target/M) accurately when the ratio is near 1.
  log_q <- if (target / M > 0.5) {
    log1p(-(M - target) / M)
  } else {
    log(target) - log(M)
  }
  shift <- log(-log_q) / beta
  z_min <- log(.Machine$double.xmin * .Machine$double.eps)
  z_max <- log(.Machine$double.xmax)
  padding <- 1e-8 * max(1, abs(shift))
  lo <- max(z_min, min(log_age) - shift - padding)
  hi <- min(z_max, max(log_age) - shift + padding)

  if (!is.finite(lo) || !is.finite(hi) || lo > hi) {
    return(answer("root_not_representable"))
  }
  f_lo <- objective(lo)
  f_hi <- objective(hi)

  # Allow for rounding at a tightly computed bracket. This uses the same
  # log-scale objective and solver, with the full representable alpha domain.
  if (f_lo > 0 || f_hi < 0) {
    lo <- z_min
    hi <- z_max
    f_lo <- objective(lo)
    f_hi <- objective(hi)
  }
  bracket <- exp(c(lo, hi))
  if (!is.finite(f_lo) || !is.finite(f_hi) || f_lo > 0 || f_hi < 0) {
    return(answer("root_not_representable", bracket = bracket))
  }

  # Preserve the last approximation for diagnostics if the iteration limit
  # is reached; it cannot be accepted as a verified solution.
  root_warning <- FALSE
  root <- tryCatch(
    withCallingHandlers(
      stats::uniroot(objective, c(lo, hi), f.lower = f_lo, f.upper = f_hi,
                     tol = tol),
      warning = function(w) {
        root_warning <<- TRUE
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) NULL
  )
  if (is.null(root)) {
    return(answer("uniroot_failure", bracket = bracket))
  }

  alpha <- exp(root$root)
  if (!is.finite(alpha) || alpha <= 0) {
    return(answer("root_not_representable", bracket = bracket))
  }

  # Verify the rounded alpha using the public conventional Weibull expression.
  residual <- sum(weibull_survival(alpha, beta, age) * fertility_rates) - 1
  converged <- !root_warning && is.finite(residual) &&
    abs(residual) <= r0_tolerance
  status <- if (root_warning) {
    "uniroot_nonconvergence"
  } else if (converged) {
    "converged"
  } else {
    "root_outside_R0_tolerance"
  }
  answer(status, alpha, residual, bracket, converged)
}

# Distinguish an expected reconstruction failure from invalid inputs or
# unexpected programming/I/O errors. Batch workflows can catch this condition.
stop_reconstruction <- function(message, diagnostics = NULL) {
  stop(structure(
    list(message = message, call = NULL, diagnostics = diagnostics),
    class = c("stable_population_reconstruction_error", "error", "condition")
  ))
}
