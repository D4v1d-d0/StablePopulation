#' Evaluate the Stable-Stationary Constraint for Alpha
#'
#' Computes the difference between the reproductive output associated with a
#' candidate \eqn{\alpha} value and the stable-stationary target \eqn{R_0 = 1},
#' for a fixed \eqn{\beta} and fertility schedule.
#'
#' @param alpha A positive numeric value. Candidate Weibull scale parameter.
#' @param beta A positive numeric value. Weibull shape parameter.
#' @param fertility_rates A numeric vector of age-specific fertility values
#'   \eqn{m_x}.
#'
#' @return A numeric value equal to \eqn{\sum_x l_x(\alpha, \beta)m_x - 1}.
#'
#' @seealso \code{\link[stats]{uniroot}}, \code{\link{find_alphas}}
#'
#' @importFrom stats uniroot
#' @export
#'
#' @examples
#' alpha_objective(
#'   alpha = 5,
#'   beta = 1.2,
#'   fertility_rates = c(0, 0, 0.3, 0.7, 0.5)
#' )
alpha_objective <- function(alpha, beta, fertility_rates) {
  result <- calculate_population(alpha, beta, fertility_rates)
  result$births - 1
}


#' Find Alpha for a Fixed Beta Under R0 = 1
#'
#' Finds the Weibull scale parameter \eqn{\alpha} associated with a fixed shape
#' parameter \eqn{\beta}, using the stable-stationary constraint
#' \eqn{\sum_x l_x m_x = 1}.
#'
#' @param beta A positive numeric value. Weibull shape parameter.
#' @param fertility_rates A numeric vector of age-specific fertility values
#'   \eqn{m_x}.
#' @param tol A positive numeric value. Numerical tolerance in log-alpha passed to
#'   \code{\link[stats]{uniroot}}. Default is \code{1e-22}.
#'
#' @details Uses the shared log-alpha root solver and verifies the demographic
#'   residual. A failed reconstruction raises an informative error.
#' @return A numeric value giving the \eqn{\alpha} value associated with the
#'   supplied \eqn{\beta} and fertility schedule under the stable-stationary
#'   constraint.
#'
#' @export
#'
#' @examples
#' find_alphas(
#'   beta = 1.2,
#'   fertility_rates = c(0, 0, 0.3, 0.7, 0.5)
#' )
find_alphas <- function(beta, fertility_rates, tol = 1e-22) {
  solution <- solve_alpha(beta, fertility_rates, tol = tol)
  if (!isTRUE(solution$converged)) {
    stop_reconstruction(
      paste0("No valid alpha was found under the R0 = 1 constraint (status: ",
             solution$status, ")."),
      diagnostics = solution
    )
  }
  solution$alpha
}
