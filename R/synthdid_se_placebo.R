#' Calculate Placebo Standard Errors for Synthetic DID
#'
#' Computes placebo standard errors for synthetic difference-in-differences (DID) estimates.
#' This function is based on the methodology described in Arkhangelsky et al. (2021). It is
#' particularly useful when there is only one treated unit and performs a bootstrap procedure
#' to estimate the standard errors.
#'
#' @param estimate An estimate object obtained from \code{synthdid::synthdid_estimate()} or
#'   \code{causalverse::panel_estimate()}.
#' @param replications The number of bootstrap replications to perform. Defaults to 10000.
#' @param seed A numeric value for setting the random seed. Default is 1.
#'
#' @return
#' A named numeric vector of placebo standard errors, one for each element of
#' \code{synthdid_est_per()$est}. Its length is \code{T0 + 2 * T1}, where
#' \code{T0} and \code{T1} are the numbers of pre- and post-treatment periods:
#' \describe{
#'   \item{First \code{T0 + T1} elements}{SEs of the period-by-period effects,
#'     named after the columns of \code{setup$Y} (the time periods). Pre-treatment
#'     entries are placebo SEs of the pre-period fit.}
#'   \item{Last \code{T1} elements}{SEs of the cumulative average effect through
#'     each post-treatment period, named \code{"cum_ate_<period>"}. The final
#'     element is the SE of the overall average treatment effect.}
#' }
#'
#' \emph{Note}: The result is a vector even with a single treated unit and a
#' single \code{synthdid_estimate} object, because it reports one SE per period,
#' not one SE per estimate. For a single SE of the overall effect, take the last
#' element, or use \code{sqrt(vcov(estimate, method = "placebo"))}.
#'
#' @details
#' The function samples from the donor (control) units to construct placebo treatments
#' and estimates the standard deviation of the resulting null distribution, separately
#' for each period-level effect returned by \code{\link{synthdid_est_per}}.
#'
#' @references
#' Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W., & Wager, S. (2021).
#' Synthetic Difference-in-Differences. \emph{American Economic Review}, 111(12), 4088-4118.
#'
#' @export
#' @examples
#' \dontrun{
#' setup <- get_balanced_panel(
#'   data = fixest::base_stagg,
#'   adoption_cohort = 5,
#'   lags = 2,
#'   leads = 3,
#'   time_var = "year",
#'   unit_id_var = "id",
#'   treated_period_var = "year_treated"
#' ) |>
#'   dplyr::mutate(treatvar = if_else(time_to_treatment >= 0, 1, 0)) |>
#'   dplyr::mutate(treatvar = as.integer(if_else(year_treated > (5 + 2), 0, treatvar))) |>
#'   synthdid::panel.matrices(
#'     unit = "id",
#'     time = "year",
#'     outcome = "y",
#'     treatment = "treatvar"
#'   )
#' estimate <- synthdid::synthdid_estimate(setup$Y, setup$N0, setup$T0)
#'
#' se <- synthdid_se_placebo(estimate, replications = 200)
#' se                # one SE per period, then one per cumulative ATE
#' se[length(se)]    # SE of the overall average treatment effect
#' }
synthdid_se_placebo <- function(estimate, replications = 10000, seed = 1) {
  set.seed(seed)
  # Extract setup, options, and weights from the estimate object
  setup   <- attr(estimate, 'setup')
  opts    <- attr(estimate, 'opts')
  weights <- attr(estimate, 'weights')

  # Determine the number of treated units
  N1 <- nrow(setup$Y) - setup$N0

  # Validate number of controls versus treated units
  if (setup$N0 <= N1) {
    stop('You need more controls than treated units to run placebo standard errors.')
  }

  # Bootstrap function for computing standard errors
  theta <- function(ind) {
    N0_boot <- length(ind) - N1
    weights_boot <- weights
    weights_boot$omega <- sum_normalize(weights$omega[ind[seq_len(N0_boot)]])

    # Estimate using the synthdid_est_per function
    est <- do.call(synthdid_est_per,
                   list(Y       = setup$Y[ind, ],
                        N0      = N0_boot,
                        T0      = setup$T0,
                        weights = weights_boot))
    est$est
  }

  # Compute replicated estimates
  reps <- replicate(replications, theta(sample(seq_len(setup$N0))))

  # Compute standard errors (one per element of synthdid_est_per()$est)
  se <- sqrt((replications - 1) / replications) *
    if (is.matrix(reps)) apply(reps, 1, sd) else sd(reps)

  # Label each SE with the period, or cumulative ATE, it belongs to
  periods <- colnames(setup$Y)
  if (is.null(periods)) periods <- as.character(seq_len(ncol(setup$Y)))
  post_periods <- periods[-seq_len(setup$T0)]
  names(se) <- c(periods, paste0("cum_ate_", post_periods))
  se
}
