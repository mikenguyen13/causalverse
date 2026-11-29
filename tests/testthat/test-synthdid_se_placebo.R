library(testthat)
library(causalverse)  
library(synthdid)

# Test 1: Function returns a list
test_that("synthdid_se_placebo returns a vector of double", {
  setup <- get_balanced_panel(
    data = fixest::base_stagg,
    adoption_cohort = 5,
    lags = 2,
    leads = 3,
    time_var = "year",
    unit_id_var = "id",
    treated_period_var = "year_treated"
  ) |>
    dplyr::mutate(treatvar = if_else(time_to_treatment >= 0, 1, 0)) |>
    dplyr::mutate(treatvar = as.integer(if_else(year_treated > (5 + 2), 0, treatvar))) |>
    synthdid::panel.matrices(
      unit = "id",
      time = "year",
      outcome = "y",
      treatment = "treatvar"
    )
  
  estimate <- synthdid::synthdid_estimate(setup$Y, setup$N0, setup$T0)
  result <- synthdid_se_placebo(estimate, replications = 1000)
  
  expect_type(result[1], "double")

  # One SE per period plus one per cumulative post-period ATE (issue #3)
  T0 <- setup$T0
  T1 <- ncol(setup$Y) - T0
  expect_length(result, T0 + 2 * T1)
  expect_named(result, c(colnames(setup$Y),
                         paste0("cum_ate_", colnames(setup$Y)[-seq_len(T0)])))
  expect_true(all(is.finite(result)))
})
