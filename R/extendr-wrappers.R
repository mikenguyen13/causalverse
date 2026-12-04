# Bindings to the Rust routines in src/rust (see src/rust/src/lib.rs),
# written by hand in the form rextendr::document() generates.

#' @useDynLib causalverse, .registration = TRUE
NULL

cv_synthdid_fit <- function(y, n0, t0, opts, omega_init, lambda_init) {
  .Call(wrap__cv_synthdid_fit, y, n0, t0, opts, omega_init, lambda_init)
}

cv_synthdid_resample <- function(y, t0, rows, n0s, omega_inits, lambda_init, opts, threads) {
  .Call(wrap__cv_synthdid_resample, y, t0, rows, n0s, omega_inits, lambda_init, opts, threads)
}

cv_sc_weight_fw <- function(y, zeta, intercept, lambda, min_decrease, max_iter) {
  .Call(wrap__cv_sc_weight_fw, y, zeta, intercept, lambda, min_decrease, max_iter)
}
