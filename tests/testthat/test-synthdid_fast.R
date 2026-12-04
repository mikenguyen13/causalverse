# The Rust solver must reproduce synthdid's results, not just approximate them:
# same weights, same objective path, same standard errors for the same seed.

prop99 <- function() {
  synthdid::panel.matrices(synthdid::california_prop99)
}

random_panel <- function(N = 60, Tt = 25, N0 = 50, T0 = 18, seed = 3) {
  set.seed(seed)
  Y <- matrix(rnorm(N * Tt), N) + outer(rnorm(N), rep(1, Tt)) +
    outer(rep(1, N), cumsum(rnorm(Tt)))
  Y[(N0 + 1):N, (T0 + 1):Tt] <- Y[(N0 + 1):N, (T0 + 1):Tt] + 2
  list(Y = Y, N0 = N0, T0 = T0)
}

test_that("synthdid_estimate_fast matches synthdid_estimate on prop99", {
  s <- prop99()
  ref <- synthdid::synthdid_estimate(s$Y, s$N0, s$T0)
  fast <- synthdid_estimate_fast(s$Y, s$N0, s$T0)

  expect_s3_class(fast, "synthdid_estimate")
  expect_equal(c(fast), c(ref), tolerance = 1e-10)
  wr <- attr(ref, "weights")
  wf <- attr(fast, "weights")
  expect_identical(names(wf), names(wr))
  expect_equal(wf$omega, wr$omega, tolerance = 1e-10)
  expect_equal(wf$lambda, wr$lambda, tolerance = 1e-10)
  expect_identical(is.na(wf$vals), is.na(wr$vals))
  expect_equal(wf$vals, wr$vals, tolerance = 1e-10)
  expect_equal(attr(fast, "opts"), attr(ref, "opts"))
  expect_equal(attr(fast, "setup"), attr(ref, "setup"))
})

test_that("synthdid_estimate_fast matches with several treated units and options", {
  s <- random_panel()
  ref <- synthdid::synthdid_estimate(s$Y, s$N0, s$T0, sparsify = NULL)
  fast <- synthdid_estimate_fast(s$Y, s$N0, s$T0, sparsify = NULL)
  expect_equal(c(fast), c(ref), tolerance = 1e-10)

  ref <- synthdid::synthdid_estimate(s$Y, s$N0, s$T0, omega.intercept = FALSE, eta.lambda = 0.1)
  fast <- synthdid_estimate_fast(s$Y, s$N0, s$T0, omega.intercept = FALSE, eta.lambda = 0.1)
  expect_equal(c(fast), c(ref), tolerance = 1e-10)
  expect_equal(attr(fast, "weights")$omega, attr(ref, "weights")$omega, tolerance = 1e-10)

  # fixed weights: nothing is solved
  w <- list(omega = rep(1 / s$N0, s$N0), lambda = rep(1 / s$T0, s$T0))
  ref <- synthdid::synthdid_estimate(s$Y, s$N0, s$T0, weights = w)
  fast <- synthdid_estimate_fast(s$Y, s$N0, s$T0, weights = w)
  expect_equal(c(fast), c(ref), tolerance = 1e-12)
})

test_that("synthdid_estimate_fast hands covariates and custom sparsify to synthdid", {
  s <- random_panel(N = 30, Tt = 12, N0 = 25, T0 = 8)
  X <- array(rnorm(length(s$Y)), dim = c(dim(s$Y), 1))
  ref <- synthdid::synthdid_estimate(s$Y, s$N0, s$T0, X = X)
  fast <- synthdid_estimate_fast(s$Y, s$N0, s$T0, X = X)
  expect_equal(c(fast), c(ref))

  half <- function(v) { v[v <= max(v) / 2] <- 0; v / sum(v) }
  ref <- synthdid::synthdid_estimate(s$Y, s$N0, s$T0, sparsify = half)
  fast <- synthdid_estimate_fast(s$Y, s$N0, s$T0, sparsify = half)
  expect_equal(c(fast), c(ref))
})

test_that("synthdid_vcov_fast matches synthdid's vcov for the same seed", {
  s <- random_panel()
  est <- synthdid::synthdid_estimate(s$Y, s$N0, s$T0)
  for (m in c("placebo", "bootstrap", "jackknife")) {
    set.seed(11)
    ref <- stats::vcov(est, method = m, replications = 15)
    set.seed(11)
    fast <- synthdid_vcov_fast(est, method = m, replications = 15)
    expect_equal(fast, ref, tolerance = 1e-8, label = m)
  }
})

test_that("synthdid_vcov_fast works for sc and did estimates", {
  s <- prop99()
  for (f in list(synthdid::sc_estimate, synthdid::did_estimate)) {
    est <- f(s$Y, s$N0, s$T0)
    set.seed(5)
    ref <- stats::vcov(est, method = "placebo", replications = 10)
    set.seed(5)
    fast <- synthdid_vcov_fast(est, method = "placebo", replications = 10)
    expect_equal(fast, ref, tolerance = 1e-8)
  }
})

test_that("threads do not change synthdid_vcov_fast", {
  s <- random_panel()
  est <- synthdid_estimate_fast(s$Y, s$N0, s$T0)
  set.seed(2)
  one <- synthdid_vcov_fast(est, "placebo", replications = 12, threads = 1)
  set.seed(2)
  four <- synthdid_vcov_fast(est, "placebo", replications = 12, threads = 4)
  expect_identical(one, four)
})

test_that("synthdid_vcov_fast returns NA where synthdid does", {
  s <- prop99() # one treated unit
  est <- synthdid_estimate_fast(s$Y, s$N0, s$T0)
  expect_true(is.na(synthdid_vcov_fast(est, "bootstrap", replications = 5)))
  expect_true(is.na(synthdid_vcov_fast(est, "jackknife")))
  expect_error(synthdid_vcov_fast(1, "placebo"), "synthdid_estimate")
})

test_that("the Rust solver rejects bad input instead of crashing", {
  Y <- matrix(rnorm(20), 5)
  expect_error(cv_sc_weight_fw(Y, 1, TRUE, c(0.5, 0.5), 1e-3, 10), "length")
  expect_error(cv_sc_weight_fw(Y, 1, TRUE, NULL, 1e-3, 0L), "positive")
  expect_error(synthdid_estimate_fast(Y, 5, 2))
})
