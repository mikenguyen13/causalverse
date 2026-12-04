# The permutation loop no longer copies the data for the built-in estimators;
# these tests pin its results to a direct reimplementation with the same seed.

make_data <- function(n = 200) {
  set.seed(1)
  data.frame(
    y    = rnorm(n),
    tr   = rbinom(n, 1, 0.5),
    post = rbinom(n, 1, 0.5)
  )
}

reference_perms <- function(d, stat, n_perms, seed) {
  set.seed(seed)
  vapply(seq_len(n_perms), function(i) stat(sample(d$tr)), numeric(1))
}

test_that("placebo_test 'ate' permutations match a direct loop", {
  d <- make_data()
  res <- placebo_test(d, outcome = "y", treatment = "tr", n_perms = 50, seed = 9, plot = FALSE)
  ate <- function(D) mean(d$y[D == 1]) - mean(d$y[D == 0])
  expect_equal(res$observed_stat, ate(d$tr))
  expect_equal(res$perm_dist, reference_perms(d, ate, 50, 9))
  expect_equal(res$p_value, mean(abs(res$perm_dist) >= abs(res$observed_stat)))
})

test_that("placebo_test 't' and 'did' statistics match a direct loop", {
  d <- make_data()
  tstat <- function(D) {
    yt <- d$y[D == 1]; yc <- d$y[D == 0]
    (mean(yt) - mean(yc)) / sqrt(var(yt) / length(yt) + var(yc) / length(yc))
  }
  res <- placebo_test(d, "y", "tr", test_stat = "t", n_perms = 30, seed = 2, plot = FALSE)
  expect_equal(res$perm_dist, reference_perms(d, tstat, 30, 2))

  did <- function(D) {
    m <- function(a, b) mean(d$y[D == a & d$post == b])
    (m(1, 1) - m(1, 0)) - (m(0, 1) - m(0, 0))
  }
  res <- placebo_test(d, "y", "tr", estimator = "did", post_var = "post",
                      n_perms = 30, seed = 3, plot = FALSE)
  expect_equal(res$observed_stat, did(d$tr))
  expect_equal(res$perm_dist, reference_perms(d, did, 30, 3))
})

test_that("placebo_test passes permuted data to a custom estimator", {
  d <- make_data(50)
  est <- function(df, outcome, tvar) sum(df[[outcome]][df[[tvar]] == 1])
  res <- placebo_test(d, "y", "tr", estimator = est, n_perms = 20, seed = 4, plot = FALSE)
  expect_equal(res$perm_dist, reference_perms(d, function(D) sum(d$y[D == 1]), 20, 4))
})

test_that("placebo_test still rejects a bad estimator and a DiD without post_var", {
  d <- make_data(20)
  expect_error(placebo_test(d, "y", "tr", estimator = "nope", plot = FALSE), "Invalid")
  expect_error(placebo_test(d, "y", "tr", estimator = "did", plot = FALSE), "post_var")
})
