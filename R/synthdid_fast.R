# Fast synthetic difference-in-differences: synthdid's estimator with its
# Frank-Wolfe weight solver, and the resampling loops of its standard errors,
# run in Rust (src/rust/src/synthdid.rs).

# The same rule as synthdid's internal sparsify_function, written the same way
# so the two bodies deparse identically.
.sparsify_default <- function(v) {
  v[v <= max(v)/4] = 0
  v/sum(v)
}

.is_default_sparsify <- function(f) {
  is.function(f) && identical(deparse(body(f)), deparse(body(.sparsify_default)))
}

# Options the Rust solver reads. synthdid stores neither sparsify nor
# max.iter.pre.sparsify in an estimate's opts, so refits use the defaults,
# as synthdid's own standard errors do.
.fast_opts <- function(opts, sparsify = TRUE, max.iter.pre.sparsify = 100) {
  list(
    zeta.omega            = as.double(Re(opts$zeta.omega)),
    zeta.lambda           = as.double(Re(opts$zeta.lambda)),
    omega.intercept       = isTRUE(opts$omega.intercept),
    lambda.intercept      = isTRUE(opts$lambda.intercept),
    update.omega          = isTRUE(opts$update.omega),
    update.lambda         = isTRUE(opts$update.lambda),
    min.decrease          = as.double(opts$min.decrease),
    max.iter              = as.double(opts$max.iter),
    max.iter.pre.sparsify = as.double(max.iter.pre.sparsify),
    sparsify              = isTRUE(sparsify)
  )
}

.n_covariates <- function(X) {
  if (is.null(X) || length(dim(X)) < 3) return(if (length(dim(X)) == 2) 1L else 0L)
  dim(X)[3]
}

#' Synthetic difference-in-differences with a Rust weight solver
#'
#' A drop-in replacement for [synthdid::synthdid_estimate()] that fits the unit
#' and time weights with the same Frank-Wolfe algorithm, ported to Rust. It
#' takes the same arguments and returns the same `synthdid_estimate` object, so
#' [synthdid::synthdid_plot()], [summary()], [vcov()] and the causalverse
#' synthdid helpers all accept it. The weights and the estimate agree with
#' synthdid's up to floating-point rounding (about `1e-10` in tests).
#'
#' The Rust solver covers the case without covariates and synthdid's default
#' sparsification rule (or `sparsify = NULL`). With covariates (`X` with a
#' third dimension greater than zero) or a custom `sparsify` function, the call
#' is passed on to [synthdid::synthdid_estimate()] unchanged.
#'
#' For the standard errors, which refit the weights hundreds of times, use
#' [synthdid_vcov_fast()]: that is where most of the time goes.
#'
#' @inheritParams synthdid::synthdid_estimate
#' @param sparsify Rule applied to the weights after the first
#'   `max.iter.pre.sparsify` iterations; `NULL` for none. The default is
#'   synthdid's rule: zero the weights at or below a quarter of the largest.
#' @return An object of class `synthdid_estimate`, as from
#'   [synthdid::synthdid_estimate()].
#' @seealso [synthdid_vcov_fast()], [synthdid::synthdid_estimate()]
#' @references Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W.,
#'   & Wager, S. (2021). Synthetic difference-in-differences. *American
#'   Economic Review*, 111(12), 4088-4118.
#' @examples
#' \dontrun{
#' setup <- synthdid::panel.matrices(synthdid::california_prop99)
#' est <- synthdid_estimate_fast(setup$Y, setup$N0, setup$T0)
#' est
#' sqrt(synthdid_vcov_fast(est, method = "placebo", replications = 200))
#' }
#' @export
synthdid_estimate_fast <- function(Y, N0, T0, X = array(dim = c(dim(Y), 0)),
                                   noise.level = stats::sd(apply(Y[1:N0, 1:T0], 1, diff)),
                                   eta.omega = ((nrow(Y) - N0) * (ncol(Y) - T0))^(1/4),
                                   eta.lambda = 1e-6,
                                   zeta.omega = eta.omega * noise.level,
                                   zeta.lambda = eta.lambda * noise.level,
                                   omega.intercept = TRUE, lambda.intercept = TRUE,
                                   weights = list(omega = NULL, lambda = NULL),
                                   update.omega = is.null(weights$omega),
                                   update.lambda = is.null(weights$lambda),
                                   min.decrease = 1e-5 * noise.level,
                                   max.iter = 1e4,
                                   sparsify = .sparsify_default,
                                   max.iter.pre.sparsify = 100) {
  if (.n_covariates(X) > 0 || !(is.null(sparsify) || .is_default_sparsify(sparsify))) {
    return(synthdid::synthdid_estimate(
      Y, N0, T0, X = X, noise.level = noise.level, eta.omega = eta.omega,
      eta.lambda = eta.lambda, zeta.omega = zeta.omega, zeta.lambda = zeta.lambda,
      omega.intercept = omega.intercept, lambda.intercept = lambda.intercept,
      weights = weights, update.omega = update.omega, update.lambda = update.lambda,
      min.decrease = min.decrease, max.iter = max.iter, sparsify = sparsify,
      max.iter.pre.sparsify = max.iter.pre.sparsify
    ))
  }

  stopifnot(
    is.matrix(Y), is.numeric(Y), all(is.finite(Y)),
    nrow(Y) > N0, ncol(Y) > T0, N0 >= 1, T0 >= 1,
    is.list(weights),
    is.null(weights$lambda) || length(weights$lambda) == T0,
    is.null(weights$omega) || length(weights$omega) == N0,
    !is.null(weights$lambda) || update.lambda,
    !is.null(weights$omega) || update.omega
  )
  if (length(dim(X)) == 2) dim(X) <- c(dim(X), 1)
  storage.mode(Y) <- "double"

  opts <- list(
    zeta.omega = zeta.omega, zeta.lambda = zeta.lambda,
    omega.intercept = omega.intercept, lambda.intercept = lambda.intercept,
    update.omega = update.omega, update.lambda = update.lambda,
    min.decrease = min.decrease, max.iter = max.iter
  )
  fit <- cv_synthdid_fit(
    Y, as.integer(N0), as.integer(T0),
    .fast_opts(opts, sparsify = !is.null(sparsify), max.iter.pre.sparsify = max.iter.pre.sparsify),
    if (is.null(weights$omega)) NULL else as.double(weights$omega),
    if (is.null(weights$lambda)) NULL else as.double(weights$lambda)
  )

  # Fill the weights list in the order synthdid_estimate() does.
  weights$vals <- NULL
  weights$lambda.vals <- NULL
  weights$omega.vals <- NULL
  if (update.lambda) {
    weights$lambda <- fit$lambda
    weights$lambda.vals <- fit$lambda_vals
    weights$vals <- fit$lambda_vals
  }
  if (update.omega) {
    weights$omega <- fit$omega
    weights$omega.vals <- fit$omega_vals
    weights$vals <- fit$vals
  }

  N1 <- nrow(Y) - N0
  T1 <- ncol(Y) - T0
  estimate <- t(c(-weights$omega, rep(1 / N1, N1))) %*% Y %*% c(-weights$lambda, rep(1 / T1, T1))
  class(estimate) <- "synthdid_estimate"
  attr(estimate, "estimator") <- "synthdid_estimate"
  attr(estimate, "weights") <- weights
  attr(estimate, "setup") <- list(Y = Y, X = X, N0 = N0, T0 = T0)
  attr(estimate, "opts") <- opts
  estimate
}

#' Fast standard errors for synthetic difference-in-differences
#'
#' The variance of a `synthdid_estimate` by the placebo, bootstrap or
#' jackknife method, as [vcov()] on the estimate computes it in synthdid, with
#' every refit of the weights done in Rust. The resampled data sets are drawn
#' in R from the same random number stream synthdid uses, so with the same
#' seed the result matches `vcov(estimate, method, replications)` up to
#' floating-point rounding. Placebo and bootstrap standard errors on a panel of
#' a few hundred units typically run 20 to 50 times faster.
#'
#' Works for estimates from [synthdid::synthdid_estimate()],
#' [synthdid::sc_estimate()], [synthdid::did_estimate()] and
#' [synthdid_estimate_fast()]. Estimates with covariates fall back to synthdid's
#' own [vcov()].
#'
#' @param estimate A `synthdid_estimate` object.
#' @param method One of `"placebo"`, `"bootstrap"` or `"jackknife"`.
#' @param replications Number of placebo or bootstrap replications.
#' @param threads Number of threads for the replications. Results do not
#'   depend on it. Defaults to `getOption("causalverse.threads", 1)`.
#' @return A 1 x 1 matrix holding the variance, like synthdid's [vcov()]; take
#'   its square root for the standard error. `NA` when the method does not
#'   apply (for example the jackknife with a single treated unit).
#' @seealso [synthdid_estimate_fast()]
#' @examples
#' \dontrun{
#' setup <- synthdid::panel.matrices(synthdid::california_prop99)
#' est <- synthdid::synthdid_estimate(setup$Y, setup$N0, setup$T0)
#' set.seed(12345)
#' sqrt(synthdid_vcov_fast(est, method = "placebo", replications = 200))
#' }
#' @export
synthdid_vcov_fast <- function(estimate, method = c("placebo", "bootstrap", "jackknife"),
                               replications = 200,
                               threads = getOption("causalverse.threads", 1L)) {
  method <- match.arg(method)
  if (!inherits(estimate, "synthdid_estimate")) {
    stop("`estimate` must be a synthdid_estimate object.", call. = FALSE)
  }
  setup <- attr(estimate, "setup")
  opts <- attr(estimate, "opts")
  weights <- attr(estimate, "weights")
  if (.n_covariates(setup$X) > 0) {
    return(stats::vcov(estimate, method = method, replications = replications))
  }

  Y <- setup$Y
  storage.mode(Y) <- "double"
  N <- nrow(Y)
  N0 <- setup$N0
  T0 <- setup$T0
  run <- function(rows, n0s, omega_inits, fit_opts) {
    cv_synthdid_resample(
      Y, as.integer(T0), rows, as.integer(n0s), omega_inits,
      as.double(weights$lambda), .fast_opts(fit_opts), as.integer(threads)
    )
  }

  se <- switch(method,
    placebo = {
      N1 <- N - N0
      if (N0 <= N1) {
        stop("must have more controls than treated units to use the placebo se", call. = FALSE)
      }
      n0 <- N0 - N1
      # one sample() per replication, as synthdid's placebo_se draws them
      inds <- replicate(replications, sample(1:N0), simplify = FALSE)
      ests <- run(
        inds, rep(n0, replications),
        lapply(inds, function(ind) sum_normalize(weights$omega[ind[1:n0]])),
        opts
      )
      sqrt((replications - 1) / replications) * stats::sd(ests)
    },
    bootstrap = {
      if (N0 == N - 1) {
        NA_real_
      } else {
        # the same draws, rejections included, as synthdid's bootstrap_sample
        rows <- vector("list", replications)
        count <- 0
        while (count < replications) {
          ind <- sample(1:N, replace = TRUE)
          if (!(all(ind <= N0) || all(ind > N0))) {
            count <- count + 1
            rows[[count]] <- sort(ind)
          }
        }
        ests <- run(
          rows, vapply(rows, function(r) sum(r <= N0), numeric(1)),
          lapply(rows, function(r) sum_normalize(weights$omega[r[r <= N0]])),
          opts
        )
        sqrt((replications - 1) / replications) * stats::sd(ests)
      }
    },
    jackknife = {
      if (N0 == N - 1 || sum(weights$omega != 0) == 1) {
        NA_real_
      } else {
        jk_opts <- opts
        jk_opts$update.omega <- jk_opts$update.lambda <- FALSE
        rows <- lapply(seq_len(N), function(i) seq_len(N)[-i])
        u <- run(
          rows, vapply(rows, function(r) sum(r <= N0), numeric(1)),
          lapply(rows, function(r) sum_normalize(weights$omega[r[r <= N0]])),
          jk_opts
        )
        sqrt(((N - 1) / N) * (N - 1) * stats::var(u))
      }
    }
  )
  matrix(se^2)
}
