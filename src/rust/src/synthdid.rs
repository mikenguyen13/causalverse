//! Rust port of the weight solver in the synthdid R package
//! (Arkhangelsky, Athey, Hirshberg, Imbens and Wager, 2021).
//!
//! Each function follows synthdid 0.0.9's R code step by step, so that for
//! the same inputs the weights, the objective values and the estimate match
//! the R implementation up to floating-point rounding. Only the case without
//! covariates is ported; the R side falls back to synthdid for covariates.
//!
//! Matrices are column-major, as R stores them.

/// A dense column-major matrix.
#[derive(Clone, Debug)]
pub struct Mat {
    pub data: Vec<f64>,
    pub nrow: usize,
    pub ncol: usize,
}

impl Mat {
    pub fn new(data: Vec<f64>, nrow: usize, ncol: usize) -> Self {
        assert_eq!(data.len(), nrow * ncol, "matrix data has the wrong length");
        Mat { data, nrow, ncol }
    }

    #[inline]
    pub fn get(&self, i: usize, j: usize) -> f64 {
        self.data[i + j * self.nrow]
    }

    #[inline]
    pub fn col(&self, j: usize) -> &[f64] {
        &self.data[j * self.nrow..(j + 1) * self.nrow]
    }

    /// The rows `rows` (0-based, in that order) of this matrix.
    pub fn select_rows(&self, rows: &[usize]) -> Mat {
        let mut data = Vec::with_capacity(rows.len() * self.ncol);
        for j in 0..self.ncol {
            let c = self.col(j);
            data.extend(rows.iter().map(|&i| c[i]));
        }
        Mat::new(data, rows.len(), self.ncol)
    }

    /// The transpose of the first `ncol` columns.
    fn transpose_first_cols(&self, ncol: usize) -> Mat {
        let mut data = Vec::with_capacity(ncol * self.nrow);
        for i in 0..self.nrow {
            for j in 0..ncol {
                data.push(self.get(i, j));
            }
        }
        // data is now column-major for the ncol x nrow transpose
        Mat::new(data, ncol, self.nrow)
    }
}

/// Result of one Frank-Wolfe solve: the weights and the objective value after
/// each iteration (only the iterations that ran; R pads the rest with NA).
#[derive(Clone, Debug)]
pub struct FwResult {
    pub lambda: Vec<f64>,
    pub vals: Vec<f64>,
}

fn mean(x: &[f64]) -> f64 {
    // Two passes like R's mean(): the second removes most rounding error.
    let n = x.len() as f64;
    let m = x.iter().sum::<f64>() / n;
    m + x.iter().map(|v| v - m).sum::<f64>() / n
}

/// `synthdid:::sc.weight.fw`: minimise
/// `zeta^2 * |lambda|^2 + |A lambda - b|^2 / N` over the simplex, where `A`
/// is the first `T0` columns of `y` and `b` the last one.
pub fn sc_weight_fw(
    y: &Mat,
    zeta: f64,
    intercept: bool,
    init: Option<&[f64]>,
    min_decrease: f64,
    max_iter: usize,
) -> FwResult {
    let n = y.nrow;
    let t0 = y.ncol - 1;

    let mut y = y.clone();
    if intercept {
        for j in 0..y.ncol {
            let m = mean(y.col(j));
            for v in &mut y.data[j * n..(j + 1) * n] {
                *v -= m;
            }
        }
    }

    let zeta2 = zeta * zeta;
    let eta = n as f64 * zeta2;
    let mut lambda: Vec<f64> = match init {
        Some(l) => l.to_vec(),
        None => vec![1.0 / t0 as f64; t0],
    };
    let b: Vec<f64> = y.col(t0).to_vec();

    let mut ax = vec![0.0; n];
    let mut resid = vec![0.0; n];
    let mut grad = vec![0.0; t0];
    let mut d_x = vec![0.0; t0];
    let mut vals: Vec<f64> = Vec::new();
    let threshold = min_decrease * min_decrease;

    let mut t = 0usize;
    while t < max_iter && (t < 2 || vals[t - 2] - vals[t - 1] > threshold) {
        t += 1;

        // --- fw.step(A, lambda, b, eta) ---
        // Ax = A %*% x
        ax.iter_mut().for_each(|v| *v = 0.0);
        for (j, &xj) in lambda.iter().enumerate() {
            if xj != 0.0 {
                for (a, c) in ax.iter_mut().zip(y.col(j)) {
                    *a += c * xj;
                }
            }
        }
        // half.grad = t(Ax - b) %*% A + eta * x
        for i in 0..n {
            resid[i] = ax[i] - b[i];
        }
        for j in 0..t0 {
            let dot: f64 = resid.iter().zip(y.col(j)).map(|(r, c)| r * c).sum();
            grad[j] = dot + eta * lambda[j];
        }
        // i = which.min(half.grad): first index of the minimum
        let mut imin = 0usize;
        for j in 1..t0 {
            if grad[j] < grad[imin] {
                imin = j;
            }
        }
        for j in 0..t0 {
            d_x[j] = -lambda[j];
        }
        d_x[imin] = 1.0 - lambda[imin];

        if d_x.iter().any(|&v| v != 0.0) {
            // d.err = A[, i] - Ax
            let ci = y.col(imin);
            let mut num = 0.0;
            let mut dx2 = 0.0;
            for j in 0..t0 {
                num -= grad[j] * d_x[j];
                dx2 += d_x[j] * d_x[j];
            }
            let mut derr2 = 0.0;
            for i in 0..n {
                let d = ci[i] - ax[i];
                resid[i] = d; // reuse as d.err
                derr2 += d * d;
            }
            let step = num / (derr2 + eta * dx2);
            let step = if step.is_nan() { step } else { step.clamp(0.0, 1.0) };
            for j in 0..t0 {
                lambda[j] += step * d_x[j];
            }
            // A %*% (x + step * d.x) = Ax + step * d.err
            for i in 0..n {
                ax[i] += step * resid[i];
            }
        }

        // err = Y %*% c(lambda, -1); vals[t] = zeta^2 |lambda|^2 + |err|^2 / N
        let err2: f64 = ax.iter().zip(&b).map(|(a, bi)| (a - bi) * (a - bi)).sum();
        let l2: f64 = lambda.iter().map(|v| v * v).sum();
        vals.push(zeta2 * l2 + err2 / n as f64);
    }

    FwResult { lambda, vals }
}

/// `synthdid:::collapsed.form`: the (N0 + 1) x (T0 + 1) matrix that averages
/// the treated rows and the post-treatment columns.
pub fn collapsed_form(y: &Mat, n0: usize, t0: usize) -> Mat {
    let (n, tt) = (y.nrow, y.ncol);
    let mut out = Mat::new(vec![0.0; (n0 + 1) * (t0 + 1)], n0 + 1, t0 + 1);
    let r = n0 + 1;
    for j in 0..t0 {
        for i in 0..n0 {
            out.data[i + j * r] = y.get(i, j);
        }
        out.data[n0 + j * r] = mean(&y.col(j)[n0..n]);
    }
    for i in 0..n0 {
        let row: Vec<f64> = (t0..tt).map(|j| y.get(i, j)).collect();
        out.data[i + t0 * r] = mean(&row);
    }
    let block: Vec<f64> = (t0..tt).flat_map(|j| y.col(j)[n0..n].to_vec()).collect();
    out.data[n0 + t0 * r] = mean(&block);
    out
}

/// `synthdid:::sparsify_function`: zero weights at or below a quarter of the
/// largest, then renormalise.
pub fn sparsify(v: &[f64]) -> Vec<f64> {
    let max = v.iter().cloned().fold(f64::NEG_INFINITY, f64::max);
    let cut: Vec<f64> = v.iter().map(|&x| if x <= max / 4.0 { 0.0 } else { x }).collect();
    let s: f64 = cut.iter().sum();
    cut.iter().map(|x| x / s).collect()
}

/// `synthdid:::sum_normalize`.
pub fn sum_normalize(x: &[f64]) -> Vec<f64> {
    let s: f64 = x.iter().sum();
    if s != 0.0 {
        x.iter().map(|v| v / s).collect()
    } else {
        vec![1.0 / x.len() as f64; x.len()]
    }
}

/// `synthdid:::pairwise.sum.decreasing` on vectors where NaN stands for NA.
pub fn pairwise_sum_decreasing(x: &[f64], y: &[f64]) -> Vec<f64> {
    let min_of = |v: &[f64]| v.iter().filter(|a| !a.is_nan()).cloned().fold(f64::INFINITY, f64::min);
    let (mx, my) = (min_of(x), min_of(y));
    x.iter()
        .zip(y)
        .map(|(&a, &b)| {
            if a.is_nan() && b.is_nan() {
                f64::NAN
            } else {
                (if a.is_nan() { mx } else { a }) + (if b.is_nan() { my } else { b })
            }
        })
        .collect()
}

/// Pads the objective values to `len` with NaN, as R's `rep(NA, max.iter)`.
pub fn pad(vals: &[f64], len: usize) -> Vec<f64> {
    let mut out = vals.to_vec();
    out.resize(len.max(vals.len()), f64::NAN);
    out
}

/// Options of `synthdid_estimate` that the solver uses.
#[derive(Clone, Debug)]
pub struct FitOpts {
    pub zeta_omega: f64,
    pub zeta_lambda: f64,
    pub omega_intercept: bool,
    pub lambda_intercept: bool,
    pub update_omega: bool,
    pub update_lambda: bool,
    pub min_decrease: f64,
    pub max_iter: usize,
    pub max_iter_pre_sparsify: usize,
    pub sparsify: bool,
}

#[derive(Clone, Debug)]
pub struct Fit {
    pub omega: Vec<f64>,
    pub lambda: Vec<f64>,
    /// Padded to the iteration cap, NaN for NA; `None` when not updated.
    pub lambda_vals: Option<Vec<f64>>,
    pub omega_vals: Option<Vec<f64>>,
    pub vals: Option<Vec<f64>>,
    pub estimate: f64,
}

fn solve(yc: &Mat, zeta: f64, intercept: bool, init: Option<&[f64]>, o: &FitOpts) -> FwResult {
    let pre_iter = if o.sparsify { o.max_iter_pre_sparsify } else { o.max_iter };
    let first = sc_weight_fw(yc, zeta, intercept, init, o.min_decrease, pre_iter);
    if o.sparsify {
        let start = sparsify(&first.lambda);
        let second = sc_weight_fw(yc, zeta, intercept, Some(&start), o.min_decrease, o.max_iter);
        FwResult { lambda: second.lambda, vals: pad(&second.vals, o.max_iter) }
    } else {
        FwResult { lambda: first.lambda, vals: pad(&first.vals, pre_iter) }
    }
}

/// `synthdid::synthdid_estimate` without covariates: fits the weights that
/// are to be updated and returns them with the estimate.
pub fn synthdid_fit(
    y: &Mat,
    n0: usize,
    t0: usize,
    o: &FitOpts,
    omega_init: Option<&[f64]>,
    lambda_init: Option<&[f64]>,
) -> Fit {
    let (n, tt) = (y.nrow, y.ncol);
    let (n1, t1) = (n - n0, tt - t0);

    let mut lambda: Option<Vec<f64>> = lambda_init.map(|v| v.to_vec());
    let mut omega: Option<Vec<f64>> = omega_init.map(|v| v.to_vec());
    let (mut lambda_vals, mut omega_vals, mut vals) = (None, None, None);

    if o.update_lambda || o.update_omega {
        let yc = collapsed_form(y, n0, t0);
        if o.update_lambda {
            // Yc[1:N0, ]
            let rows: Vec<usize> = (0..n0).collect();
            let a = yc.select_rows(&rows);
            let r = solve(&a, o.zeta_lambda, o.lambda_intercept, lambda.as_deref(), o);
            lambda = Some(r.lambda);
            vals = Some(r.vals.clone());
            lambda_vals = Some(r.vals);
        }
        if o.update_omega {
            // t(Yc[, 1:T0])
            let a = yc.transpose_first_cols(t0);
            let r = solve(&a, o.zeta_omega, o.omega_intercept, omega.as_deref(), o);
            omega = Some(r.lambda);
            vals = Some(match vals {
                None => r.vals.clone(),
                Some(v) => pairwise_sum_decreasing(&v, &r.vals),
            });
            omega_vals = Some(r.vals);
        }
    }

    let omega = omega.expect("omega must be given when it is not updated");
    let lambda = lambda.expect("lambda must be given when it is not updated");
    let estimate = did_estimate(y, n0, t0, &omega, &lambda, n1, t1);
    Fit { omega, lambda, lambda_vals, omega_vals, vals, estimate }
}

/// t(c(-omega, rep(1/N1, N1))) %*% Y %*% c(-lambda, rep(1/T1, T1))
fn did_estimate(y: &Mat, n0: usize, t0: usize, omega: &[f64], lambda: &[f64], n1: usize, t1: usize) -> f64 {
    let w = |i: usize| if i < n0 { -omega[i] } else { 1.0 / n1 as f64 };
    let v = |j: usize| if j < t0 { -lambda[j] } else { 1.0 / t1 as f64 };
    let mut total = 0.0;
    for j in 0..y.ncol {
        let c = y.col(j);
        let wy: f64 = (0..y.nrow).map(|i| w(i) * c[i]).sum();
        total += wy * v(j);
    }
    total
}

/// One resampled data set: the rows of Y to keep (0-based, in order), how
/// many of them are controls, and the starting control weights.
#[derive(Clone, Debug)]
pub struct Draw {
    pub rows: Vec<usize>,
    pub n0: usize,
    pub omega_init: Vec<f64>,
}

/// The estimate on each draw, as `synthdid_estimate(Y[rows, ], n0, T0,
/// weights = list(omega = omega_init, lambda = lambda_init), opts)` would
/// give, spread over `threads` threads.
pub fn resample_estimates(
    y: &Mat,
    t0: usize,
    draws: &[Draw],
    lambda_init: &[f64],
    o: &FitOpts,
    threads: usize,
) -> Vec<f64> {
    let one = |d: &Draw| {
        let ys = y.select_rows(&d.rows);
        synthdid_fit(&ys, d.n0, t0, o, Some(&d.omega_init), Some(lambda_init)).estimate
    };
    let threads = threads.max(1).min(draws.len().max(1));
    if threads == 1 {
        return draws.iter().map(one).collect();
    }
    let mut out = vec![0.0; draws.len()];
    let chunk = draws.len().div_ceil(threads);
    std::thread::scope(|s| {
        for (ds, os) in draws.chunks(chunk).zip(out.chunks_mut(chunk)) {
            s.spawn(move || {
                for (d, slot) in ds.iter().zip(os.iter_mut()) {
                    *slot = one(d);
                }
            });
        }
    });
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn opts() -> FitOpts {
        FitOpts {
            zeta_omega: 1.0,
            zeta_lambda: 1e-6,
            omega_intercept: true,
            lambda_intercept: true,
            update_omega: true,
            update_lambda: true,
            min_decrease: 1e-5,
            max_iter: 10_000,
            max_iter_pre_sparsify: 100,
            sparsify: true,
        }
    }

    fn panel(n: usize, t: usize) -> Mat {
        // deterministic, non-degenerate data
        let data = (0..n * t)
            .map(|k| {
                let (i, j) = ((k % n) as f64, (k / n) as f64);
                (i * 0.37).sin() + (j * 0.11).cos() + 0.01 * i * j
            })
            .collect();
        Mat::new(data, n, t)
    }

    #[test]
    fn weights_lie_on_the_simplex() {
        let y = panel(30, 20);
        let f = synthdid_fit(&y, 25, 15, &opts(), None, None);
        for w in [&f.omega, &f.lambda] {
            assert!((w.iter().sum::<f64>() - 1.0).abs() < 1e-12);
            assert!(w.iter().all(|&v| v >= 0.0));
        }
        assert_eq!(f.omega.len(), 25);
        assert_eq!(f.lambda.len(), 15);
        assert!(f.estimate.is_finite());
    }

    #[test]
    fn objective_does_not_increase() {
        let y = panel(20, 12);
        let r = sc_weight_fw(&y, 0.5, true, None, 0.0, 200);
        for w in r.vals.windows(2) {
            assert!(w[1] <= w[0] + 1e-12);
        }
    }

    #[test]
    fn threads_do_not_change_results() {
        let y = panel(40, 20);
        let fit = synthdid_fit(&y, 35, 15, &opts(), None, None);
        let draws: Vec<Draw> = (0..8)
            .map(|k| {
                let rows: Vec<usize> = (0..35).map(|i| (i + k) % 35).collect();
                let omega_init = sum_normalize(&rows[..30].iter().map(|&i| fit.omega[i]).collect::<Vec<_>>());
                Draw { rows, n0: 30, omega_init }
            })
            .collect();
        let a = resample_estimates(&y, 15, &draws, &fit.lambda, &opts(), 1);
        let b = resample_estimates(&y, 15, &draws, &fit.lambda, &opts(), 3);
        assert_eq!(a, b);
    }
}
