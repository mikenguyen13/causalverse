//! Rust routines behind causalverse's fast synthdid functions. The solver
//! itself lives in `synthdid.rs`, free of R types so `cargo test` can check it;
//! this file only converts between R objects and Rust values.

use extendr_api::prelude::*;

type Result<T> = std::result::Result<T, Error>;

pub mod synthdid;
use synthdid::{Draw, FitOpts, Mat};

fn to_mat(y: &RMatrix<f64>) -> Mat {
    Mat::new(y.data().to_vec(), y.nrows(), y.ncols())
}

fn err(msg: impl Into<String>) -> Error {
    Error::Other(msg.into())
}

fn opt_vec(x: &Robj, what: &str) -> Result<Option<Vec<f64>>> {
    if x.is_null() {
        return Ok(None);
    }
    x.as_real_slice()
        .map(|s| Some(s.to_vec()))
        .ok_or_else(|| err(format!("`{what}` must be a numeric vector or NULL")))
}

/// R vector with NA where the Rust side has NaN.
fn with_na(v: &[f64]) -> Robj {
    let out: Vec<f64> = v.iter().map(|&x| if x.is_nan() { <f64 as CanBeNA>::na() } else { x }).collect();
    out.into_robj()
}

fn opt_with_na(v: &Option<Vec<f64>>) -> Robj {
    match v {
        Some(v) => with_na(v),
        None => ().into_robj(),
    }
}

/// Solver options, passed from R as one named list so the signatures stay short.
fn fit_opts(opts: &List) -> Result<FitOpts> {
    let get = |k: &str| opts.iter().find(|(n, _)| *n == k).map(|(_, v)| v);
    let num = |k: &str| -> Result<f64> {
        get(k).and_then(|v| v.as_real()).ok_or_else(|| err(format!("option `{k}` must be a number")))
    };
    let flag = |k: &str| -> Result<bool> {
        get(k).and_then(|v| v.as_bool()).ok_or_else(|| err(format!("option `{k}` must be TRUE or FALSE")))
    };
    let count = |k: &str| -> Result<usize> {
        let v = num(k)?;
        if v >= 1.0 && v.is_finite() {
            Ok(v as usize)
        } else {
            Err(err(format!("option `{k}` must be a positive count")))
        }
    };
    Ok(FitOpts {
        zeta_omega: num("zeta.omega")?,
        zeta_lambda: num("zeta.lambda")?,
        omega_intercept: flag("omega.intercept")?,
        lambda_intercept: flag("lambda.intercept")?,
        update_omega: flag("update.omega")?,
        update_lambda: flag("update.lambda")?,
        min_decrease: num("min.decrease")?,
        max_iter: count("max.iter")?,
        max_iter_pre_sparsify: count("max.iter.pre.sparsify")?,
        sparsify: flag("sparsify")?,
    })
}

/// Fit synthdid weights and the estimate (no covariates).
/// @noRd
#[extendr]
fn cv_synthdid_fit(y: RMatrix<f64>, n0: i32, t0: i32, opts: List, omega_init: Robj, lambda_init: Robj) -> Result<List> {
    let o = fit_opts(&opts)?;
    if n0 < 1 || t0 < 1 || n0 as usize >= y.nrows() || t0 as usize >= y.ncols() {
        return Err(err("need 0 < N0 < nrow(Y) and 0 < T0 < ncol(Y)"));
    }
    let (n0, t0) = (n0 as usize, t0 as usize);
    let omega_init = opt_vec(&omega_init, "omega")?;
    let lambda_init = opt_vec(&lambda_init, "lambda")?;
    if (omega_init.is_none() && !o.update_omega) || (lambda_init.is_none() && !o.update_lambda) {
        return Err(err("weights that are not updated must be supplied"));
    }
    if omega_init.as_ref().is_some_and(|w| w.len() != n0) || lambda_init.as_ref().is_some_and(|w| w.len() != t0) {
        return Err(err("starting weights must have length N0 (omega) and T0 (lambda)"));
    }
    let f = synthdid::synthdid_fit(&to_mat(&y), n0, t0, &o, omega_init.as_deref(), lambda_init.as_deref());
    Ok(list!(
        omega = f.omega,
        lambda = f.lambda,
        vals = opt_with_na(&f.vals),
        lambda_vals = opt_with_na(&f.lambda_vals),
        omega_vals = opt_with_na(&f.omega_vals),
        estimate = f.estimate
    ))
}

/// Estimates on many resampled panels. `rows` is a list of 1-based row
/// indices into `y`, `n0s` the number of controls among them, and
/// `omega_inits` the starting control weights of each draw.
/// @noRd
#[extendr]
#[allow(clippy::too_many_arguments)]
fn cv_synthdid_resample(
    y: RMatrix<f64>,
    t0: i32,
    rows: List,
    n0s: &[i32],
    omega_inits: List,
    lambda_init: &[f64],
    opts: List,
    threads: i32,
) -> Result<Vec<f64>> {
    let o = fit_opts(&opts)?;
    let nrow = y.nrows();
    if rows.len() != n0s.len() || rows.len() != omega_inits.len() {
        return Err(err("`rows`, `n0s` and `omega_inits` must have the same length"));
    }
    if t0 < 1 || t0 as usize >= y.ncols() || lambda_init.len() != t0 as usize {
        return Err(err("need 0 < T0 < ncol(Y) and T0 starting time weights"));
    }
    let mut draws = Vec::with_capacity(rows.len());
    for ((r, &n0), w) in rows.values().zip(n0s).zip(omega_inits.values()) {
        let idx = r.as_integer_slice().ok_or_else(|| err("each element of `rows` must be an integer vector"))?;
        let rows: Vec<usize> = idx
            .iter()
            .map(|&i| {
                if i >= 1 && (i as usize) <= nrow {
                    Ok(i as usize - 1)
                } else {
                    Err(err(format!("row index {i} is out of range")))
                }
            })
            .collect::<Result<_>>()?;
        let omega_init = w.as_real_slice().ok_or_else(|| err("each element of `omega_inits` must be numeric"))?.to_vec();
        if n0 < 1 || n0 as usize >= rows.len() || omega_init.len() != n0 as usize {
            return Err(err("each draw needs 0 < n0 < length(rows) and n0 starting weights"));
        }
        draws.push(Draw { rows, n0: n0 as usize, omega_init });
    }
    Ok(synthdid::resample_estimates(&to_mat(&y), t0 as usize, &draws, lambda_init, &o, threads.max(1) as usize))
}

/// One Frank-Wolfe solve, `synthdid:::sc.weight.fw`.
/// @noRd
#[extendr]
fn cv_sc_weight_fw(y: RMatrix<f64>, zeta: f64, intercept: bool, lambda: Robj, min_decrease: f64, max_iter: i32) -> Result<List> {
    if y.ncols() < 2 || y.nrows() < 1 || max_iter < 1 {
        return Err(err("need at least one row, two columns and a positive iteration cap"));
    }
    let init = opt_vec(&lambda, "lambda")?;
    if init.as_ref().is_some_and(|l| l.len() != y.ncols() - 1) {
        return Err(err("`lambda` must have length ncol(Y) - 1"));
    }
    let r = synthdid::sc_weight_fw(&to_mat(&y), zeta, intercept, init.as_deref(), min_decrease, max_iter as usize);
    Ok(list!(lambda = r.lambda, vals = with_na(&synthdid::pad(&r.vals, max_iter as usize))))
}

extendr_module! {
    mod causalverse;
    fn cv_synthdid_fit;
    fn cv_synthdid_resample;
    fn cv_sc_weight_fw;
}
