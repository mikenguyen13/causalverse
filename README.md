# causalverse <img src="man/figures/logo.png" align="right" height="139"/>

<!-- badges: start -->

[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable) [![R-CMD-check](https://github.com/mikenguyen13/causalverse/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mikenguyen13/causalverse/actions/workflows/R-CMD-check.yaml) [![R-universe version](https://mikenguyen13.r-universe.dev/causalverse/badges/version)](https://mikenguyen13.r-universe.dev/causalverse) [![Project Status: Active -- The project is being actively developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active) [![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.8254063-blue)](https://doi.org/10.5281/zenodo.8254063)

<!-- badges: end -->

**causalverse** is the all-in-one R toolkit for causal inference — the *tidyverse* of causal analysis. Version 1.1.0 provides 80+ utility functions, 15 in-depth vignettes, and seamless integration with 100+ backend packages, covering the full pipeline from experimental design through publication-ready reporting.

<p align="center"><img src="man/figures/README-sdid-trajectory.png" alt="Synthetic difference-in-differences trajectory for California's Proposition 99: cigarette sales in California and its synthetic control, 1970 to 2000" width="720"/></p>

<p align="center"><em>Synthetic difference-in-differences estimate of California's Proposition 99, from the <a href="https://mikenguyen13.github.io/causalverse/articles/b_synthdid.html">synthetic DiD vignette</a>.</em></p>

The package covers **13 major method families**:

| Method | Key Functions | Backend Packages |
|--------|--------------|------------------|
| **Synthetic DID** | `synthdid_est()`, `synthdid_est_ate()`, `sc_gap_plot()` | synthdid |
| **Difference-in-Differences** | `did_event_study()`, `staggered_summary()`, `bacon_decomp_plot()`, `did_power_analysis()` | fixest, did, did2s, bacondecomp, HonestDiD |
| **Randomized Experiments** | `mde_calc()`, `dr_ate()`, `placebo_test()`, `attrition_analysis()`, `power_sim()` | estimatr, grf, DoubleML |
| **Regression Discontinuity** | `rd_plot()`, `rd_assumption_tests()`, `rd_bandwidth_sensitivity()` | rdrobust, rddensity, rdpower |
| **Synthetic Controls** | `panel_estimate()`, `sc_gap_plot()` | Synth, augsynth, gsynth |
| **Instrumental Variables** | `iv_diagnostic_summary()`, `iv_sensitivity()` | ivreg, ivmodel, hdm, MendelianRandomization |
| **Finance Event Studies** | `event_study_finance()`, `plot_event_coefs()` | fixest, estudy2 |
| **Matching & Weighting** | `balance_plot()`, `love_plot()`, `overlap_weights()`, `covariate_summary()` | MatchIt, cobalt, WeightIt |
| **Heterogeneous Effects** | `blp_analysis()`, `qini_curve()`, `causal_forest_summary()`, `heterogeneity_plot()` | grf, policytree |
| **Mediation Analysis** | `mediation_analysis()`, `lee_bounds()` | mediation, lavaan |
| **Moderator or Mediator?** | `role_test()`, `shift_test()`, `equivalence_shift()`, `role_bounds()` | prepost |
| **Panel Data** | `panel_diagnostics()` | plm, tseries |
| **Causal DAGs** | `dag_plot()`, `dag_adjustment_sets()`, `dag_test_implications()` | dagitty, ggdag |
| **Sensitivity & Robustness** | `multiverse_analysis()`, `spec_curve()`, `sensitivity_plot()`, `pretrend_sensitivity()` | sensemakr, EValue, HonestDiD |

## How to cite this package

You can cite this package as follows: "we utilized the causal inference methodologies from the `causalverse` R package (Nguyen 2026)". Here is the full bibliographic reference to include in your reference list:

> Nguyen, M. (2026). *causalverse: The all-in-one causal inference toolkit* (Version 1.1.0) [Computer software]. Zenodo. <https://doi.org/10.5281/zenodo.8254063>

``` bibtex
@manual{Nguyen2026causalverse,
  author    = {Nguyen, Mike},
  title     = {{causalverse: The All-in-One Causal Inference Toolkit}},
  year      = {2026},
  note      = {Version 1.1.0},
  publisher = {Zenodo},
  doi       = {10.5281/zenodo.8254063},
  url       = {https://doi.org/10.5281/zenodo.8254063}
}
```

`citation("causalverse")` prints the reference in R. When you cite a vignette, add its title and URL; each vignette ends with a "Cite this section" box.

## [Vignettes](https://mikenguyen13.github.io/causalverse/articles/)

15 comprehensive, journal-quality tutorials covering every major causal inference method:

- [0. Introduction](https://mikenguyen13.github.io/causalverse/articles/a_introduction.html) -- Package overview, function index, quick-start examples
- [1. Randomized Control Trials](https://mikenguyen13.github.io/causalverse/articles/d_rct.html) -- RCTs, adaptive experiments, SUTVA, interference
- [2. Regression Discontinuity](https://mikenguyen13.github.io/causalverse/articles/e_rd.html) -- Sharp, fuzzy, multi-cutoff, assumption tests
- [3. Synthetic DID](https://mikenguyen13.github.io/causalverse/articles/b_synthdid.html) -- SDID, staggered SDID, placebo inference
- [4. Difference-in-Differences](https://mikenguyen13.github.io/causalverse/articles/c_did.html) -- TWFE, CS DiD, stacked DiD, HonestDiD
- [5. Synthetic Controls](https://mikenguyen13.github.io/causalverse/articles/f_sc.html) -- SCM, augmented SC, penalized SC, RMSPE inference
- [6. Instrumental Variables](https://mikenguyen13.github.io/causalverse/articles/g_iv.html) -- 2SLS, Bartik, Mendelian Randomization, MTE
- [7. Finance Event Studies](https://mikenguyen13.github.io/causalverse/articles/h_event_study.html) -- Abnormal returns and CARs with `event_study_finance()`, and where to find the full toolkit in eventstudyfin
- [8. Matching Methods](https://mikenguyen13.github.io/causalverse/articles/i_matching.html) -- PSM, CEM, genetic matching, entropy balancing
- [9. Sensitivity Analysis](https://mikenguyen13.github.io/causalverse/articles/j_sensitivity.html) -- OVB, E-values, Manski bounds, spec curves
- [10. Heterogeneous Treatment Effects](https://mikenguyen13.github.io/causalverse/articles/k_hte.html) -- Causal forests, BLP, GATES, Qini, DML
- [11. Causal Mediation](https://mikenguyen13.github.io/causalverse/articles/l_mediation.html) -- ACME, ADE, SEM, moderated mediation
- [12. Panel Data Methods](https://mikenguyen13.github.io/causalverse/articles/m_panel.html) -- FE, RE, GMM, unit roots, cross-sectional dependence
- [13. Moderator, Mediator, Both, or Neither?](https://mikenguyen13.github.io/causalverse/articles/n_third_variable_roles.html) -- Randomization and equivalence tests, gated role verdicts, priming and post-treatment bounds
- [14. Formatting Tables and Figures for a Target Journal](https://mikenguyen13.github.io/causalverse/articles/o_journal_formatting.html) -- Journal-specific tables, figures and pre-submission checks for FT50 and UTD24 journals

## Installation

Install the latest build from [R-universe](https://mikenguyen13.r-universe.dev/causalverse), which serves pre-built binaries for Windows and macOS, so nothing needs compiling:

``` r
install.packages(
  "causalverse",
  repos = c("https://mikenguyen13.r-universe.dev", "https://cloud.r-project.org")
)
```

Or install the development version from [GitHub](https://github.com/mikenguyen13/causalverse) with pak:

``` r
# install.packages("pak")
pak::pkg_install("mikenguyen13/causalverse")
```

Or using devtools:

``` r
# install.packages("devtools")
devtools::install_github("mikenguyen13/causalverse")
```

To install all optional backend packages for full functionality:

``` r
library(causalverse)
install_backends()          # install everything
install_backends("did")     # install just DID packages
install_backends("rd")      # install just RD packages
```

## Use this package in your AI assistant

Ask questions about causalverse in Claude, ChatGPT, Gemini, Copilot, Cursor, or any assistant that supports MCP, with answers that cite the section. The documentation of causalverse, including its vignettes and function reference, is indexed by the [Research Methods Library](https://research-methods-mcp.vercel.app/), a Model Context Protocol (MCP) server that makes it available to AI assistants. Given a research question, an assistant connected to the server recommends candidate study designs, states their identifying assumptions, returns runnable R and Python code, and cites the sections of this package's documentation and of the author's other works on which each answer draws. Access is free and requires no account or API key.

**Endpoint:** `https://research-methods-mcp.vercel.app/mcp?src=book-causalverse`

[![Add to Cursor](https://cursor.com/deeplink/mcp-install-dark.svg)](https://cursor.com/en/install-mcp?name=research-methods&config=eyJ1cmwiOiJodHRwczovL3Jlc2VhcmNoLW1ldGhvZHMtbWNwLnZlcmNlbC5hcHAvbWNwP3NyYz1ib29rLWNhdXNhbHZlcnNlIn0%3D)
[![Install in VS Code](https://img.shields.io/badge/VS_Code-Install_server-0098FF?logo=visualstudiocode&logoColor=white)](https://insiders.vscode.dev/redirect/mcp/install?name=research-methods&config=%7B%22type%22%3A%22http%22%2C%22url%22%3A%22https%3A%2F%2Fresearch-methods-mcp.vercel.app%2Fmcp%3Fsrc%3Dbook-causalverse%22%7D)

- **Claude** (web, desktop, and mobile): Settings → Connectors → **Add custom connector**; enter the endpoint.
- **ChatGPT** (web, paid plans): Settings → Apps → Advanced: turn on developer mode, then create a connector with the endpoint and no authentication.
- **Gemini** (gemini.google.com): Settings → Connectors → Custom; enter the endpoint.
- **Le Chat, Perplexity, Copilot Studio:** add a custom MCP connector with the endpoint and no authentication.
- **Claude Code:** `claude mcp add --transport http research-methods "https://research-methods-mcp.vercel.app/mcp?src=book-causalverse"`
- **Gemini CLI:** `gemini mcp add --transport http research-methods "https://research-methods-mcp.vercel.app/mcp?src=book-causalverse"`
- **Codex:** `codex mcp add research-methods --url "https://research-methods-mcp.vercel.app/mcp?src=book-causalverse"`
- **Cursor** and **Visual Studio Code:** use the buttons above.

Windsurf, Zed, and other MCP clients are covered on the [server's setup page](https://research-methods-mcp.vercel.app/?src=book-causalverse#setup).

## Quick Examples

### Synthetic Difference-in-Differences

``` r
library(causalverse)

# Estimate treatment effect using multiple methods
setup <- synthdid::panel.matrices(synthdid::california_prop99)
estimates <- panel_estimate(setup, c("sc", "sdid", "did", "sc_ridge"))
process_panel_estimate(estimates)

# Staggered adoption with ATE
ate <- synthdid_est_ate(data = fixest::base_stagg, method = "sdid")
synthdid_plot_ate(ate)
```

### Event Study with Publication-Ready Plots

``` r
library(causalverse)

# Sun & Abraham event study
model <- feols(y ~ sunab(year_treated, year) | id + year, data = base_stagg)

# Plot with causalverse theming
plot_event_coefs(model, ref_period = -1) + ama_theme()
```

### RD Robustness Checks

``` r
library(causalverse)

# Bandwidth sensitivity analysis
rd_bandwidth_sensitivity(data = df, y = "outcome", x = "running_var", c = 0)

# Placebo cutoff tests
rd_placebo_cutoffs(data = df, y = "outcome", x = "running_var", true_cutoff = 0)

# Covariate balance at the cutoff
rd_covariate_balance(data = df, covariates = c("age", "income"), x = "running_var", c = 0)
```

### Specification Curve Analysis

``` r
library(causalverse)

# Run all specifications and visualize
results <- spec_curve(
  data = df,
  y = "outcome",
  x = "treatment",
  controls = list(c("age"), c("age", "income"), c("age", "income", "educ")),
  fixed_effects = list(NULL, "year", c("year", "state"))
)
```

### AMA-Style Publication Plots

``` r
library(causalverse)

ggplot(mtcars, aes(wt, mpg)) +
  geom_point() +
  geom_smooth(method = "lm") +
  ama_theme() +
  ama_labs(x = "Weight", y = "MPG")

# Export for journal submission
ama_export_fig(filename = "figure1", filepath = "output/")
```

### Tables and Figures Formatted for a Target Journal

`journal_style()` knows the table and figure rules of the 54 journals on the FT50 (2016 and 2026 lists) and UTD24, such as whether significance stars are allowed, what goes in parentheses, leading zeros, Roman or Arabic table numbers, where tables go, column widths, minimum resolution, grayscale printing and alt text. The same models export differently for each journal:

``` r
library(causalverse)

models <- list("(1)" = lm(mpg ~ am, mtcars), "(2)" = lm(mpg ~ am + wt, mtcars))

journal_style("smj")                      # print the rules
export_tab(models, "table1", "output/", journal = "smj",   # no stars, TABLE 1, Word + LaTeX
           title = "Transmission and Fuel Economy")
export_tab(models, "table1", "output/", journal = "jf")    # stars, Table I, max 8 columns

p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) + geom_point() +
  labs(title = "Heavier Cars Use More Fuel") +
  scale_colour_journal("jm") + theme_journal("jm")         # grayscale-safe, Arial
journal_check(p, "jm")                                     # lint before submitting
export_fig(p, "figure1", "output/", journal = "jm", stage = "final")
```

A monthly GitHub Action (`.github/workflows/journal-guidelines.yaml`) re-reads every guideline page behind these rules (`journal_sources()`) and opens a pull request when one changes.

