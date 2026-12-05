#' Finance Event Study (Abnormal Returns) via eventstudyfin
#'
#' Runs a finance event study, abnormal returns around corporate or economic
#' events, by calling [eventstudyfin::event_study()]. All arguments are passed
#' through unchanged and the result is the \pkg{eventstudyfin} object, so its
#' `print()`, `summary()`, `tidy()`, `glance()` and `autoplot()` methods apply.
#'
#' Finance event studies live in \pkg{eventstudyfin}, which covers trading
#' calendars, expected-return models (market model, CAPM, Fama-French,
#' Carhart, GARCH, control-firm estimators), AR/CAR/BHAR, calendar-time
#' portfolios and the standard test statistics (Patell, BMP, Kolari-Pynnonen,
#' Corrado, generalized rank, ...). For the step-by-step pipeline use
#' [eventstudyfin::es_data()], [eventstudyfin::es_fit()] and
#' [eventstudyfin::es_test()] directly.
#'
#' DiD-style event studies (dynamic treatment effects in panels) stay in
#' causalverse: see [did_event_study()], [plot_event_coefs()] and
#' [stacked_did()].
#'
#' @param returns,events Returns and events data; see
#'   [eventstudyfin::event_study()].
#' @param ... Further arguments to [eventstudyfin::event_study()], e.g.
#'   `model`, `test`, `window` and the [eventstudyfin::es_data()] column and
#'   window arguments.
#'
#' @return An `event_study` object from [eventstudyfin::event_study()].
#'
#' @seealso [event_study_finance()] for the older self-contained market-model
#'   implementation kept in causalverse.
#'
#' @examplesIf requireNamespace("eventstudyfin", quietly = TRUE)
#' es <- finance_event_study(
#'   eventstudyfin::sim_returns, eventstudyfin::sim_events,
#'   market = "mkt", model = "market", test = c("t", "bmp"), quiet = TRUE
#' )
#' es$tests
#' @export
finance_event_study <- function(returns, events = NULL, ...) {
  if (!requireNamespace("eventstudyfin", quietly = TRUE)) {
    stop("Package 'eventstudyfin' is required. Install with: ",
         "pak::pkg_install('mikenguyen13/eventstudyfin') or ",
         "causalverse::install_backends('event_study')", call. = FALSE)
  }
  eventstudyfin::event_study(returns, events, ...)
}
