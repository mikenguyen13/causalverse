test_that("finance_event_study() matches eventstudyfin::event_study()", {
  skip_if_not_installed("eventstudyfin")
  r <- eventstudyfin::sim_returns
  e <- eventstudyfin::sim_events

  got <- finance_event_study(r, e, market = "mkt", test = c("t", "bmp"),
                             window = c(-1, 1), quiet = TRUE)
  want <- eventstudyfin::event_study(r, e, market = "mkt", test = c("t", "bmp"),
                                     window = c(-1, 1), quiet = TRUE)

  expect_s3_class(got, "event_study")
  expect_identical(got, want)
})

test_that("finance_event_study() forwards eventstudyfin errors", {
  skip_if_not_installed("eventstudyfin")
  expect_error(
    finance_event_study(eventstudyfin::sim_returns, eventstudyfin::sim_events,
                        model = "market", quiet = TRUE),
    class = "eventstudyfin_error"
  )
})
