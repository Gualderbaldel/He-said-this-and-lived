p <- prep_ems(make_fake_ems())

test_that("filter_call_type splits 911 from transfer", {
  expect_equal(nrow(filter_call_type(p, "911")), 3)
  expect_equal(nrow(filter_call_type(p, "transfer")), 2)
})

test_that("apply_time_filter handles each mode", {
  expect_equal(nrow(apply_time_filter(p, "all")), 5)
  expect_equal(nrow(apply_time_filter(p, "year", year = 2024)), 5)
  expect_equal(nrow(apply_time_filter(p, "year", year = 2023)), 0)

  old <- p
  old$date[1] <- as.POSIXct("2023-06-01 08:00:00", tz = "UTC")
  expect_equal(nrow(apply_time_filter(old, "months", n_months = 1)), 4)
  expect_equal(nrow(apply_time_filter(old, "months", n_months = 12)), 5)
})

test_that("helpers behave", {
  expect_equal(year_choices(p), 2024)
  expect_equal(period_label("year", year = 2024), "for 2024")
  expect_equal(period_label("months", n_months = 6), "for the Past 6 Months")
  expect_equal(pretty_label("Incident City Name (eScene.17)"), "Incident City Name")
})
