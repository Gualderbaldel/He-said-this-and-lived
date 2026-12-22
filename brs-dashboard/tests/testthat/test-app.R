test_that("the app builds and its data flow works end to end", {
  app <- source("../../app.R", local = TRUE)$value
  expect_s3_class(app, "shiny.appobj")

  tmp <- tempfile(fileext = ".rds")
  saveRDS(make_big_fake_ems(), tmp)

  testServer(app, {
    session$setInputs(call_type = "911", time_filter = "all", months = 6)
    expect_error(by_type())                         # nothing uploaded yet

    session$setInputs(file = list(name = "x.rds", datapath = tmp))
    expect_equal(nrow(master()), 600)
    n911 <- nrow(filtered_data())
    session$setInputs(call_type = "transfer")
    expect_equal(n911 + nrow(filtered_data()), 600)

    session$setInputs(time_filter = "year", year = "2024")
    expect_true(all(lubridate::year(filtered_data()$date) == 2024))
    session$setInputs(time_filter = "months", months = 3)
    expect_no_error(output$date_range)
    expect_no_error(output$view_summary)
  })
})
