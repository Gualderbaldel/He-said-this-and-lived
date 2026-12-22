# Smoke tests: every output renders without error on a realistic fake dataset.
big      <- prep_ems(make_big_fake_ems())
d911     <- reactive(filter_call_type(big, "911"))
period_r <- reactive("All Time")

test_that("overview renders", {
  testServer(mod_overview_server, args = list(data = d911, by_type = d911), {
    expect_no_error(output$kpis)
    expect_no_error(output$last7)
    expect_no_error(output$heatmap)
    expect_no_error(output$monthly)
  })
})

test_that("event renders for several fill variables", {
  testServer(mod_event_server, args = list(data = d911, period = period_r), {
    for (v in c(FILL_CHOICES_EVENT[1], "Type of Call (eResponse.05)", "Disposition Destination Full Address")) {
      session$setInputs(var = v, minutes = 800)
      expect_no_error(output$total)
      expect_no_error(output$dispatch)
      expect_no_error(output$ready)
    }
  })
})

test_that("destinations renders stacked and proportional", {
  testServer(mod_destinations_server, args = list(data = d911, period = period_r), {
    for (b in c("stack", "fill")) {
      session$setInputs(var = FILL_CHOICES_DEST[1], bars = b, top_n = 8)
      expect_no_error(output$address)
      expect_no_error(output$cities)
    }
  })
})

test_that("mutual aid renders", {
  testServer(mod_mutual_aid_server, args = list(data = d911, period = period_r), {
    session$setInputs(year = "2024", var = "None", max_min = 600)
    expect_no_error(output$kpis)
    expect_no_error(output$calendar)
    expect_no_error(output$weekday)
    expect_no_error(output$density)
    expect_no_error(output$duration_table)
    session$setInputs(var = "Dispatch Reason (eDispatch.01)")
    expect_no_error(output$weekday)
  })
})

test_that("statistical tests render and are sensible", {
  testServer(mod_tests_server, args = list(data = d911), {
    session$setInputs(top_n = 6)
    expect_no_error(output$summary)
    expect_no_error(output$drivers)
    expect_no_error(output$raw)
    t <- test()
    expect_gte(t$v, 0); expect_lte(t$v, 1)
    expect_gte(t$ct$p.value, 0); expect_lte(t$ct$p.value, 1)
    expect_lte(ncol(t$tbl), 7)           # 6 destinations + "Other (pooled)"
  })
})

test_that("search finds, misses, and handles repeated incident numbers", {
  testServer(mod_search_server, args = list(master = reactive(big)), {
    id <- big[[INCIDENT_COL]][1]
    session$setInputs(incident = paste0("  ", id, " "), go = 1)
    expect_gt(nrow(result()$rows), 0)
    expect_no_error(output$details)
    expect_no_error(output$units)

    session$setInputs(incident = "does-not-exist", go = 2)
    expect_equal(nrow(result()$rows), 0)
    expect_no_error(output$details)
  })
})

test_that("data quality renders", {
  testServer(mod_quality_server, args = list(master = reactive(big), data = d911), {
    expect_no_error(output$kpis)
    expect_no_error(output$missing)
    expect_no_error(output$checks)
  })
})

test_that("lump_top pools small categories and labels NAs", {
  x <- c(rep("a", 5), rep("b", 3), "c", "d", NA)
  f <- lump_top(x, n = 2)
  expect_equal(levels(f), c("a", "b", "Other"))
  expect_equal(as.character(f[length(f)]), "Other")   # NA -> Unknown -> pooled
})
