# Input rows are deliberately shuffled: prep_ems() must sort by time itself.
prepped <- prep_ems(make_fake_ems()[c(3, 1, 5, 2, 4), ])

test_that("validate_schema rejects bad uploads", {
  expect_error(validate_schema(select(make_fake_ems(), -ready)), "ready")
  expect_error(validate_schema(make_fake_ems()[0, ]), "no rows")
  expect_error(validate_schema(mutate(make_fake_ems(), ready = "slow")), "numeric")
  expect_error(validate_schema(mutate(make_fake_ems(), date = "not a date")), "date")
  expect_error(validate_schema("nope"), "data frame")
})

test_that("validate_schema returns missing optional columns", {
  expect_true("Patient Care Report Narrative (eNarrative.01)" %in% validate_schema(make_fake_ems()))
})

test_that("incident numbers become text, and a single Date column exists", {
  expect_type(prepped[["Dispatch Assigned Incident Number (eResponse.03)"]], "character")
  expect_s3_class(prepped$day, "Date")
})

test_that("transfers are flagged once", {
  expect_equal(by_id(prepped, "1001")$is_transfer, FALSE)
  expect_equal(by_id(prepped, "1004")$is_transfer, TRUE)
  expect_equal(sum(prepped$is_transfer), 2)
})

test_that("daily sequence counters are per call type and per day", {
  expect_equal(by_id(prepped, "1001")$calls_earlier_today, 0)
  expect_equal(by_id(prepped, "1003")$calls_earlier_today, 2)
  expect_equal(by_id(prepped, "1003")$calls_today, 3)
  expect_equal(by_id(prepped, "1005")$calls_earlier_today, 1)
  expect_equal(by_id(prepped, "1005")$calls_today, 2)
})

test_that("gap and same-unit logic works", {
  expect_equal(by_id(prepped, "1002")$gap_since_last_call, 5)
  expect_equal(by_id(prepped, "1003")$gap_since_last_call, 150)
  expect_equal(by_id(prepped, "1002")$same_unit_as_last, "NO")
  expect_equal(by_id(prepped, "1003")$same_unit_as_last, "YES")
})

test_that("911 and transfer sequences don't leak into each other", {
  # 1004 is the first transfer; the previous row overall is a 911 call
  expect_true(is.na(by_id(prepped, "1004")$gap_since_last_call))
  expect_true(is.na(by_id(prepped, "1004")$same_unit_as_last))
})

test_that("isBeforeOverlap flags the call BEFORE an overlapping one", {
  expect_equal(by_id(prepped, "1001")$isBeforeOverlap, "YES")
  expect_equal(by_id(prepped, "1002")$isBeforeOverlap, "NO")
  expect_true(is.na(by_id(prepped, "1003")$isBeforeOverlap))
  expect_equal(by_id(prepped, "1004")$isBeforeOverlap, "NO")   # next call is same unit
})

test_that("load_ems rejects unsupported file types", {
  expect_error(load_ems("whatever", "data.xlsx"), "Unsupported")
})

test_that("load_ems round-trips an .rds", {
  tmp <- tempfile(fileext = ".rds")
  saveRDS(make_fake_ems(), tmp)
  out <- load_ems(tmp, "upload.rds")
  expect_equal(nrow(out), 5)
  expect_true("missing_optional" %in% names(attributes(out)))
})
