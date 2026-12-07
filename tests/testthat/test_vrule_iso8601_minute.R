require(vrule, quietly = TRUE)
require(testthat)

context("vrule_iso8601_minute")

test_that("minute-precision UTC datetimes are accepted", {
  rule = vrule_iso8601_minute$new()

  valid = c(
    "2026-12-04T08:30Z",
    "2024-02-29T23:59Z",
    "2000-01-01T00:00Z"
  )

  reports = lapply(valid, rule$validate)
  expect_true(all(vapply(reports, function(x) x$valid, logical(1))))
  expect_true(all(vapply(reports, function(x) nrow(x$report) == 0, logical(1))))
})

test_that("valid datetimes containing seconds produce warnings", {
  rule = vrule_iso8601_minute$new()

  reports = lapply(
    c("2026-12-04T08:30:00Z", "2026-12-04T08:30:59Z"),
    rule$validate
  )

  expect_true(all(vapply(reports, function(x) x$valid, logical(1))))
  expect_true(all(vapply(reports, function(x) x$report$type == "WARNING", logical(1))))
})

test_that("invalid or non-UTC datetimes produce errors", {
  rule = vrule_iso8601_minute$new()

  invalid = c(
    "2026-02-29T08:30Z",
    "2026-02-31T08:30Z",
    "2026-12-04T24:00Z",
    "2026-12-04T08:60Z",
    "2026-12-04 08:30Z",
    "2026-12-04T08:30",
    "2026-12-04T08:30+04:00",
    "04-12-2026T08:30Z"
  )

  reports = lapply(invalid, rule$validate)
  expect_true(all(vapply(reports, function(x) !x$valid, logical(1))))
  expect_true(all(vapply(reports, function(x) x$report$type == "ERROR", logical(1))))
})

test_that("missing values follow na_allowed", {
  expect_false(vrule_iso8601_minute$new()$validate(NA_character_)$valid)
  expect_true(vrule_iso8601_minute$new(na_allowed = TRUE)$validate(NA_character_)$valid)
})
