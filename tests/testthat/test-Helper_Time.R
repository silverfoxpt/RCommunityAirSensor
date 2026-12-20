test_that("previous_month_bounds returns UTC ISO 8601 month boundaries", {
  result <- previous_month_bounds("2025-03-15 12:34:56", tz = "UTC")

  expect_named(result, c("start", "end"))
  expect_equal(result$start, "2025-02-01T00:00:00Z")
  expect_equal(result$end, "2025-02-28T23:59:59Z")
})

test_that("previous_month_bounds supports date-only output and nextMonth", {
  result <- previous_month_bounds(
    "2025-03-15 12:34:56",
    tz = "UTC",
    date_only = TRUE,
    nextMonth = TRUE
  )

  expect_equal(result$start, "2025-02-01")
  expect_equal(result$end, "2025-03-01")
})

test_that("previous_month_bounds can return POSIXct values", {
  result <- previous_month_bounds(
    "2025-03-15 12:34:56",
    tz = "UTC",
    iso8601 = FALSE
  )

  expect_s3_class(result$start, "POSIXct")
  expect_s3_class(result$end, "POSIXct")
  expect_equal(format(result$start, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "2025-02-01T00:00:00Z")
  expect_equal(format(result$end, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "2025-02-28T23:59:59Z")
})

test_that("previous_month_bounds formats non-UTC timestamps with offsets", {
  result <- previous_month_bounds("2025-01-15 12:00:00", tz = "America/Los_Angeles")

  expect_equal(result$start, "2024-12-01T00:00:00-0800")
  expect_equal(result$end, "2024-12-31T23:59:59-0800")
})

test_that("TEST-GEN-911: month bounds use the first valid instant when midnight is skipped", {
  withr::local_envvar(TZ = "Pacific/Auckland")
  timezone <- "Asia/Kathmandu"

  # On January 1, 1986, the clock advanced from UTC+05:30 to UTC+05:45.
  december <- previous_month_bounds(as.Date("1986-01-01"), tz = timezone, nextMonth = TRUE)
  expect_identical(december$end, "1986-01-01T00:15:00+0545")
  expect_identical(
    previous_month_bounds("1986-01-01", tz = timezone)$end,
    "1985-12-31T23:59:59+0530"
  )

  january <- previous_month_bounds("1986-02-01", tz = timezone, iso8601 = FALSE, nextMonth = TRUE)
  expect_identical(format(january$start, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "1985-12-31T18:30:00Z")
  expect_identical(format(january$end, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "1986-01-31T18:15:00Z")
  expect_equal(get_last_month_hours("1986-02-01", tz = timezone), 744)
})

test_that("TEST-GEN-912: month bounds use the earlier instant when midnight repeats", {
  withr::local_envvar(TZ = "Pacific/Auckland")
  timezone <- "America/Havana"

  # November 1, 2020 began in daylight time before midnight repeated in standard time.
  october <- previous_month_bounds("2020-11-02", tz = timezone, nextMonth = TRUE)
  november <- previous_month_bounds("2020-12-02", tz = timezone, nextMonth = TRUE)
  expect_identical(october$end, "2020-11-01T00:00:00-0400")
  expect_identical(november$start, "2020-11-01T00:00:00-0400")
  expect_identical(november$end, "2020-12-01T00:00:00-0500")
  expect_equal(get_last_month_hours("2020-12-02", tz = timezone), 721)
})

test_that("format_timestamp returns UTC timestamps with a Z suffix", {
  result <- format_timestamp("2025-01-15T12:00:00Z")

  expect_equal(result, "2025-01-15T12:00:00Z")
})

# White-box. REQ-UT-002 requires preserving the UTC instant during formatting.
# The winter UTC-05 offset gives 07:00 from 12:00 UTC and detects parsing in local time.
test_that("UT-002a: format_timestamp preserves the UTC instant in New York", {
  result <- format_timestamp("2025-01-15T12:00:00Z", tz = "America/New_York")

  expect_identical(result, "2025-01-15T07:00:00-05:00")
})

test_that("convert_to_time parses timestamps into POSIXct objects", {
  result <- convert_to_time("2025-01-15 12:00:00", original_format = "%Y-%m-%d %H:%M:%S")

  expect_s3_class(result, "POSIXct")
  expect_equal(format(result, "%Y-%m-%dT%H:%M:%S", tz = "UTC"), "2025-01-15T12:00:00")
})

# White-box. REQ-UT-002 requires UTC parsing before conversion to the output zone.
# New York's repeated 01:30 has distinct offsets and represents two instants.
test_that("UT-002b: convert_to_time preserves both instants in a repeated local hour", {
  utc_times <- c("2025-11-02T05:30:00Z", "2025-11-02T06:30:00Z")
  result <- convert_to_time(utc_times, tz = "America/New_York")

  expect_s3_class(result, "POSIXct")
  expect_identical(format(result, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), utc_times)
  expect_identical(format(result, "%H:%M:%S %z"), c("01:30:00 -0400", "01:30:00 -0500"))
})

test_that("get_last_month_hours returns hours for normal and leap years", {
  expect_equal(get_last_month_hours("2025-03-15"), 672)
  expect_equal(get_last_month_hours("2024-03-15"), 696)
})
