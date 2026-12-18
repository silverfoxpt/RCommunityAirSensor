test_that("TEST-INR-011: Clarity QA applies the trend threshold to all readings", {
  start <- as.POSIXct("2026-03-01 00:00:00", tz = "UTC")
  screen <- function(values) {
    readings <- data.frame(startOfPeriod = start + 0:19 * 3600, pm2_5ConcMass1HourMean.value = values)
    test_sensor_malfunction_result_report_clarity(
      readings, "startOfPeriod", "pm2_5ConcMass1HourMean.value", start, start + 20 * 3600
    )
  }

  increasing <- screen(1:20)
  expect_true(increasing$trends_flag)
  expect_identical(increasing$trends_type, "Increasing trend")
  decreasing <- screen(20:1)
  expect_true(decreasing$trends_flag)
  expect_identical(decreasing$trends_type, "Decreasing trend")
  expect_false(screen(c(1:19, 19L))$trends_flag)
  expect_false(screen(replace(1:20, 10L, NA_integer_))$trends_flag)
})

test_that("TEST-INR-011: Clarity QA reports exact missing and duplicate hours", {
  readings <- data.frame(
    startOfPeriod = c("2026-03-01T02:00:00Z", "2026-03-01T00:00:00Z", "2026-02-28T19:00:00-05:00"),
    pm2_5ConcMass1HourMean.value = c(101, 100, 100)
  )
  start <- "2026-03-01T00:00:00Z"
  end <- "2026-03-01T04:00:00Z"
  field <- "pm2_5ConcMass1HourMean.value"
  screen <- function(data) {
    test_sensor_malfunction_result_report_clarity(data, "startOfPeriod", field, start, end)
  }
  stamp <- function(time) format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  result <- screen(readings)
  expect_identical(stamp(result$missing_timestamps$timestamp), c("2026-03-01T01:00:00Z", "2026-03-01T03:00:00Z"))
  expect_identical(stamp(result$duplicate_timestamps$timestamp), "2026-03-01T00:00:00Z")
  expect_identical(result$spikes$value, 101)
  expect_identical(stamp(result$spikes$timestamp), "2026-03-01T02:00:00Z")

  expect_warning(missing_time <- screen(readings[field]), "Timestamp column startOfPeriod not found")
  expect_identical(missing_time$error, "Timestamp column missing")
  expect_warning(missing_value <- screen(readings["startOfPeriod"]), "Value column .* not found")
  expect_identical(missing_value$error, "Value column missing")
})

test_that("TEST-INR-011: Clarity checks each supplied header and the selected sensor archive", {
  headers <- c("datasourceId", "startOfPeriod", "pm2_5ConcMass1HourMean.raw")
  start <- "2026-03-01T00:00:00Z"
  readings <- data.frame(datasourceId = "TEST1", startOfPeriod = start, pm2_5ConcMass1HourMean.raw = 0)

  expect_true(test_full_headers_report_clarity(readings[rev(headers)], headers))
  for (header in headers) {
    expect_false(test_full_headers_report_clarity(readings[setdiff(headers, header)], headers), info = header)
  }

  other <- data.frame(datasourceId = "TEST2", startOfPeriod = start, pm2_5ConcMass1HourMean.raw = NA_real_)
  archive <- list(TEST2 = other, TEST1 = readings)
  field <- "pm2_5ConcMass1HourMean.raw"
  expect_identical(check_missing_data_report_clarity("TEST1", field, archive, 1L, start), "Full")
  expect_identical(check_missing_data_report_clarity("TEST2", field, archive, 1L, start), "Miss: 100.00 %")
  expect_identical(check_missing_data_report_clarity("TEST", field, archive, 1L, start), "Null")
})
