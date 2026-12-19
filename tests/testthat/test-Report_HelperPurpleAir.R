test_that("TEST-INR-012: PurpleAir QA applies the trend threshold to all readings", {
  start <- as.numeric(as.POSIXct("2026-03-01 00:00:00", tz = "UTC"))
  screen <- function(values) {
    readings <- data.frame(time_stamp = start + 0:19 * 3600, pm2.5_atm = values)
    test_sensor_malfunction_result_report_purpleAir(
      readings, "time_stamp", "pm2.5_atm", start, start + 20 * 3600 - 1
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

test_that("TEST-INR-012: PurpleAir QA reports exact missing hours and provider-unit spikes", {
  start <- as.numeric(as.POSIXct("2026-03-01 00:00:00", tz = "UTC"))
  readings <- data.frame(
    time_stamp = start + c(2, 0, 0) * 3600,
    pm2.5_atm = c(101, 100, 99), temperature = c(141, 140, 60), humidity = c(102, 101, 100)
  )
  screen <- function(data, field) {
    test_sensor_malfunction_result_report_purpleAir(data, "time_stamp", field, start, start + 4 * 3600 - 1)
  }
  stamp <- function(time) format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  pm25 <- screen(readings, "pm2.5_atm")
  expect_identical(stamp(pm25$missing_timestamps$timestamp), c("2026-03-01T01:00:00Z", "2026-03-01T03:00:00Z"))
  expect_identical(stamp(pm25$duplicate_timestamps$timestamp), "2026-03-01T00:00:00Z")
  expect_identical(pm25$spikes$value, 101)
  expect_identical(stamp(pm25$spikes$timestamp), "2026-03-01T02:00:00Z")
  expect_identical(screen(readings, "temperature")$spikes$value, 141)
  expect_identical(screen(readings, "humidity")$spikes$value, 102)

  expect_warning(missing_time <- screen(readings["pm2.5_atm"], "pm2.5_atm"), "Timestamp column time_stamp not found")
  expect_identical(missing_time$error, "Timestamp column missing")
  expect_warning(missing_value <- screen(readings["time_stamp"], "pm2.5_atm"), "Value column .* not found")
  expect_identical(missing_value$error, "Value column missing")
})

test_that("TEST-INR-012: PurpleAir timestamp coverage ignores a duplicate of another day", {
  readings <- data.frame(time_stamp = c("2026-03-03 00:00:00", "2026-03-01 00:00:00", "2026-03-01 00:00:00"))
  coverage <- function(data, count = FALSE) {
    test_full_timestamp_range_report_purpleAir(data, "time_stamp", "2026-03-01", "2026-03-03", "1 day", returnDiff = count)
  }

  expect_false(coverage(readings))
  expect_equal(coverage(readings, count = TRUE), 1)
  readings$time_stamp[3L] <- "2026-03-02 00:00:00"
  expect_true(coverage(readings))
  expect_equal(coverage(readings, count = TRUE), 0)
})

test_that("TEST-INR-012: PurpleAir checks each supplied header and the selected sensor archive", {
  headers <- c("sensor_index", "time_stamp", "pm2.5_atm")
  start <- "2026-03-01T00:00:00Z"
  readings <- data.frame(sensor_index = 12345, time_stamp = start, pm2.5_atm = 0)

  expect_true(test_full_headers_report_purpleAir(readings[rev(headers)], headers))
  for (header in headers) {
    expect_false(test_full_headers_report_purpleAir(readings[setdiff(headers, header)], headers), info = header)
  }

  other <- data.frame(sensor_index = 123456, time_stamp = start, pm2.5_atm = NA_real_)
  archive <- list("123456" = other, "12345" = readings)
  expect_identical(check_missing_data_report_purpleAir("12345", "pm2.5_atm", archive, 1L, start), "Full")
  expect_identical(check_missing_data_report_purpleAir("123456", "pm2.5_atm", archive, 1L, start), "Miss: 100.00 %")
  expect_identical(check_missing_data_report_purpleAir("1234", "pm2.5_atm", archive, 1L, start), "Null")
})
