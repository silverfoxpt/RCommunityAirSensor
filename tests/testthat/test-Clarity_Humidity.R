# REQ-F06-001: Clarity's hourly raw internal humidity uses the humidity threshold.
f06_clarity_spikes <- function(values, column = "relHumidInternal1HourMean.raw", ...) {
  measurements <- data.frame(
    startOfPeriod = sprintf("2026-01-01T%02d:00:00Z", seq_along(values) - 1L)
  )
  measurements[[column]] <- values
  result <- test_sensor_malfunction_result_report_clarity(
    measurements, "startOfPeriod", column, measurements$startOfPeriod[1L],
    sprintf("2026-01-01T%02d:00:00Z", length(values)), ...
  )
  result$spikes$value
}

test_that("TC-F06-001: Clarity raw internal humidity flags only values above 101 percent by default", {
  readings <- c(99, 100, 100.5, 101, 101.1, 102, NA_real_)
  expect_identical(f06_clarity_spikes(readings), c(101.1, 102))
})

test_that("TC-F06-002: Clarity raw internal humidity honors an explicit threshold", {
  readings <- c(100.5, 101.5, 102, 102.1)
  expect_identical(f06_clarity_spikes(readings, humidity_threshold = 102), 102.1)
})

test_that("TC-F06-003: existing humidity names and unclassified fields retain their thresholds", {
  readings <- c(100, 100.5, 101, 101.1)
  expect_identical(f06_clarity_spikes(readings, "Humidity"), 101.1)
  expect_identical(f06_clarity_spikes(readings, "unclassified"), c(100.5, 101, 101.1))
})
