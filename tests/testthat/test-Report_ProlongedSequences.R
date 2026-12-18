check_provider_flat_runs <- function(hours, readings) {
  start <- as.POSIXct("2026-04-01 00:00:00", tz = "UTC")
  stamps <- start + hours * 3600
  end <- start + (max(hours) + 1) * 3600
  list(
    Clarity = test_sensor_malfunction_result_report_clarity(
      data.frame(stamp = stamps, pm2_5 = readings), "stamp", "pm2_5", start, end
    ),
    PurpleAir = test_sensor_malfunction_result_report_purpleAir(
      data.frame(stamp = as.numeric(stamps), pm2.5_atm = readings), "stamp", "pm2.5_atm",
      as.numeric(start), as.numeric(end) - 1
    )
  )
}

test_that("TC-F14-006: twelve unobserved hours cannot connect two equal readings", {
  for (reading in c(10, 0, NA_real_)) {
    for (result in check_provider_flat_runs(c(0, 13), rep(reading, 2L))) {
      expect_equal(nrow(result$prolonged_sequences), 0)
      expect_equal(nrow(result$missing_timestamps), 12)
    }
  }
})

test_that("TC-F14-007: each continuous flat run is assessed against the elapsed-hour threshold", {
  for (result in check_provider_flat_runs(c(0:13, 15:28), rep(10, 28L))) {
    runs <- result$prolonged_sequences
    expect_identical(runs$length, c(14L, 14L))
    expect_identical(runs$duration_hours, c(13, 13))
    expect_identical(format(runs$start_time, "%H:%M", tz = "UTC"), c("00:00", "15:00"))
  }
  for (result in check_provider_flat_runs(0:12, rep(10, 13L))) {
    expect_equal(nrow(result$prolonged_sequences), 0)
  }
  for (result in check_provider_flat_runs(0:13, rep(NA_real_, 14L))) {
    expect_identical(result$prolonged_sequences$duration_hours, 13)
  }
})

test_that("TEST-INR-010: the shared flat-run helper uses elapsed hours within each run", {
  start <- as.POSIXct("2026-04-01 00:00:00", tz = "UTC")
  timestamps <- start + c(0:12, 14:27) * 3600

  for (reading in c(7, 0, NA_real_)) {
    runs <- find_prolonged_hourly_runs(rep(reading, length(timestamps)), timestamps, 12)
    expect_identical(runs$length, 14L)
    expect_identical(runs$duration_hours, 13)
    expect_identical(format(runs$start_time, "%Y-%m-%d %H:%M", tz = "UTC"), "2026-04-01 14:00")
    expect_identical(format(runs$end_time, "%Y-%m-%d %H:%M", tz = "UTC"), "2026-04-02 03:00")
  }
})
