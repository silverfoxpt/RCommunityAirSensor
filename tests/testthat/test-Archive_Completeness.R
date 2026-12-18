f14_completeness <- function(times, field, values = rep(15, length(times)), start = "2026-04-30T20:00:00Z") {
  records <- data.frame(startOfPeriod = times, time_stamp = times, pm25 = values)
  fields <- if (field == "timestamp") c("startOfPeriod", "time_stamp") else rep(field, 2L)
  c(
    Clarity = check_missing_data_report_clarity("TEST", fields[1L], list(TEST = records), 4L, start_time = start),
    PurpleAir = check_missing_data_report_purpleAir("TEST", fields[2L], list(TEST = records), 4L, start_time = start)
  )
}

f14_expected_hours <- paste0("2026-04-30T", 20:23, ":00:00Z")

test_that("TC-F14-001: synthetic edge case where a duplicate cannot replace a missing hour", {
  # The recorded ordinary-sensor responses had no duplicate times. Here 22:00 is absent,
  # and 17:00 with a UTC-04 offset is the same instant as 21:00 UTC.
  duplicated_hour <- c(f14_expected_hours[c(1L, 2L, 4L)], "2026-04-30T17:00:00-04:00")
  for (field in c("timestamp", "pm25")) {
    expect_identical(unname(f14_completeness(duplicated_hour, field)), rep("Miss: 25.00 %", 2L))
    expect_identical(unname(f14_completeness(c(duplicated_hour, duplicated_hour[2L]), field)), rep("Miss: 25.00 %", 2L))
    expect_identical(unname(f14_completeness(duplicated_hour, field, start = NULL)), rep("Miss: 25.00 %", 2L))
  }
})

test_that("TC-F14-002: archive completeness uses the expected UTC grid and month boundaries", {
  outside_grid <- c(f14_expected_hours[c(1L, 2L, 4L)], "2026-04-30T19:00:00Z",
                    "2026-05-01T00:00:00Z", "2026-04-30T22:30:00Z", "unparseable")
  for (field in c("timestamp", "pm25")) {
    expect_identical(unname(f14_completeness(outside_grid, field)), rep("Miss: 25.00 %", 2L))
    expect_identical(unname(f14_completeness(c(outside_grid, f14_expected_hours[3L]), field)), rep("Full", 2L))
  }
})

test_that("TC-F14-003: any nonmissing value covers its hour for that field", {
  times <- c(f14_expected_hours, f14_expected_hours[1L])
  expect_identical(unname(f14_completeness(times, "pm25", c(NA, 20, 21, 22, 0))), rep("Full", 2L))
  expect_identical(unname(f14_completeness(times, "pm25", c(NA, 20, 21, 22, NA))), rep("Miss: 25.00 %", 2L))
  expect_identical(unname(f14_completeness(times, "timestamp", NA_real_)), rep("Full", 2L))
})

test_that("TC-F14-004: an absent source field and an empty measured series remain distinct", {
  empty <- data.frame(startOfPeriod = character(), time_stamp = character(), pm25 = numeric())
  records_with_no_time <- data.frame(pm25 = 15)
  for (check in list(check_missing_data_report_clarity, check_missing_data_report_purpleAir)) {
    expect_identical(check("TEST", "pm25", list(TEST = empty), 4L), "Miss: 100.00 %")
    expect_identical(check("TEST", "absent", list(TEST = empty), 4L), "Null")
    expect_identical(check("TEST", "pm25", list(TEST = records_with_no_time), 4L), "Null")
    expect_identical(check("TEST", "pm25", list(), 4L), "Null")
  }
})

test_that("TEST-INR-009: archive coverage is invariant to row order and duplicate readings", {
  readings <- data.frame(
    timestamp = c(f14_expected_hours, f14_expected_hours[2L], "invalid",
                  "2026-04-30T22:30:00Z", "2026-05-01T00:00:00Z"),
    pm25 = c(12, 8, NA, 5, 8, 12, 9, 9)
  )
  coverage <- function(data) {
    check_archive_field_completeness(data, "pm25", "timestamp", 4L, f14_expected_hours[1L])
  }

  expect_identical(coverage(readings), "Miss: 25.00 %")
  expect_identical(coverage(readings[c(8L, 3L, 7L, 4L, 6L, 2L, 5L, 1L), ]), "Miss: 25.00 %")
  expect_identical(coverage(rbind(readings, readings[2L, ])), "Miss: 25.00 %")

  readings$pm25[3L] <- 0
  expect_identical(coverage(readings), "Full")

  for (invalid_count in c(0, 2.5)) {
    expect_error(
      check_archive_field_completeness(readings, "pm25", "timestamp", invalid_count, f14_expected_hours[1L]),
      "positive whole number"
    )
  }
  expect_error(
    check_archive_field_completeness(readings, "pm25", "timestamp", 4L, "2026-04-30T20:30:00Z"),
    "first expected UTC hour"
  )
})
