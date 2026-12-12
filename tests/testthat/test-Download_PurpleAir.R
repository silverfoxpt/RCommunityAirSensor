expect_purpleair_replay_csv <- function(folder, sensor_id, average, frequency) {
  prefix <- paste0("20260401-20260430_PA_", sensor_id, "-")
  files <- list.files(folder, pattern = paste0("_", frequency, "_PM25-atm-alt-T-H\\.csv$"))
  filename <- files[startsWith(files, prefix)]
  expect_length(filename, 1L)
  actual <- utils::read.csv(file.path(folder, filename), check.names = FALSE)

  history_file <- if (average == 60L) "history-a84f6d.json" else "history-349c32.json"
  fixture <- jsonlite::fromJSON(testthat::test_path(
    "fixtures", "api.purpleair.com", "v1", "sensors", sensor_id, history_file
  ))
  expect_equal(fixture$average, average)
  if (sensor_id == "150464") {
    expect_length(fixture$data, 0L)
    expect_identical(actual, data.frame(x = "Error: Empty data! Please recheck!"))
    return(invisible(NULL))
  }

  expected <- stats::setNames(as.data.frame(fixture$data), fixture$fields)
  # The fixture timestamps are already UTC ISO strings.
  measurements <- setdiff(fixture$fields, "time_stamp")
  expected[measurements] <- lapply(expected[measurements], as.numeric)
  expected$sensor_index <- sensor_id
  actual$sensor_index <- as.character(actual$sensor_index)
  expected <- expected[order(expected$time_stamp, decreasing = TRUE), ]
  row.names(expected) <- NULL
  expect_equal(actual, expected, info = filename)
}

test_that("TC-F03-006: PurpleAir replay preserves history rows and leaves a failed month incomplete", {
  root <- download_replay_root(withr::local_tempdir())
  withr::local_options(httptest2.mock.paths = testthat::test_path("fixtures"))
  httptest2::with_mock_api(
    save_purpleAir_to_csv(as.Date("2026-05-02"), root, root, "REDACTED_PURPLEAIR_SAMPLE_KEY",
                         is_testing = TRUE)
  )

  # ISSUE-09: compare each sensor and frequency against the recorded response.
  folder <- file.path(root, "CSV", "PurpleAir", "PurpleAir.2026-04-01.2026-04-30")
  ids <- c("101281", "150464", "220159", "225211", "225235", "225243", "225839", "225843")
  expect_length(list.files(folder, pattern = "\\.csv$"), 2L * length(ids))
  for (id in ids) {
    expect_purpleair_replay_csv(folder, id, 60L, "Hourly")
    expect_purpleair_replay_csv(folder, id, 1440L, "Daily")
  }

  log <- utils::read.csv(file.path(root, "CSV", "Exports", "PurpleAirLog.csv"))
  expect_named(log, c("OriginDate", "Complete"))
  expect_equal(nrow(log), 0L)
})

# White-box. REQ-IT-003 requires the full previous UTC month in the history query.
# February 2024 ends at the exclusive March 1 endpoint and inclusive February 29 filename date.
test_that("IT-004b: PurpleAir uses the same leap month for early and late runs", {
  history_queries <- list()
  local_mocked_bindings(
    req_perform = function(req, ...) {
      url <- httr2::url_parse(req$url)
      expect_match(url$path, "^/v1/sensors/[0-9]+/history$")
      history_queries[[length(history_queries) + 1L]] <<- url$query
      httr2::response_json(body = list(
        fields = list("time_stamp", "pm2.5_atm"), data = list(list(1706745600, 12))
      ))
    },
    .package = "httr2"
  )

  expected_window <- list(start_timestamp = "2024-02-01T00:00:00Z", end_timestamp = "2024-03-01T00:00:00Z")
  for (date in c("2024-03-02", "2024-03-31")) {
    root <- download_replay_root(withr::local_tempdir())
    history_queries <- list()
    save_purpleAir_to_csv(as.Date(date), root, root, "synthetic", is_testing = TRUE)

    windows <- lapply(history_queries, function(query) query[names(expected_window)])
    expect_identical(unique(windows), list(expected_window))
    averages <- vapply(history_queries, function(query) query$average, character(1))
    expect_identical(sort(averages), rep(c("1440", "60"), each = 8L))
    archive <- file.path(root, "CSV", "PurpleAir", "PurpleAir.2024-02-01.2024-02-29")
    files <- list.files(archive, pattern = "\\.csv$")
    expect_length(files, 16L)
    expect_true(all(startsWith(files, "20240201-20240229_PA_")))
    expect_identical(
      utils::read.csv(file.path(root, "CSV", "Exports", "PurpleAirLog.csv")),
      data.frame(OriginDate = "2024-02-01", Complete = "COMPLETED")
    )
  }
})
