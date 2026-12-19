# White-box. REQ-F03-001 requires approval to save or log a failed download.
# Mock request, prompt, and export boundaries to verify the monthly decision and log.
f03_log_bytes <- function(path) {
  readBin(path, what = "raw", n = file.info(path)$size)
}

f03_context <- function(root, failed_requests = character(), interactive_run = TRUE) {
  log_path <- file.path(root, "CSV", "Exports", "PurpleAirLog.csv")
  dir.create(dirname(log_path), recursive = TRUE)
  utils::write.csv(
    data.frame(OriginDate = "2026-03-01", Complete = "COMPLETED"),
    log_path,
    row.names = FALSE
  )
  original_log <- f03_log_bytes(log_path)
  state <- new.env(parent = emptyenv())
  state$failed_requests <- failed_requests
  state$requests <- list()
  state$exports <- list()
  state$prompts <- character()

  download <- save_purpleAir_to_csv
  mockery::stub(download, "interactive", function() interactive_run)
  mockery::stub(download, "ask_yes_no", function(prompt) {
    state$prompts <- c(state$prompts, prompt)
    FALSE
  })
  mockery::stub(download, "check_folder_and_file_structure", function(...) TRUE)
  mockery::stub(download, "check_excel_file", function(...) TRUE)
  mockery::stub(download, "read_monitor_info_from_monitor_tracking", function(...) {
    tibble::tibble(
      DeviceID = c("555001", "555002"), Owner = c("Owner A", "Owner B"),
      ShortCode = c("SITE-A", "SITE-B")
    )
  })
  mockery::stub(download, "get_single_sensor_data_custom", function(sensor_id, gap, ...) {
    state$requests[[length(state$requests) + 1L]] <- list(sensor = sensor_id, gap = gap)
    if (paste(sensor_id, gap, sep = ":") %in% state$failed_requests) {
      stop("simulated API request failure")
    }
    tibble::tibble(time_stamp = "2026-04-01T00:00:00Z", sensor_index = sensor_id)
  })
  mockery::stub(download, "save_aq_to_csv", function(sensorId, tb, average, ...) {
    state$exports[[length(state$exports) + 1L]] <- list(
      sensor = sensorId, average = average, failed = is.null(tb)
    )
  })

  run <- function() {
    messages <- character()
    withCallingHandlers(
      download(
        as.Date("2026-05-02"),
        root_folder = root, records_folder = root,
        purpleair_api_key = "synthetic-test-key", is_testing = TRUE
      ),
      message = function(condition) {
        messages <<- c(messages, conditionMessage(condition))
        invokeRestart("muffleMessage")
      }
    )
    messages
  }
  list(state = state, run = run, log_path = log_path, original_log = original_log)
}

f03_expect_failure <- function(context, messages, failed_labels) {
  # Force a lazily supplied run before inspecting the log it may have changed.
  force(messages)
  # Preserve all bytes, including the already completed March entry.
  expect_identical(f03_log_bytes(context$log_path), context$original_log)
  summary <- messages[startsWith(messages, "PurpleAir download for 2026-04-01 is incomplete")]
  expect_length(summary, 1L)
  for (label in failed_labels) expect_match(summary, label, fixed = TRUE)
  expect_true(any(startsWith(messages, "No CSVs or completion entry were written")))
  expect_length(context$state$exports, 0L)
}

test_that("TC-F03-001: daily failure leaves month unlogged and reports context", {
  context <- f03_context(withr::local_tempdir(), "555002:1440")
  messages <- context$run()
  f03_expect_failure(context, messages, "555002 (daily)")
  expect_equal(length(context$state$requests), 4L)
  expect_length(context$state$prompts, 1L)
  expect_match(context$state$prompts, "mark the month complete", fixed = TRUE)
})

test_that("TC-F03-002: a non-interactive hourly failure skips writes and the prompt", {
  context <- f03_context(withr::local_tempdir(), "555001:60", interactive_run = FALSE)
  f03_expect_failure(context, context$run(), "555001 (hourly)")
  expect_equal(length(context$state$requests), 4L)
  expect_length(context$state$prompts, 0L)
})

test_that("TC-F03-003: failures in both frequencies preserve prior log", {
  context <- f03_context(withr::local_tempdir(), c("555002:1440", "555001:60"))
  f03_expect_failure(context, context$run(), c("555002 (daily)", "555001 (hourly)"))
  expect_length(context$state$prompts, 1L)
})

test_that("TC-F03-004: declining an incomplete month allows a successful retry", {
  context <- f03_context(withr::local_tempdir(), "555002:1440")
  f03_expect_failure(context, context$run(), "555002 (daily)")
  context$state$failed_requests <- character()
  messages <- context$run()

  expect_equal(length(context$state$requests), 8L)
  expect_false(any(startsWith(messages, "PurpleAir download")))
  expect_length(context$state$prompts, 1L)
  expect_length(context$state$exports, 4L)
  expect_equal(
    utils::read.csv(context$log_path, stringsAsFactors = FALSE),
    data.frame(OriginDate = c("2026-03-01", "2026-04-01"), Complete = rep("COMPLETED", 2))
  )
  completed_log <- f03_log_bytes(context$log_path)
  context$run()
  expect_equal(length(context$state$requests), 8L)
  expect_identical(f03_log_bytes(context$log_path), completed_log)
})

test_that("TC-F03-005: successful requests still record completion", {
  context <- f03_context(withr::local_tempdir())
  messages <- context$run()
  expect_equal(length(context$state$requests), 4L)
  expect_equal(length(context$state$exports), 4L)
  expect_false(any(startsWith(messages, "PurpleAir download")))
  expect_length(context$state$prompts, 0L)
  expect_equal(
    utils::read.csv(context$log_path, stringsAsFactors = FALSE),
    data.frame(OriginDate = c("2026-03-01", "2026-04-01"), Complete = rep("COMPLETED", 2))
  )
})
