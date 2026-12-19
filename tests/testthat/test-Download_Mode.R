download_mode_context <- function(provider, root, .env = parent.frame()) {
  log_path <- file.path(root, "CSV", "Exports", paste0(provider, "Log.csv"))
  dir.create(dirname(log_path), recursive = TRUE)
  writeLines(c("OriginDate,Complete", "2026-03-01,COMPLETED"), log_path)
  state <- new.env(parent = emptyenv())
  state$requests <- character()
  state$prompts <- 0L
  state$interactive <- FALSE
  state$fail_hourly <- TRUE

  local_mocked_bindings(
    check_folder_and_file_structure = function(...) TRUE,
    check_excel_file = function(...) TRUE,
    read_monitor_info_from_monitor_tracking = function(type, ...) {
      data.frame(
        DeviceID = if (type == "PurpleAir") "555001" else "D_A",
        Owner = "Owner", ShortCode = "SITE", OrgID = "ORG001"
      )
    },
    read_tracking_sheet = function(...) data.frame(`API ID` = "D_A", check.names = FALSE),
    read_reference_info_from_monitor_tracking = function(...) data.frame(DatasourceID = character()),
    get_single_sensor_data_custom = function(sensorId, gap, ...) {
      state$requests <- c(state$requests, gap)
      if (state$fail_hourly && gap == "60") stop("Simulated hourly request failure")
      data.frame(time_stamp = "2026-04-01T00:00:00Z", pm25 = 12)
    },
    clarity_get_organization_data = function(orgID, clarityKey, averageTime, ...) {
      state$requests <- c(state$requests, averageTime)
      if (state$fail_hourly && averageTime == "hour") stop("Simulated hourly request failure")
      data.frame(
        datasourceId = "D_A", sourceId = "NODE-1", startOfPeriod = "2026-04-01T00:00:00Z",
        endOfPeriod = "2026-04-02T00:00:00Z", pm25 = 12
      )
    },
    .package = "CoAirSensor", .env = .env
  )

  arguments <- list(as.Date("2026-05-02"), root, root, "synthetic-key")
  if (provider == "PurpleAir") {
    download <- save_purpleAir_to_csv
    arguments$is_testing <- TRUE
  } else {
    download <- save_clarity_to_csv
  }
  mockery::stub(download, "interactive", function() state$interactive)
  mockery::stub(download, "ask_yes_no", function(prompt) {
    state$prompts <- state$prompts + 1L
    TRUE
  })

  list(
    state = state,
    run = function(...) suppressMessages(do.call(download, c(arguments, list(...)))),
    log = function() utils::read.csv(log_path),
    files = function() list.files(file.path(root, "CSV", provider), full.names = TRUE, recursive = TRUE)
  )
}

# White-box. REQ-F03-002 expects automation to change only the decision about
# incomplete requests. The production CSV writers and completion logs are used.
test_that("TC-DL-MODE-001: both downloads use the environment mode for partial data", {
  for (provider in c("PurpleAir", "Clarity")) {
    context <- download_mode_context(provider, withr::local_tempdir())
    context$state$interactive <- TRUE
    withr::local_envvar(c(AUTOMATIC_DOWNLOAD = "AUTO_REJECT"))
    context$run()

    expect_length(context$state$requests, 2L)
    expect_identical(context$state$prompts, 0L)
    expect_length(context$files(), 0L)
    expect_identical(context$log()$OriginDate, "2026-03-01")

    context$state$interactive <- FALSE
    withr::local_envvar(c(AUTOMATIC_DOWNLOAD = "AUTO_ACCEPT"))
    context$run()

    expect_length(context$state$requests, 4L)
    expect_identical(context$state$prompts, 0L)
    files <- context$files()
    expect_length(files, 1L)
    expect_match(basename(files), "_Daily", fixed = TRUE)
    expect_equal(utils::read.csv(files)$pm25, 12)
    expect_identical(context$log(), data.frame(
      OriginDate = c("2026-03-01", "2026-04-01"), Complete = rep("COMPLETED", 2L)
    ))
    context$run()
    expect_length(context$state$requests, 4L)
  }
})

test_that("TC-DL-MODE-002: an explicit mode overrides the environment for both downloads", {
  withr::local_envvar(c(AUTOMATIC_DOWNLOAD = "AUTO_ACCEPT"))
  for (provider in c("PurpleAir", "Clarity")) {
    context <- download_mode_context(provider, withr::local_tempdir())
    context$state$interactive <- TRUE
    context$run(automatic_download = "AUTO_REJECT")
    expect_length(context$files(), 0L)
    expect_identical(context$state$prompts, 0L)
    expect_equal(nrow(context$log()), 1L)

    context$run(automatic_download = "MANUAL")
    expect_length(context$files(), 1L)
    expect_identical(context$state$prompts, 1L)
    expect_identical(tail(context$log()$Complete, 1L), "COMPLETED")
  }
})

test_that("TC-DL-MODE-003: AUTO_REJECT saves fully successful downloads", {
  withr::local_envvar(c(AUTOMATIC_DOWNLOAD = "AUTO_REJECT"))
  for (provider in c("PurpleAir", "Clarity")) {
    context <- download_mode_context(provider, withr::local_tempdir())
    context$state$fail_hourly <- FALSE
    context$run()
    expect_length(context$files(), 2L)
    expect_identical(context$state$prompts, 0L)
    expect_equal(nrow(context$log()), 2L)
  }
})

test_that("TC-DL-MODE-004: both downloads reject invalid modes before fetching", {
  withr::local_envvar(c(AUTOMATIC_DOWNLOAD = "UNKNOWN"))
  invalid_modes <- list("", "auto_accept", "MANUAL ", NA_character_, NULL, 1L, c("AUTO_ACCEPT", "MANUAL"))
  error <- "automatic_download (AUTOMATIC_DOWNLOAD) must be AUTO_ACCEPT, AUTO_REJECT, or MANUAL."
  for (provider in c("PurpleAir", "Clarity")) {
    context <- download_mode_context(provider, withr::local_tempdir())
    expect_error(context$run(), error, fixed = TRUE)
    for (mode in invalid_modes) {
      expect_error(context$run(automatic_download = mode), error, fixed = TRUE)
    }
    expect_length(context$state$requests, 0L)
    expect_length(context$files(), 0L)
    expect_equal(nrow(context$log()), 1L)
  }
})
