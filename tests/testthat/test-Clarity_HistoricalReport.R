# REQ-F07-001: use the first historical file and report download problems at retrieval.
f07_mock_report <- function(read_status, .env = parent.frame()) {
  mock_post <- function(...) list(reportId = "REPORT-A")
  local_mocked_bindings(
    clarity_post_single_device_report = mock_post,
    clarity_post_organization_report = mock_post,
    .package = "CoAirSensor", .env = .env
  )
  local_mocked_bindings(
    req_perform = function(...) read_status(),
    resp_body_json = identity,
    .package = "httr2", .env = .env
  )
}

f07_org_data <- function(...) {
  clarity_get_organization_data(
    "ORG-A", "dummy-key", "hour", "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z", ...
  )
}

f07_device_data <- function() {
  clarity_get_single_device_data(
    "SENSOR-A", "ORG-A", "dummy-key", "hour", "2026-01-01T00:00:00Z", "2026-01-02T00:00:00Z"
  )
}

test_that("TC-F07-001: one URL prints the polling guide and returns the CSV", {
  f07_mock_report(function() {
    list(reportId = "REPORT-A", reportStatus = "succeeded", urls = list("first.csv"))
  })
  fixture <- data.frame(datasourceId = "SENSOR-A", startOfPeriod = "2026-01-01T00:00:00Z")
  fetch <- function(url, report_id) {
    expect_identical(url, "first.csv")
    expect_identical(report_id, "REPORT-A")
    fixture
  }
  expect_no_warning(expect_message(
    result <- f07_org_data(fetch_csv_func = fetch),
    "https://api-docs.clarity.io/v2/measurements/report-request-poll.html", fixed = TRUE
  ))
  expect_identical(result, fixture)
})

test_that("TC-F07-002: extra URLs warn and both helpers read only the first one", {
  f07_mock_report(function() {
    list(reportId = "REPORT-A", reportStatus = "succeeded", urls = list("first.csv", "second.csv"))
  })
  files_read <- character()
  first <- data.frame(datasourceId = "SENSOR-A", startOfPeriod = "2026-01-01T00:00:00Z")
  second <- data.frame(datasourceId = "SENSOR-A", startOfPeriod = "2026-01-01T01:00:00Z")
  fetch <- function(url, report_id = NULL) {
    files_read <<- c(files_read, url)
    if (url == "first.csv") first else second
  }
  local_mocked_bindings(clarity_fetch_csv_from_url = fetch, .package = "CoAirSensor")
  for (get_data in list(function() f07_org_data(fetch_csv_func = fetch), f07_device_data)) {
    expect_warning(expect_message(result <- get_data(), "Refer to the Clarity polling guide"),
                   "REPORT-A returned 2 download URLs")
    expect_identical(result, first)
  }
  expect_identical(files_read, c("first.csv", "first.csv"))
})

test_that("TC-F07-003: failure surfaces the provider reason for both retrieval paths", {
  f07_mock_report(function() list(reportStatus = "failed", message = "Generation rejected"))
  for (get_data in list(f07_org_data, f07_device_data)) {
    expect_error(get_data(), "REPORT-A failed. Generation rejected", fixed = TRUE)
  }
})

# White-box. REQ-UT-018 requires the download boundary to reject an empty
# response or a missing ID in any row, with the report ID in the error.
test_that("UT-005b: invalid Clarity report data fails with report context", {
  f07_mock_report(function() list(reportStatus = "succeeded", urls = list("first.csv")))
  data <- data.frame(datasourceId = character())
  fetch <- function(...) data

  expect_error(suppressMessages(f07_org_data(fetch_csv_func = fetch)), "No Clarity report REPORT-A data")
  data <- data.frame(datasourceId = c("SENSOR-A", ""))
  expect_error(suppressMessages(f07_org_data(fetch_csv_func = fetch)), "Clarity report REPORT-A.*datasourceId for every row")
})

test_that("TC-F07-004: an in-progress report times out after 50 polls", {
  polls <- 0L
  f07_mock_report(function() {
    polls <<- polls + 1L
    list(reportStatus = "in-progress")
  })
  poll <- clarity_poll_report_status
  mockery::stub(poll, "Sys.sleep", function(seconds) invisible(NULL))
  expect_error(poll("REPORT-A", "dummy-key"), "REPORT-A timed out after 50 status checks")
  expect_identical(polls, 50L)
})

test_that("TC-F07-005: missing or unreadable files raise errors with report context", {
  urls <- list()
  f07_mock_report(function() list(reportId = "REPORT-A", reportStatus = "succeeded", urls = urls))
  fetch <- function(...) stop("File expired", call. = FALSE)
  expect_error(f07_org_data(fetch_csv_func = fetch), "REPORT-A has no usable download URL")
  urls <- list("first.csv")
  expect_error(suppressMessages(f07_org_data(fetch_csv_func = fetch)),
               "Could not download the CSV for Clarity report REPORT-A. File expired", fixed = TRUE)
})

test_that("TC-F07-006: malformed and failed status requests identify the retrieval stage", {
  read_status <- function() list()
  f07_mock_report(function() read_status())
  expect_error(f07_org_data(), "REPORT-A returned an invalid status")

  read_status <- function() stop("Connection refused", call. = FALSE)
  expect_error(f07_org_data(), "Could not check Clarity report REPORT-A. Connection refused",
               fixed = TRUE)

  local_mocked_bindings(clarity_post_organization_report = function(...) list(),
                        .package = "CoAirSensor")
  expect_error(f07_org_data(), "Clarity did not return a historical report ID")
})

test_that("TC-F07-007: a failed monthly run preserves its completion log and can retry", {
  local_mocked_bindings(interactive = function() FALSE, .package = "base")
  root <- withr::local_tempdir()
  log <- file.path(root, "CSV", "Exports", "ClarityLog.csv")
  dir.create(dirname(log), recursive = TRUE)
  existing_rows <- c("OriginDate,Complete", "2025-12-01,COMPLETED")
  writeLines(existing_rows, log)
  local_mocked_bindings(
    check_folder_and_file_structure = function(...) TRUE,
    check_excel_file = function(...) TRUE,
    read_monitor_info_from_monitor_tracking = function(...) {
      data.frame(DeviceID = "SENSOR-A", Owner = "Owner", ShortCode = "A", OrgID = "ORG-A")
    },
    read_tracking_sheet = function(...) data.frame(`API ID` = "SENSOR-A", check.names = FALSE),
    read_reference_info_from_monitor_tracking = function(...) data.frame(DatasourceID = character()),
    .package = "CoAirSensor"
  )
  polls <- 0L
  f07_mock_report(function() {
    polls <<- polls + 1L
    list(reportStatus = "failed", message = "Generation rejected")
  })

  for (attempt in 1:2) {
    expect_message(save_clarity_to_csv(as.Date("2026-02-02"), root, root, "dummy-key", "hour"),
                   "REPORT-A failed. Generation rejected", fixed = TRUE)
    expect_identical(readLines(log), existing_rows)
  }
  expect_identical(polls, 2L)
})
