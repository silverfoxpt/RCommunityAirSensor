f20_archived_reports <- function(root, date) {
  week <- date - as.POSIXlt(date)$wday
  month <- as.Date(format(date, "%Y-%m-01"))
  csv <- file.path(root, "CSV")
  for (folder in c("Exports", "Imports", "QATimeshift", "Qualtrics/Weekly", "Qualtrics/Monthly")) {
    dir.create(file.path(csv, folder), recursive = TRUE, showWarnings = FALSE)
  }
  write <- function(data, name) utils::write.csv(data, file.path(csv, name), row.names = FALSE)
  write(
    data.frame(Role = c("Analyst", "Maintainer"), Email = c("host@example.test", "qa@example.test")),
    "Imports/MainPersonnel.csv"
  )
  write(data.frame(QuestionTag = "PATQuestion1"), "Imports/MonthlyUpdateQuestion.csv")
  write(data.frame(QuestionTag = "PAQuestion1"), "Imports/WeeklyUpdateQuestion.csv")
  write(
    data.frame(OriginDate = month, DeviceID = "123456", SiteName = "Past site", Reason = "QA", Resolved = "No"),
    "Imports/UnresolvedMonitor.csv"
  )

  for (frequency in c("Weekly", "Monthly")) {
    period <- if (frequency == "Weekly") week else month
    write(
      data.frame(
        OriginDate = period,
        Action = c("RetrieveResponse", "RetrieveQuestionDesc", "RetrieveResponse"),
        SaveData = c("superseded.csv", "questions.csv", "responses.csv")
      ),
      paste0("Exports/Qualtrics", frequency, "Log.csv")
    )
    tag <- if (frequency == "Weekly") "PAQuestion1" else "PATQuestion1"
    description <- if (frequency == "Weekly") "123456,PurpleAir,OLD" else "123456, PurpleAir, OLD, QA"
    write(
      data.frame(qname = tag, sub = description),
      file.path("Qualtrics", frequency, "questions.csv")
    )
    responses <- data.frame(RecipientEmail = "host@example.test", EndDate = date)
    responses[[tag]] <- "Archived response"
    write(responses, file.path("Qualtrics", frequency, "responses.csv"))
  }
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::addWorksheet(workbook, "SitesAndHosts")
  monitors <- data.frame(
    Label = "PA-OLD", `API ID` = "123456",
    `Dashboard/API Organization ID` = "Org", `Location Short Code` = "OLD",
    `Deployed Site Location` = "Past site", `Data Sharing Setting` = "public",
    check.names = FALSE
  )
  hosts <- data.frame(
    `Host Contact Person` = "Past Host", Email = "host@example.test",
    `Short Code` = "OLD", check.names = FALSE
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
  openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2L)
  snapshot <- file.path(csv, "QATimeshift", paste0("CAMNMonitorTracking_", month, ".xlsx"))
  openxlsx::saveWorkbook(workbook, snapshot)
  list(week = week, month = month, csv = csv, snapshot = snapshot)
}

test_that("TC-F20-004: archived Qualtrics reports use the selected period and snapshot", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = withr::local_tempdir()))
  date <- as.Date("2026-04-16")
  files <- f20_archived_reports(root, date)
  active <- file.path(files$csv, "Imports", "UnresolvedMonitor.csv")
  original <- readLines(active)
  rendered <- list()
  local_mocked_bindings(
    render_report_template = function(path, params, output_file) {
      rendered[[length(rendered) + 1L]] <<- list(path = output_file, params = params)
    },
    send_email_smtp2go_attachment = function(...) list(data = list(succeeded = 1L)),
    .package = "CoAirSensor"
  )
  qualtrics_generate_monthly_report(root, current_date = date, send_email = TRUE)
  qualtrics_generate_weekly_report(date, root, send_email = TRUE)

  expect_identical(basename(rendered[[1L]]$path), "DataQAReport - 2026-04-01.pdf")
  expect_match(rendered[[1L]]$params$subtitle, "Month of 4 - 2026", fixed = TRUE)
  expect_identical(rendered[[1L]]$params$myData$Monitors$PATQuestion1, "Archived response")
  expect_identical(basename(rendered[[2L]]$path), "WeeklyCommunitySensorReport - 2026-04-12.pdf")
  expect_identical(rendered[[2L]]$params$myData$PersonnelInfo$Name, "Past Host")
  expect_identical(rendered[[2L]]$params$myData$Responsed$PAQuestion1, "Archived response")
  expect_identical(tail(get_monthly_log(root)$OriginDate, 1L), "2026-04-01")
  expect_identical(tail(get_weekly_log(root)$OriginDate, 1L), "2026-04-12")
  expect_identical(readLines(active), original)

  unlink(files$snapshot)
  qualtrics_generate_monthly_report(root, current_date = date, send_email = TRUE)
  qualtrics_generate_weekly_report(date, root, send_email = TRUE)
  expect_length(rendered, 2L)
})

test_that("TC-F20-005: Qualtrics reports check earlier periods before rendering", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = root))
  date <- as.Date("2026-04-16")
  files <- f20_archived_reports(root, date)
  monthly <- function(...) qualtrics_generate_monthly_report(root, ...)
  weekly <- function(...) qualtrics_generate_weekly_report(upload_root_folder = root, ...)
  local_mocked_bindings(
    render_report_template = function(...) stop("Called the renderer"),
    send_email_smtp2go_attachment = function(...) stop("Called SMTP"),
    .package = "CoAirSensor"
  )
  for (report in list(monthly, weekly)) {
    expect_null(report())
    expect_error(report(current_date = date - 100), "RetrieveResponse")
    expect_error(report(current_date = Sys.Date() + 1), "future date")
  }
  unlink(file.path(files$csv, "Qualtrics", "Monthly", "questions.csv"))
  expect_error(monthly(current_date = date), "questions.csv", fixed = TRUE)
  unlink(files$snapshot)
  expect_error(weekly(current_date = date), basename(files$snapshot), fixed = TRUE)
})

test_that("TC-F20-006: offline download logs select the preceding month and prevent duplicate calls", {
  # ISSUE-07: all cases select a distinct period under a fixed UTC clock.
  now <- as.POSIXct("2026-05-02 12:00:00", tz = "UTC")
  local_mocked_bindings(.workflow_now = function() now, .package = "CoAirSensor")
  withr::local_envvar(c(CLARITYAPI = "", PURPLEAPI = ""))
  root <- withr::local_tempdir()
  dir.create(file.path(root, "CSV", "Exports"), recursive = TRUE)
  for (platform in c("Clarity", "PurpleAir")) {
    log_path <- file.path(root, "CSV", "Exports", paste0(platform, "Log.csv"))
    utils::write.csv(data.frame(
      OriginDate = c("2026-04-01", "2026-02-01", "2026-03-01"),
      Complete = c("COMPLETED", "COMPLETED", "FAILED")
    ), log_path, row.names = FALSE)
    download <- if (platform == "Clarity") save_clarity_to_csv else save_purpleAir_to_csv
    expect_null(download(root_folder = root))
    expect_null(download(as.Date("2026-03-18"), root))
    expect_error(download(as.Date("2026-04-18"), root), "API")
    expect_error(download(as.Date("2026-05-03"), root), "future date")
  }
})

test_that("TC-F20-007: report workflows reject future dates and require earlier archive data", {
  root <- withr::local_tempdir()
  future <- Sys.Date() + 40L
  expect_error(render_monthly_analysis_reports(future, root), "future date")
  expect_error(render_monthly_analysis_reports("garbled", root), "one valid date")
  expect_error(render_monthly_analysis_reports(rep(as.Date("2026-04-16"), 2), root), "one valid date")
  expect_error(render_monthly_analysis_reports("2026-04-16", root), "Clarity.2026-04-01.2026-04-30", fixed = TRUE)
  for (platform in c("Clarity", "Clarity-Reference")) {
    dir.create(file.path(root, "CSV", platform, "Clarity.2026-04-01.2026-04-30"), recursive = TRUE)
  }
  expect_error(render_monthly_analysis_reports("2026-04-16", root), "No Clarity daily or hourly archive files")
  expect_error(qualtrics_retrieve_monthly_response(current_date = future), "future date")
  expect_error(qualtrics_retrieve_weekly_response(current_date = future), "future date")
  for (platform in c("Clarity", "PurpleAir")) {
    instant <- if (platform == "Clarity") generate_clarity_instant_report else generate_purple_air_instant_report
    expect_error(instant(future), "future date")
    mockery::stub(instant, "check_folder_and_file_structure", function(...) TRUE)
    mockery::stub(instant, "check_excel_file", function(...) TRUE)
    mockery::stub(instant, "read_monitor_info_from_monitor_tracking", function(...) tibble::tibble())
    mockery::stub(instant, "clarity_get_organization_status", function(...) stop("Called live status"))
    mockery::stub(instant, "get_multi_sensors_status", function(...) stop("Called live status"))
    expect_error(
      instant(as.Date("2026-05-02"), root, root, "synthetic-key"),
      paste0(platform, " archive files for 2026-04-01")
    )
    args <- list(upload_root_folder = root, records_root_folder = root)
    args[[if (platform == "Clarity") "clarity_api_key" else "api_key"]] <- "synthetic-key"
    report_month <- as.Date(format(Sys.time(), "%Y-%m-01", tz = "Etc/GMT+5"))
    expect_error(do.call(instant, args), paste0(platform, " archive files for ", format(report_month - 1, "%Y-%m-01")))
  }
})

test_that("TC-F20-008: monthly analysis defaults to the current month in the reporting timezone", {
  root <- withr::local_tempdir()
  timezone <- "Pacific/Auckland"
  withr::local_envvar(TZ = "UTC")
  # April 30 at 12:30 UTC is already May 1 at 00:30 in Auckland.
  now <- as.POSIXct("2026-04-30 12:30:00", tz = "UTC")
  local_mocked_bindings(.workflow_now = function() now, .package = "CoAirSensor")
  month <- as.Date("2026-05-01")
  report <- render_monthly_analysis_reports
  selected <- list()
  reader <- function(start_date_of_month, ..., timezone) {
    selected[[length(selected) + 1L]] <<- list(date = start_date_of_month, timezone = timezone)
    list()
  }
  mockery::stub(report, "load_data_from_month_clarity", reader)
  mockery::stub(report, "load_data_from_month_purpleAir", reader)
  mockery::stub(report, "duplicate_data", identity)
  mockery::stub(report, "render_report_template", function(...) "synthetic.pdf")
  report(upload_root_folder = root, timezone = timezone)
  expect_identical(selected, rep(list(list(date = month, timezone = timezone)), 2L))
})
