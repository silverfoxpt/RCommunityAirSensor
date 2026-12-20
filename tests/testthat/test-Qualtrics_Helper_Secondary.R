test_that("MQ-U04: monthly lookups use the first create ID and latest saved report files", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = file.path(root, "decoy")))
  exports <- file.path(root, "CSV", "Exports")
  output <- file.path(root, "CSV", "Qualtrics", "Monthly")
  dir.create(exports, recursive = TRUE)
  dir.create(output, recursive = TRUE)
  writeLines(c(
    "OriginDate,Action,SaveData",
    "2026-05-01,CreateSurvey,SV-MAY",
    "2026-04-01,CreateSurvey,SV-APR-FIRST",
    "2026-04-01,RetrieveResponse,apr-old.csv",
    "2026-04-01,RetrieveQuestionDesc,apr-questions-old.csv",
    "2026-04-01,CreateSurvey,SV-APR-LATER",
    "2026-04-01,RetrieveResponse,apr-latest.csv",
    "2026-05-01,RetrieveResponse,may-response.csv",
    "2026-04-01,RetrieveQuestionDesc,apr-questions.csv",
    "2026-05-01,SendReport,may-report.pdf"
  ), file.path(exports, "QualtricsMonthlyLog.csv"))
  april <- as.Date("2026-04-01")
  may <- as.Date("2026-05-01")
  log <- get_monthly_log(root)

  expect_identical(get_first_save_data_from_monthly_log(log, april, "CreateSurvey"), "SV-APR-FIRST")
  expect_null(get_first_save_data_from_monthly_log(log, april, "SendReport"))

  writeLines("RecipientEmail", file.path(output, "apr-old.csv"))
  writeLines("RecipientEmail", file.path(output, "apr-latest.csv"))
  writeLines("qname,sub", file.path(output, "apr-questions-old.csv"))
  expect_error(get_qualtrics_report_files(log, april, TRUE, "Monthly", root),
    "apr-questions.csv",
    fixed = TRUE
  )
  writeLines("qname,sub", file.path(output, "apr-questions.csv"))
  expect_identical(
    get_qualtrics_report_files(log, april, TRUE, "Monthly", root),
    c(RetrieveResponse = "apr-latest.csv", RetrieveQuestionDesc = "apr-questions.csv")
  )
  expect_null(get_qualtrics_report_files(log, may, FALSE, "Monthly", root))
})

test_that("MQ-U05: the April snapshot keeps a public monitor after blank workbook rows", {
  root <- withr::local_tempdir()
  today <- as.Date("2026-05-18")
  local_mocked_bindings(.workflow_today = function() today, .package = "CoAirSensor")
  archive <- file.path(root, "CSV", "QATimeshift")
  dir.create(archive, recursive = TRUE)
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  monitors <- data.frame(
    Label = c("PA-PRIVATE", "PA-APRIL"), Type = "PurpleAir",
    `API ID` = c("1234", "654321"), `Dashboard/API Organization ID` = "TESTORG",
    `Location Short Code` = c("PVT", "APR"),
    `Deployed Site Location` = c("Private site", "April public site"),
    `Data Sharing Setting` = c("private", "public"), check.names = FALSE
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors[0L, ], startRow = 2L)
  openxlsx::writeData(workbook, "MonitorStatus", monitors[1L, ], startRow = 3L, colNames = FALSE)
  openxlsx::writeData(workbook, "MonitorStatus", monitors[2L, ], startRow = 101L, colNames = FALSE)
  april_snapshot <- file.path(archive, "CAMNMonitorTracking_2026-04-01.xlsx")
  openxlsx::saveWorkbook(workbook, april_snapshot)
  writeLines("May decoy", file.path(archive, "CAMNMonitorTracking_2026-05-01.xlsx"))

  date <- as.Date("2026-04-18")
  expect_identical(monitor_snapshot_path(date, root), april_snapshot)
  eligible <- get_monitor_sites(date, root)
  expect_identical(eligible$DeviceID, "654321")
  expect_identical(eligible$ShortCode, "APR")
  expect_identical(eligible$SiteName, "April public site")
})

test_that("MQ-U05: monthly membership distinguishes a submitted and missing analyst response", {
  root <- withr::local_tempdir()
  imports <- file.path(root, "CSV", "Imports")
  output <- file.path(root, "CSV", "Qualtrics", "Monthly")
  dir.create(imports, recursive = TRUE)
  dir.create(output, recursive = TRUE)
  writeLines(
    c("Email,Role", "analyst@example.test,Analyst", "maintainer@example.test,Maintainer"),
    file.path(imports, "MainPersonnel.csv")
  )
  writeLines(c("RecipientEmail", "analyst@example.test"), file.path(output, "submitted.csv"))
  writeLines("RecipientEmail", file.path(output, "empty.csv"))

  expect_identical(get_responsed_analyst_list("submitted.csv", root)$Email, "analyst@example.test")
  expect_identical(get_unresponsed_analyst_list("submitted.csv", root)$Email, character())
  expect_identical(get_responsed_analyst_list("empty.csv", root)$Email, character())
  expect_identical(get_unresponsed_analyst_list("empty.csv", root)$Email, "analyst@example.test")
})

test_that("MQ-F01-U01: monthly roster rejects a second Analyst row", {
  # White-box, REQ-MQ-004. The user's one-analyst rule applies to Analyst
  # rows in MainPersonnel.csv. Other roles do not count toward the limit.
  root <- withr::local_tempdir()
  imports <- file.path(root, "CSV", "Imports")
  dir.create(imports, recursive = TRUE)
  roster <- file.path(imports, "MainPersonnel.csv")
  rows <- c("Email,Role", "alex@example.test,Analyst", "admin@example.test,Admin")

  writeLines(rows, roster)
  expect_identical(get_monthly_analysts(root)$Email, "alex@example.test")

  writeLines(c(rows, "casey@example.test,Analyst"), roster)
  expect_error(get_monthly_analysts(root), "Found 2 Analyst rows in .*MainPersonnel\\.csv")
  expect_identical(get_main_personnel_list("Admin", root)$Email, "admin@example.test")
})

test_that("MQ-F01-U02: the saved monthly response rejects a second analyst", {
  # White-box, REQ-MQ-004. The report has one answer per monitor question,
  # and the documented response interface identifies analysts by RecipientEmail.
  root <- withr::local_tempdir()
  output <- file.path(root, "CSV", "Qualtrics", "Monthly")
  dir.create(output, recursive = TRUE)
  filename <- "may-response.csv"
  path <- file.path(output, filename)
  rows <- c("RecipientEmail,PATQuestion1_1", "alex@example.test,Online")

  writeLines(rows, path)
  expect_identical(get_monthly_responses_list(filename, root)$PATQuestion1_1, "Online")

  writeLines(c(rows, "casey@example.test,Offline"), path)
  expect_error(get_monthly_responses_list(filename, root), "Found responses from 2 analysts in .*may-response\\.csv")
})

test_that("MQ-U05: an unresolved question description preserves the full issue key", {
  root <- withr::local_tempdir()
  output <- file.path(root, "CSV", "Qualtrics", "Monthly")
  dir.create(output, recursive = TRUE)
  writeLines(
    c('qname,sub', 'Unresolve_3,"2026-03-01, 654321, April public site, HealthFail"'),
    file.path(output, "questions.csv")
  )

  expect_identical(
    get_monthly_question_descriptions("questions.csv", splitLikeUnresponsed = TRUE, root_folder = root),
    tibble::tibble(
      qname = "Unresolve_3", ErrorDate = "2026-03-01", DeviceID = "654321",
      Site = "April public site", Reason = "HealthFail"
    )
  )
})
