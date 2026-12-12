write_workflow_tracking_workbook <- function(path, ids, sites, rows = seq_along(ids) + 2L) {
  monitors <- data.frame(
    Label = paste0("PA-", sites), Type = "PurpleAir", `Hardware ID` = paste0("HW-", sites),
    `API ID` = ids, `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = sites,
    `Deployed Site Location` = paste("Test site", sites), `Data Sharing Setting` = "public",
    Owner = "Test Owner", check.names = FALSE
  )
  references <- data.frame(
    `Datasource ID` = paste0("REF-", sites), `Site Name` = paste("Reference site", sites),
    `Short Code` = sites, `Collect PM2.5` = TRUE, `Collect NO2` = TRUE, check.names = FALSE
  )
  hosts <- data.frame(
    `Long Name of Location` = paste("Test site", sites), `Dashboard/Map Location Name` = sites,
    `Short Code` = sites, `Host Contact Person` = "Test Host", `Host Title` = "Host",
    Email = paste0(tolower(sites), "@example.test"), Cellphone = "000-000-0000", check.names = FALSE
  )
  workbook <- openxlsx::createWorkbook()
  sheets <- list(MonitorStatus = monitors, ReferenceSiteData = references, SitesAndHosts = hosts)
  for (sheet in names(sheets)) {
    data <- sheets[[sheet]]
    openxlsx::addWorksheet(workbook, sheet)
    openxlsx::writeData(workbook, sheet, "Tracking workbook", startRow = 1L)
    openxlsx::writeData(workbook, sheet, data[0L, ], startRow = 2L)
    for (i in seq_along(rows)) {
      openxlsx::writeData(workbook, sheet, data[i, ], startRow = rows[[i]], colNames = FALSE)
    }
  }
  openxlsx::saveWorkbook(workbook, path)
}

test_that("TC-F20-009: all workbook readers keep the last populated row after gaps", {
  root <- withr::local_tempdir()
  tracking <- file.path(root, "CAMNMonitorTracking.xlsx")
  archive <- file.path(root, "CSV", "QATimeshift")
  dir.create(archive, recursive = TRUE)
  date <- as.Date("2026-04-16")
  ids <- c("555003", "555100", "555101")
  sites <- c("SITE003", "SITE100", "SITE101")
  write_workflow_tracking_workbook(tracking, ids, sites, rows = c(3L, 100L, 101L))
  stopifnot(file.copy(tracking, file.path(archive, "CAMNMonitorTracking_2026-04-01.xlsx")))

  expect_true(check_excel_file(root))
  expect_identical(read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = root)$DeviceID, ids)
  expect_identical(read_reference_info_from_monitor_tracking(root)$DatasourceID, paste0("REF-", sites))
  expect_identical(get_monitor_sites(date, root)$DeviceID, ids)
  expect_identical(get_weekly_personnel_list(date, root)$SiteShortCode, sites)
})

test_that("TC-F20-010: tracking readers infer data types from a populated row after 1000 blanks", {
  root <- withr::local_tempdir()
  tracking <- file.path(root, "CAMNMonitorTracking.xlsx")
  archive <- file.path(root, "CSV", "QATimeshift")
  dir.create(archive, recursive = TRUE)
  date <- as.Date("2026-04-16")
  write_workflow_tracking_workbook(tracking, "555901", "SITE-TAIL", rows = 1101L)
  stopifnot(file.copy(tracking, file.path(archive, "CAMNMonitorTracking_2026-04-01.xlsx")))

  expect_identical(read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = root)$DeviceID, "555901")
  expect_identical(read_reference_info_from_monitor_tracking(root)$DatasourceID, "REF-SITE-TAIL")
  expect_identical(get_monitor_sites(date, root)$DeviceID, "555901")
  expect_identical(get_weekly_personnel_list(date, root)$SiteShortCode, "SITE-TAIL")
})

qualtrics_workflow_files <- function() {
  scope <- parent.frame()
  root <- withr::local_tempdir(.local_envir = scope)
  roots <- list(a = file.path(root, "A"), b = file.path(root, "B"), records = file.path(root, "records"))
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = roots$a, RECORDS_ROOT_FOLDER = roots$records),
                     .local_envir = scope)
  date <- Sys.Date()
  week <- date - as.POSIXlt(date)$wday
  month <- as.Date(format(date, "%Y-%m-01"))
  empty_log <- data.frame(OriginDate = character(), Action = character(), SaveData = character())
  for (site in c("a", "b")) {
    csv <- file.path(roots[[site]], "CSV")
    for (folder in c("Exports", "Imports", "QATimeshift")) {
      dir.create(file.path(csv, folder), recursive = TRUE, showWarnings = FALSE)
    }
    id <- if (site == "a") "555901" else "555902"
    write_workflow_tracking_workbook(file.path(csv, "QATimeshift", paste0("CAMNMonitorTracking_", month, ".xlsx")),
                                     id, paste0("SITE-", toupper(site)))

    for (frequency in c("Weekly", "Monthly")) {
      date_key <- if (frequency == "Weekly") week else month
      log <- if (site == "a") data.frame(OriginDate = date_key, Action = "CreateSurvey", SaveData = "SV-default") else empty_log
      utils::write.csv(log, file.path(csv, "Exports", paste0("Qualtrics", frequency, "Log.csv")), row.names = FALSE)
    }
    writeLines("OriginDate,Action", file.path(csv, "Exports", "QualtricsUpdateLog.csv"))
    utils::write.csv(data.frame(Role = "Analyst", Email = paste0("analyst-", site, "@example.test")),
                     file.path(csv, "Imports", "MainPersonnel.csv"), row.names = FALSE)
    utils::write.csv(data.frame(QuestionID = paste0("QID-", site), SensorType = "PurpleAir"),
                     file.path(csv, "Imports", "MonthlyUpdateQuestion.csv"), row.names = FALSE)
    utils::write.csv(data.frame(OriginDate = "2026-04-01", DeviceID = id, SiteName = paste("Site", site),
                                Reason = "HealthFail", Resolved = "No"),
                     file.path(csv, "Imports", "UnresolvedMonitor.csv"), row.names = FALSE)
  }
  dir.create(roots$records)
  write_workflow_tracking_workbook(file.path(roots$records, "CAMNMonitorTracking.xlsx"), "555903", "SITE-R")
  roots
}

test_that("TC-F04-009: survey creation and sending use the same selected root", {
  roots <- qualtrics_workflow_files()
  created <- 0L
  recipients <- character()
  sent <- character()
  local_mocked_bindings(
    get_survey_qsf = function(...) "fixture-qsf",
    create_survey_qsf = function(...) {
      created <<- created + 1L
      paste0("SV-created-", created)
    },
    set_qualtrics_survey_active = function(...) invisible(NULL),
    publish_survey = function(...) invisible(NULL),
    create_and_add_contact_from_personnel_list = function(key, directory, name, participants, ...) {
      recipients <<- c(recipients, participants$Email)
      "LIST-test"
    },
    distribute_qualtrics_survey = function(key, library, message, list, subject, survey, ...) {
      sent <<- c(sent, survey)
    },
    .package = "CoAirSensor"
  )
  create_args <- list(qualtrics_api_key = "dummy-key", template_id = "SV-template", upload_root_folder = roots$b)
  send_args <- list(qualtrics_api_key = "dummy-key", directory_id = "DIR-test", library_id = "LIB-test",
                    message_id = "MSG-test", upload_root_folder = roots$b)
  expect_identical(do.call(qualtrics_create_weekly_survey, create_args), "SV-created-1")
  expect_identical(do.call(qualtrics_create_monthly_survey, create_args), "SV-created-2")
  expect_null(do.call(qualtrics_create_weekly_survey, create_args))
  expect_null(do.call(qualtrics_create_monthly_survey, create_args))
  do.call(qualtrics_send_weekly_survey, send_args)
  do.call(qualtrics_send_monthly_survey, send_args)

  expect_identical(recipients, c("site-b@example.test", "analyst-b@example.test"))
  expect_identical(sent, c("SV-created-1", "SV-created-2"))
  expect_identical(get_weekly_log(roots$b)$Action, c("CreateSurvey", "SendSurvey"))
  expect_identical(get_monthly_log(roots$b)$Action, c("CreateSurvey", "SendSurvey"))
  expect_identical(get_weekly_log()$SaveData, "SV-default")
  expect_identical(get_monthly_log()$SaveData, "SV-default")
})

test_that("TC-F04-010: weekly template choices and update log share one root", {
  roots <- qualtrics_workflow_files()
  choices <- character()
  local_mocked_bindings(
    get_single_qualtrics_question = function(...) list(result = list()),
    modify_qualtrics_question = function(key, question, survey, id) {
      choices <<- c(choices, question$Choices[[1L]]$Display)
    },
    .package = "CoAirSensor"
  )
  args <- list(qualtrics_api_key = "dummy-key", survey_id = "SV-test", question_ids = "QID1", sensor_types = "PurpleAir")
  do.call(qualtrics_update_weekly_template_survey, c(args, list(log_root_folder = roots$b)))
  expect_identical(choices, "555902, PurpleAir, Test site SITE-B")
  expect_identical(get_update_log(roots$b)$Action, "UpdateWeeklyTemplate")
  expect_equal(nrow(get_update_log(roots$a)), 0L)

  do.call(qualtrics_update_weekly_template_survey, c(args, list(log_root_folder = roots$a, upload_root_folder = roots$b)))
  do.call(qualtrics_update_weekly_template_survey, args)
  expect_identical(choices, c(rep("555902, PurpleAir, Test site SITE-B", 2L), "555901, PurpleAir, Test site SITE-A"))
  expect_identical(get_update_log(roots$a)$Action, "UpdateWeeklyTemplate")
  expect_identical(get_update_log(roots$b)$Action, rep("UpdateWeeklyTemplate", 2L))
})

test_that("TC-F04-011: monthly template uses the selected snapshot, question files and log", {
  roots <- qualtrics_workflow_files()
  choices <- list()
  local_mocked_bindings(
    get_single_qualtrics_question = function(...) list(result = list()),
    modify_qualtrics_question = function(key, question, survey, id) {
      choices[[id]] <<- question$Choices[[1L]]$Display
    },
    .package = "CoAirSensor"
  )
  expect_true(qualtrics_update_monthly_template_survey("dummy-key", "SV-test", upload_root_folder = roots$b))
  expect_identical(get_monitor_sites(root_folder = roots$b)$DeviceID, "555903")
  expect_identical(get_monitor_sites(root_folder = roots$a)$DeviceID, "555901")
  expect_identical(choices, list(
    `QID-b` = "555903, PurpleAir, Test site SITE-R",
    QID66 = "2026-04-01, 555902, Site b, HealthFail",
    QID67 = "2026-04-01, 555902, Site b, HealthFail"
  ))
  expect_equal(nrow(get_update_log(roots$a)), 0L)
  expect_identical(get_update_log(roots$b)$Action, "UpdateMonthlyTemplate")
  expect_identical(Sys.getenv("UPLOAD_ROOT_FOLDER"), roots$a)
})
