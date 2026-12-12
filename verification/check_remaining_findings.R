# Reproduce the remaining F-20, F-04B and F-14 examples with scratch files.
# Usage: Rscript --vanilla verification/check_remaining_findings.R <source-root>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1L]]))
source_root <- normalizePath(args[[1L]], winslash = "/")
cat("Runtime:", R.version.string, "\n")
cat("Source:", source_root, "\n")

workflow <- new.env()
workflow$`%>%` <- magrittr::`%>%`
for (file in c(
  "setupFolderStructure.R", "Helper_Time.R", "Helper_File.R",
  "Qualtrics_Helper_Secondary.R", "Report_HelperCompleteness.R",
  "Report_HelperClarity.R", "Report_HelperPurpleAir.R"
)) {
  sys.source(file.path(source_root, "R", file), envir = workflow)
}

write_tracking_workbook <- function(path, ids, sites) {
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
    Email = paste0(sites, "@example.test"), Cellphone = "000-000-0000", check.names = FALSE
  )
  workbook <- openxlsx::createWorkbook()
  sheets <- list(MonitorStatus = monitors, ReferenceSiteData = references, SitesAndHosts = hosts)
  for (sheet in names(sheets)) {
    openxlsx::addWorksheet(workbook, sheet)
    openxlsx::writeData(workbook, sheet, sheets[[sheet]], startRow = 2L)
  }
  openxlsx::saveWorkbook(workbook, path)
}

check_workbook_boundary <- function() {
  root <- withr::local_tempdir()
  date <- as.Date("2026-04-16")
  workbook <- file.path(root, "CAMNMonitorTracking.xlsx")
  archived <- file.path(root, "CSV", "QATimeshift")
  dir.create(archived, recursive = TRUE)
  write_tracking_workbook(workbook, sprintf("%06d", 555000 + seq_len(99L)),
                          sprintf("SITE%03d", seq_len(99L)))
  stopifnot(file.copy(workbook, file.path(archived, "CAMNMonitorTracking_2026-04-01.xlsx")))

  complete_sheet <- readxl::read_xlsx(workbook, sheet = "MonitorStatus", skip = 1L)
  schema_ok <- workflow$check_excel_file(root)
  monitors <- workflow$read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = root)
  references <- workflow$read_reference_info_from_monitor_tracking(root)
  snapshot <- workflow$get_monitor_sites(date, root)
  hosts <- workflow$get_weekly_personnel_list(date, root)
  stopifnot(schema_ok, nrow(complete_sheet) == 99L, tail(complete_sheet$`API ID`, 1L) == "555099",
            nrow(monitors) == 98L, nrow(references) == 98L, nrow(snapshot) == 98L, nrow(hosts) == 98L,
            tail(monitors$DeviceID, 1L) == "555098", tail(references$DatasourceID, 1L) == "REF-SITE098",
            tail(snapshot$DeviceID, 1L) == "555098", tail(hosts$SiteShortCode, 1L) == "SITE098")
  cat("F-20 workbook: schema accepted", schema_ok, "; 99 input rows, 98 returned by each of four readers.\n")
  cat("Excel row 101 (monitor 555099, reference REF-SITE099, host SITE099) was omitted.\n")
}

check_question_answer <- function() {
  root <- withr::local_tempdir()
  imports <- file.path(root, "CSV", "Imports")
  dir.create(imports, recursive = TRUE)
  config <- data.frame(QuestionID = "QID1", SensorType = "PurpleAir", QuestionTag = "PAHQuestion1",
                       QuestionColumnName = "Cable check", NotNormalAnswer = "Cable loose")
  utils::write.csv(config, file.path(imports, "MonthlyUpdateQuestion.csv"), row.names = FALSE)
  active <- tibble::tibble(OriginDate = character(), DeviceID = character(), SiteName = character(),
                           Reason = character(), Resolved = character())
  data <- list(
    QuestionOtherInfo = workflow$get_monthly_question_info(root),
    Monitors = tibble::tibble(Label = "PA-TEST", DeviceID = "555001", SiteName = "Test site",
                              PATQuestion1 = "OK", PAHQuestion1 = "Cable loose", PADQuestion1 = "OK",
                              CTQuestion1 = NA_character_, CHQuestion1 = NA_character_,
                              CDQuestion1 = NA_character_)
  )
  unmarked <- workflow$concentrate_unresolved_monitor_qualtrics(data, active)
  data$Monitors$PAHQuestion1 <- "Cable loose *"
  marked <- workflow$concentrate_unresolved_monitor_qualtrics(data, active)
  stopifnot(identical(data$QuestionOtherInfo$NotNormalAnswer, "Cable loose"),
            nrow(unmarked) == 0L, identical(marked$Reason, "HealthFail"))
  cat("F-20 answers: configured 'Cable loose' added 0 issue rows; 'Cable loose *' added 1 HealthFail.\n")
}

check_archive_sample <- function() {
  hours <- as.POSIXct("2026-04-01 00:00:00", tz = "UTC") + (0:23) * 3600
  clarity <- data.frame(
    datasourceId = "DTEST", startOfPeriod = format(hours, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    pm2_5ConcMass1HourMean.raw = 1, pm2_5ConcMass1HourMean.value = 1,
    no2Conc1HourMean.raw = 2, no2Conc1HourMean.value = 2,
    temperatureInternal1HourMean.raw = 20, temperatureInternal1HourMean.value = 20,
    relHumidInternal1HourMean.raw = 40, relHumidInternal1HourMean.value = 40
  )
  purple_air <- data.frame(sensor_index = "555001", time_stamp = as.numeric(hours),
                           pm2.5_atm = 1, pm2.5_alt = 1, temperature = 20, humidity = 40)
  for (platform in c("Clarity", "PurpleAir")) {
    lines <- readLines(file.path(source_root, "inst", "report-templates", paste0("Report_", platform, "Template.Rmd")),
                       encoding = "UTF-8", warn = FALSE)
    appendix <- grep("^# Appendix B -", lines)
    opener <- grep("^```\\{r", lines)
    opener <- opener[opener > appendix][[1L]]
    closer <- grep("^```$", lines)
    closer <- closer[closer > opener][[1L]]
    sample_code <- parse(text = lines[seq.int(opener + 1L, closer - 1L)])[[1L]]
    stopifnot(identical(sample_code[[2L]], quote(archive_data_sample)))
    scope <- new.env(parent = workflow)
    entry <- if (platform == "Clarity") "Archived" else "ArchivedData"
    rows <- if (platform == "Clarity") clarity else purple_air
    scope$params <- list(myData = setNames(list(list(Hourly = list(sensor = rows))), entry), timezone = "UTC")
    first <- withr::with_seed(123L, eval(sample_code, envir = scope))$Time
    second <- withr::with_seed(456L, eval(sample_code, envir = scope))$Time
    stopifnot(length(first) == 5L, length(second) == 5L, !setequal(first, second))
    cat("F-20 Appendix B", platform, "sampled different hours from identical input with two RNG states:\n")
    cat(" ", paste(sort(substr(first, 12L, 16L)), collapse = ", "), " / ",
        paste(sort(substr(second, 12L, 16L)), collapse = ", "), "\n", sep = "")
  }
}

check_split_upload_root <- function() {
  root <- withr::local_tempdir()
  root_a <- file.path(root, "A")
  root_b <- file.path(root, "B")
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = root_a))
  month_label <- format(Sys.Date(), "%Y-%m-01")
  for (site in c("A", "B")) {
    folder <- file.path(root, site, "CSV", "QATimeshift")
    dir.create(folder, recursive = TRUE)
    id <- if (site == "A") "555901" else "555902"
    write_tracking_workbook(file.path(folder, paste0("CAMNMonitorTracking_", month_label, ".xlsx")),
                            id, paste0("SITE-", site))
    exports <- file.path(root, site, "CSV", "Exports")
    dir.create(exports)
    writeLines("OriginDate,Action", file.path(exports, "QualtricsUpdateLog.csv"))
  }

  scope <- new.env(parent = workflow)
  for (file in c("Qualtrics_Helper_LogicAndFlow.R", "Qualtrics_Weekly_UpdateTemplateSurvey.R")) {
    sys.source(file.path(source_root, "R", file), envir = scope)
  }
  proposed_choice <- NULL
  scope$get_single_qualtrics_question <- function(...) list(result = list())
  scope$modify_qualtrics_question <- function(key, question, survey_id, question_id) {
    proposed_choice <<- question$Choices[[1L]]$Display
    invisible(NULL)
  }
  scope$qualtrics_update_weekly_template_survey(
    qualtrics_api_key = "unused-key", survey_id = "test-survey",
    question_ids = "QID1", sensor_types = "PurpleAir", log_root_folder = root_b
  )
  stopifnot(identical(workflow$get_monitor_sites(root_folder = root_b)$DeviceID, "555902"),
            identical(proposed_choice, "555901, PurpleAir, Test site SITE-A"),
            nrow(workflow$get_update_log(root_a)) == 0L,
            identical(workflow$get_update_log(root_b)$Action, "UpdateWeeklyTemplate"),
            identical(Sys.getenv("UPLOAD_ROOT_FOLDER"), root_a))
  cat("F-04B: UPLOAD_ROOT_FOLDER=A; log_root_folder=B.\n")
  cat("Location A supplied the survey choice:", proposed_choice, "\n")
  cat("Location B's snapshot has ID 555902 and its log received UpdateWeeklyTemplate.\n")
}

check_hourly_policies <- function() {
  start <- as.POSIXct("2026-04-01 00:00:00", tz = "UTC")
  timestamps <- start + c(0, 13) * 3600
  clarity <- data.frame(startOfPeriod = timestamps, pm2_5ConcMass1HourMean.value = 10)
  purple_air <- data.frame(time_stamp = as.numeric(timestamps), pm2.5_atm = 10)
  cc <- workflow$test_sensor_malfunction_result_report_clarity(
    clarity, "startOfPeriod", "pm2_5ConcMass1HourMean.value", start, start + 14 * 3600
  )
  pa <- workflow$test_sensor_malfunction_result_report_purpleAir(
    purple_air, "time_stamp", "pm2.5_atm", as.numeric(start), as.numeric(start + 14 * 3600) - 1
  )
  for (output in list(cc, pa)) {
    stopifnot(nrow(output$prolonged_sequences) == 1L, output$prolonged_sequences$duration_hours == 13,
              output$prolonged_sequences$length == 2L, nrow(output$missing_timestamps) == 12L)
  }
  cat("F-14 flat run: two identical readings 13 hours apart flagged as a 13-hour run by both report checks.\n")
  cat("Each result separately lists 12 missing hours between the readings.\n")

  deployment <- as.POSIXct("2026-04-16 00:00:00", tz = "UTC")
  deployed_hours <- deployment + (0:359) * 3600
  clarity <- list(DTEST = data.frame(startOfPeriod = deployed_hours, PM25 = 10))
  purple_air <- list(`555001` = data.frame(time_stamp = as.numeric(deployed_hours), PM25 = 10))
  month <- c(workflow$check_missing_data_report_clarity("DTEST", "PM25", clarity, 720L, start),
             workflow$check_missing_data_report_purpleAir("555001", "PM25", purple_air, 720L, start))
  active <- c(workflow$check_missing_data_report_clarity("DTEST", "PM25", clarity, 360L, deployment),
              workflow$check_missing_data_report_purpleAir("555001", "PM25", purple_air, 360L, deployment))
  stopifnot(identical(month, rep("Miss: 50.00 %", 2L)), identical(active, rep("Full", 2L)))
  cat("F-14 deployment: 360 hourly readings from April 16 through April 30.\n")
  cat("Both helpers: 360/720 month hours reports 50% missing; 360/360 deployed hours reports Full.\n")
}

check_workbook_boundary()
check_question_answer()
check_archive_sample()
check_split_upload_root()
check_hourly_policies()
