# Reproduce the date limitation with one archived month in a scratch data tree.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1L]]))
workflow <- new.env()
workflow$`%>%` <- magrittr::`%>%`
for (file in c("Qualtrics_Helper_Secondary.R", "Qualtrics_Monthly_GenerateReport.R")) {
  sys.source(file.path(args[[1L]], "R", file), envir = workflow)
}

check_archive <- function() {
  scratch <- withr::local_tempdir("f20-monthly-date-")
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = scratch))
  month <- as.Date("2026-04-01")
  stopifnot(month < lubridate::floor_date(Sys.Date(), "month"))
  exports <- file.path(scratch, "CSV", "Exports")
  responses <- file.path(scratch, "CSV", "Qualtrics", "Monthly")
  snapshots <- file.path(scratch, "CSV", "QATimeshift")
  for (folder in c(exports, responses, snapshots)) dir.create(folder, recursive = TRUE)

  log <- data.frame(OriginDate = month, Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
                    SaveData = c("april-responses.csv", "april-questions.csv"))
  utils::write.csv(log, file.path(exports, "QualtricsMonthlyLog.csv"), row.names = FALSE)
  utils::write.csv(data.frame(RecipientEmail = "analyst@example.test", EndDate = "2026-04-19"),
                   file.path(responses, log$SaveData[[1L]]), row.names = FALSE)
  utils::write.csv(data.frame(qname = "PATQuestion1", sub = "123456,PurpleAir,APR"),
                   file.path(responses, log$SaveData[[2L]]), row.names = FALSE)

  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  monitors <- data.frame(
    Label = "PA-APR", `API ID` = "123456", `Dashboard/API Organization ID` = "Test",
    `Location Short Code` = "APR", `Deployed Site Location` = "April site",
    `Data Sharing Setting` = "public", check.names = FALSE
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
  openxlsx::saveWorkbook(workbook, file.path(snapshots, paste0("CAMNMonitorTracking_", month, ".xlsx")))

  saved <- workflow$get_monthly_responses_list(log$SaveData[[1L]])
  archived_sites <- workflow$get_monitor_sites(date = month)
  stopifnot(nrow(saved) == 1L, as.character(archived_sites$DeviceID) == "123456")
  render_calls <- 0L
  workflow$render_report_template <- function(...) render_calls <<- render_calls + 1L
  default <- workflow$qualtrics_generate_monthly_report(scratch, rmd_template = "synthetic.Rmd")
  historical <- tryCatch(
    workflow$qualtrics_generate_monthly_report(scratch, rmd_template = "synthetic.Rmd", current_date = month),
    error = identity
  )
  implicit_snapshot <- tryCatch(workflow$get_monitor_sites(), error = identity)

  stopifnot(is.null(default), render_calls == 0L, inherits(historical, "error"),
            grepl("unused argument", conditionMessage(historical), fixed = TRUE),
            inherits(implicit_snapshot, "error"))
  cat("April 2026 has a saved response and a readable monitor snapshot.\n")
  cat("Default monthly report render calls:", render_calls, "\n")
  cat("Supplying the archived month:", conditionMessage(historical), "\n")
  cat("The snapshot helper read the April file with an explicit date and looked for a different file with its default.\n")
}

check_archive()
