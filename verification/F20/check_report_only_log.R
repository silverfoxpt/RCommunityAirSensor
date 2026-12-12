# Exercise report generation and a later email attempt using scratch CSV log files.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L), dir.exists(args[[1L]]))
fixed <- identical(args[2L], "--fixed")
workflow <- new.env()
workflow$`%>%` <- magrittr::`%>%`
files <- c("Helper_Email.R", "Qualtrics_Helper_Secondary.R",
           "Qualtrics_Weekly_GenerateReport.R", "Qualtrics_Monthly_GenerateReport.R")
for (file in files) sys.source(file.path(args[[1L]], "R", file), envir = workflow)

check_report_only <- function() {
  scratch <- withr::local_tempdir("f20-report-only-")
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = scratch))
  imports <- file.path(scratch, "CSV", "Imports")
  exports <- file.path(scratch, "CSV", "Exports")
  dir.create(imports, recursive = TRUE)
  dir.create(exports)
  utils::write.csv(data.frame(Email = "maintainer@example.test", Role = "Maintainer"),
                   file.path(imports, "MainPersonnel.csv"), row.names = FALSE)
  date <- Sys.Date()
  periods <- list(Weekly = lubridate::floor_date(date, "week"),
                  Monthly = lubridate::floor_date(date, "month"))
  for (report in names(periods)) {
    utils::write.csv(
      data.frame(OriginDate = periods[[report]], Action = "RetrieveResponse", SaveData = "synthetic.csv"),
      file.path(exports, paste0("Qualtrics", report, "Log.csv")), row.names = FALSE
    )
  }

  email_calls <- 0L
  outputs <- character()
  workflow$send_email_smtp2go_attachment <- function(...) {
    email_calls <<- email_calls + 1L
    list(data = list(succeeded = 1L, failed = 0L, failures = list()))
  }
  workflow$render_report_template <- function(path, params, output_file) {
    dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
    writeLines("Synthetic rendered report", output_file)
    outputs <<- c(outputs, output_file)
  }
  workflow$concentrate_unresolved_monitor_qualtrics <- function(data, original) original

  collect_weekly <- workflow$qualtrics_concentrate_data_from_responses_weekly
  collect_monthly <- workflow$qualtrics_concentrate_monthly_data_from_responses
  workflow$qualtrics_concentrate_data_from_responses_weekly <- function(...) list()
  workflow$qualtrics_concentrate_monthly_data_from_responses <- function(...) {
    list(RawResponses = data.frame(EndDate = "2026-04-01"),
         UnresolvedMonitor = data.frame(Resolved = character()))
  }
  run_reports <- function(...) {
    workflow$qualtrics_generate_weekly_report(
      date, upload_root_folder = scratch, rmd_template = "synthetic.Rmd", ...
    )
    workflow$qualtrics_generate_monthly_report(
      upload_root_folder = scratch, rmd_template = "synthetic.Rmd",
      smtp_sender = "sender@example.test", ...
    )
  }
  run_reports()
  stopifnot(length(outputs) == 2L, all(file.exists(outputs)), email_calls == 0L)
  weekly <- workflow$get_weekly_log()$Action
  monthly <- workflow$get_monthly_log()$Action
  expected <- if (fixed) "RetrieveResponse" else c("RetrieveResponse", "SendReport")
  stopifnot(identical(weekly, expected), identical(monthly, expected))
  cat("Default runs produced", length(outputs), "report files and made", email_calls, "email calls.\n")
  cat("Weekly actions:", paste(weekly, collapse = ", "), "\n")
  cat("Monthly actions:", paste(monthly, collapse = ", "), "\n")

  if (fixed) {
    workflow$get_unresponsed_personnel_list <- function(...) stop("Weekly data collection reached")
    workflow$get_unresponsed_analyst_list <- function(...) stop("Monthly data collection reached")
    weekly_check <- tryCatch(collect_weekly(date), error = identity)
    monthly_check <- tryCatch(collect_monthly(scratch), error = identity)
    stopifnot(identical(conditionMessage(weekly_check), "Weekly data collection reached"),
              identical(conditionMessage(monthly_check), "Monthly data collection reached"))
    cat("Both real data collectors passed the duplicate-send guard after PDF-only generation.\n")
    run_reports(send_email = TRUE, smtp_api = "dummy")
    stopifnot(length(outputs) == 4L, email_calls == 2L,
              identical(workflow$get_weekly_log()$Action, c("RetrieveResponse", "SendReport")),
              identical(workflow$get_monthly_log()$Action, c("RetrieveResponse", "SendReport")))
    cat("Both later email submissions succeeded and recorded SendReport.\n")
  }

  workflow$qualtrics_concentrate_data_from_responses_weekly <- collect_weekly
  workflow$qualtrics_concentrate_monthly_data_from_responses <- collect_monthly
  run_reports(send_email = TRUE, smtp_api = "dummy")
  stopifnot(length(outputs) == if (fixed) 4L else 2L, email_calls == if (fixed) 2L else 0L)
  cat("Once SendReport was recorded, rerunning both periods reached neither rendering nor sending.\n")
}

check_report_only()
