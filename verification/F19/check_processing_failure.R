# Exercise the report entry points with an HTTP 200 reply supplied in memory.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L), dir.exists(args[[1L]]))
fixed <- identical(args[2L], "--fixed")
workflow <- new.env()
workflow$`%>%` <- magrittr::`%>%`
files <- c("Helper_Email.R", "Qualtrics_Helper_Secondary.R",
           "Qualtrics_Weekly_GenerateReport.R", "Qualtrics_Monthly_GenerateReport.R")
for (file in files) sys.source(file.path(args[[1L]], "R", file), envir = workflow)
send_request <- workflow$.send_email_smtp2go_request
collect_weekly_data <- workflow$qualtrics_concentrate_data_from_responses_weekly
collect_monthly_data <- workflow$qualtrics_concentrate_monthly_data_from_responses

workflow$qualtrics_concentrate_data_from_responses_weekly <- function(...) list()
workflow$qualtrics_concentrate_monthly_data_from_responses <- function(...) {
  list(RawResponses = data.frame(EndDate = "2026-04-01"),
       UnresolvedMonitor = data.frame(Resolved = character()))
}
workflow$concentrate_unresolved_monitor_qualtrics <- function(data, original) original
workflow$render_report_template <- function(path, params, output_file) {
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  writeLines("Synthetic attachment", output_file)
  output_file
}

check_reply <- function(succeeded, failed) {
  scratch <- withr::local_tempdir("f19-report-")
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = scratch))
  imports <- file.path(scratch, "CSV", "Imports")
  exports <- file.path(scratch, "CSV", "Exports")
  dir.create(imports, recursive = TRUE)
  dir.create(exports)
  utils::write.csv(data.frame(Email = c("one@example.test", "two@example.test"), Role = c("Admin", "Maintainer")),
                   file.path(imports, "MainPersonnel.csv"), row.names = FALSE)
  date <- Sys.Date()
  utils::write.csv(
    data.frame(OriginDate = lubridate::floor_date(date, "week"), Action = "RetrieveResponse",
               SaveData = "synthetic.csv"),
    file.path(exports, "QualtricsWeeklyLog.csv"), row.names = FALSE
  )
  utils::write.csv(
    data.frame(OriginDate = lubridate::floor_date(date, "month"), Action = "RetrieveResponse",
               SaveData = "synthetic.csv"),
    file.path(exports, "QualtricsMonthlyLog.csv"), row.names = FALSE
  )

  response <- httr2::response(
    status_code = 200L, method = "POST", url = "https://api.smtp2go.com/v3/email/send",
    headers = list("Content-Type" = "application/json"),
    body = charToRaw(as.character(jsonlite::toJSON(
      list(request_id = "synthetic-200",
           data = list(succeeded = succeeded, failed = failed,
                       failures = as.list(rep("Synthetic recipient rejection", failed)))),
      auto_unbox = TRUE
    )))
  )
  returned <- list()
  workflow$.send_email_smtp2go_request <- function(payload, api_key) {
    result <- send_request(payload, api_key, req_perform_fun = function(req) response)
    returned[[length(returned) + 1L]] <<- result
    result
  }

  outcomes <- list(
    weekly = tryCatch(workflow$qualtrics_generate_weekly_report(
      date, upload_root_folder = scratch, rmd_template = "synthetic.Rmd",
      smtp_api = "dummy", smtp_sender = "sender@example.test", send_email = TRUE
    ), error = identity),
    monthly = tryCatch(workflow$qualtrics_generate_monthly_report(
      upload_root_folder = scratch, rmd_template = "synthetic.Rmd",
      smtp_api = "dummy", smtp_sender = "sender@example.test", send_email = TRUE
    ), error = identity)
  )

  weekly <- workflow$get_weekly_log()$Action
  monthly <- workflow$get_monthly_log()$Action
  cat("HTTP", httr2::resp_status(response), "| succeeded:", succeeded, "| failed:", failed, "\n")
  if (fixed && failed > 0L) {
    stopifnot(all(vapply(outcomes, inherits, logical(1L), "error")), !length(returned),
              identical(weekly, "RetrieveResponse"), identical(monthly, "RetrieveResponse"))
    for (report in names(outcomes)) {
      error <- conditionMessage(outcomes[[report]])
      stopifnot(grepl(sprintf("accepted %d, failed %d", succeeded, failed), error, fixed = TRUE),
                grepl("Synthetic recipient rejection", error, fixed = TRUE))
      cat(report, "reported:", error, "\n")
    }
  } else {
    stopifnot(!any(vapply(outcomes, inherits, logical(1L), "error")), length(returned) == 2L,
              all(vapply(returned, function(reply) reply$data$failed == failed, logical(1L))),
              identical(tail(weekly, 1L), "SendReport"), identical(tail(monthly, 1L), "SendReport"),
              is.null(collect_weekly_data(date)), is.null(collect_monthly_data(scratch)))
    cat("Both send calls returned the parsed response and recorded SendReport.\n")
  }
  cat("Weekly actions:", paste(weekly, collapse = ", "), "\n")
  cat("Monthly actions:", paste(monthly, collapse = ", "), "\n")
}

check_reply(succeeded = 0L, failed = 2L)
check_reply(succeeded = 1L, failed = 1L)
if (fixed) check_reply(succeeded = 2L, failed = 0L)
