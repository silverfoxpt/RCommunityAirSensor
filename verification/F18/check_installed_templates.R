# Run against a scratch installation of the package with Rscript --vanilla.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, dir.exists(args[[1L]]), dir.exists(args[[2L]]))
source_dir <- normalizePath(args[[1L]], winslash = "/")
library(CoAirSensor, lib.loc = args[[2L]])

analysis <- render_monthly_analysis_reports
clarity <- generate_clarity_instant_report
purpleair <- generate_purple_air_instant_report
weekly <- qualtrics_generate_weekly_report
monthly <- qualtrics_generate_monthly_report
default_path <- function(report, argument) eval(formals(report)[[argument]], envir = baseenv())
paths <- c(
  PM25 = default_path(analysis, "pm25_template_path"),
  NO2 = default_path(analysis, "no2_template_path"),
  Clarity = default_path(clarity, "template_path"),
  PurpleAir = default_path(purpleair, "template_path"),
  Weekly = default_path(weekly, "rmd_template"),
  Monthly = default_path(monthly, "rmd_template")
)
installed <- list.files(system.file(package = "CoAirSensor"), pattern = "[.]Rmd$",
                        recursive = TRUE)
published <- basename(paths) %in% basename(installed)
stopifnot(all(file.exists(file.path(source_dir, paths))), !any(published))

outside_repo <- tempfile("installed-report-consumer-")
dir.create(outside_repo)
withr::local_dir(outside_repo)
summary <- data.frame(report = names(paths), default = unname(paths),
                      found_from_repo = file.exists(file.path(source_dir, paths)),
                      found_from_scratch = file.exists(paths), included_in_install = published)
print(summary, row.names = FALSE)
stopifnot(!any(summary$found_from_scratch))

check_missing <- function(report, path, call) {
  result <- tryCatch(force(call), error = identity)
  stopifnot(inherits(result, "error"))
  message_text <- conditionMessage(result)
  cat(report, ":", message_text, "\n")
  stopifnot(grepl(basename(path), message_text, fixed = TRUE))
}

report_date <- as.Date("2026-04-01")
check_missing("PM2.5", paths[["PM25"]], analysis(report_date, upload_root_folder = outside_repo))
check_missing("NO2", paths[["NO2"]], analysis(report_date, upload_root_folder = outside_repo,
                                             pm25_template_path = file.path(source_dir, paths[["PM25"]])))
check_missing("Clarity", paths[["Clarity"]],
              clarity(report_date, upload_root_folder = outside_repo, records_root_folder = outside_repo,
                      clarity_api_key = "dummy", request_pause_seconds = 0))
check_missing("PurpleAir", paths[["PurpleAir"]],
              purpleair(report_date, upload_root_folder = outside_repo, records_root_folder = outside_repo,
                        api_key = "dummy", request_pause_seconds = 0, rate_delay_seconds = 0))

mockery::stub(weekly, "qualtrics_concentrate_data_from_responses_weekly", function(...) list())
mockery::stub(monthly, "qualtrics_concentrate_monthly_data_from_responses",
              function(...) list(RawResponses = data.frame(EndDate = "2026-04-01")))
check_missing("Weekly Qualtrics", paths[["Weekly"]],
              weekly(report_date, upload_root_folder = outside_repo, send_email = FALSE))
check_missing("Monthly Qualtrics", paths[["Monthly"]],
              monthly(upload_root_folder = outside_repo, send_email = FALSE))
