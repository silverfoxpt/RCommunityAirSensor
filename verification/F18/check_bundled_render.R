# Run from the repository root with a scratch install and the Pandoc directory.
# For MQ-I14, append the case ID, a PDF text executable, and its options.
# The runner supplies the PDF filename as the extractor's last argument.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 2L, all(dir.exists(args[1:2])))
if (length(args) != 2L) {
  stopifnot(length(args) >= 4L, identical(args[[3L]], "MQ-I14"), nzchar(args[[4L]]))
}
library(CoAirSensor, lib.loc = args[[1L]])
Sys.setenv(RSTUDIO_PANDOC = args[[2L]])

check_installed_render <- function() {
  work <- withr::local_tempdir("coairsensor-installed-render-")
  withr::local_dir(work)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  filenames <- c("Analysis_TemplatePM2_5.Rmd", "Analysis_TemplateNO2.Rmd",
                 "Report_ClarityTemplate.Rmd", "Report_PurpleAirTemplate.Rmd",
                 "Qualtrics_Weekly_SurveyReportTemplate.Rmd", "Qualtrics_Monthly_SurveyReportTemplate.Rmd")
  bundled <- vapply(filenames, default_report_template, character(1L), USE.NAMES = FALSE)
  package_templates <- system.file("report-templates", package = "CoAirSensor", mustWork = TRUE)
  stopifnot(all(dirname(bundled) == package_templates), all(file.exists(bundled)))
  initial_files <- list.files(package_templates, all.files = TRUE, recursive = TRUE)
  initial_hashes <- tools::md5sum(bundled)
  cat("Six templates resolved from the installed package outside the checkout.\n")

  testthat::local_mocked_bindings(
    load_data_from_month_clarity = function(...) list(),
    load_data_from_month_purpleAir = function(...) list(),
    duplicate_data = identity,
    .package = "CoAirSensor"
  )
  staged <- character()
  record_input <- function(path) staged <<- c(staged, path)
  # Exercise Pandoc and the production output routing without requiring LaTeX.
  trace("render", tracer = bquote({
    .(record_input)(input)
    output_format <- rmarkdown::html_document()
    quiet <- TRUE
  }), where = asNamespace("rmarkdown"), print = FALSE)
  on.exit(untrace("render", where = asNamespace("rmarkdown")), add = TRUE)
  upload <- file.path(work, ".archives", "upload root")
  dir.create(upload, recursive = TRUE)
  month_dir <- file.path(upload, "Analysis-Report", "2026-04")
  run_analysis <- function() {
    reports <- render_monthly_analysis_reports(as.Date("2026-04-16"), upload_root_folder = upload,
                                               debug_turn_on = FALSE)
    c(reports$pm25_output, reports$no2_output)
  }
  outputs <- run_analysis()
  stopifnot(identical(basename(outputs), sub("[.]Rmd$", ".html", filenames[1:2])),
            all(file.exists(outputs)), identical(normalizePath(dirname(outputs)), rep(normalizePath(month_dir), 2L)),
            identical(basename(staged), filenames[1:2]), !any(dir.exists(dirname(staged))))
  cat("Both bundled analysis templates rendered through Pandoc into Analysis-Report/2026-04.\n")

  custom_dir <- file.path(work, "custom templates")
  dir.create(custom_dir)
  custom_pm25 <- file.path(custom_dir, filenames[[1L]])
  writeLines(c("---", "title: Test", 'params:', '  title: ""', "  myData: !r list()",
               "  debugTurnOn: false", "  start_date: null", "---", "", "CUSTOM-PM25-MARKER",
               "", "```{r}", "plot(1:3)", "```"), custom_pm25)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = custom_dir))
  outputs <- run_analysis()
  custom_html <- readLines(outputs[[1L]], warn = FALSE)
  stopifnot(identical(normalizePath(dirname(outputs)), rep(normalizePath(month_dir), 2L)),
            any(grepl("CUSTOM-PM25-MARKER", custom_html, fixed = TRUE)),
            any(grepl('src="data:image/png;base64,', custom_html, fixed = TRUE)),
            identical(normalizePath(staged[[3L]]), normalizePath(custom_pm25)),
            identical(basename(staged[[4L]]), filenames[[2L]]))
  cat("The selected folder supplied PM2.5. NO2 used its bundled fallback.\n")
  stopifnot(identical(list.files(package_templates, all.files = TRUE, recursive = TRUE), initial_files),
            identical(tools::md5sum(bundled), initial_hashes))
  cat("Installed template files and hashes matched before and after rendering.\n")
}

check_installed_monthly_pdf <- function(extractor, extractor_args) {
  work <- withr::local_tempdir("coairsensor-installed-monthly-")
  withr::local_dir(work)
  withr::local_options(list(tinytex.install_packages = FALSE))
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = NA, RECORDS_ROOT_FOLDER = NA, REPORT_TEMPLATE_FOLDER = "",
                       QUALTRICS_API_KEY = NA, QUALTRICS_BASE_URL = NA, SMTP_API = NA, SMTP_SENDER = NA))
  testthat::local_mocked_bindings(Sys.Date = function() as.Date("2026-05-18"), .package = "base")
  external_calls <- character()
  reject_call <- function(boundary) {
    external_calls <<- c(external_calls, boundary)
    stop("Unexpected call to ", boundary, call. = FALSE)
  }
  testthat::local_mocked_bindings(
    qualtrics_api_credentials = function(...) reject_call("Qualtrics credentials"),
    fetch_survey = function(...) reject_call("Qualtrics export"),
    .package = "qualtRics"
  )
  testthat::local_mocked_bindings(
    send_email_smtp2go_attachment = function(...) reject_call("SMTP2GO"), .package = "CoAirSensor"
  )
  httr2::local_mocked_responses(function(req) reject_call(paste(req$method, req$url)))

  cat(R.version.string, "\n")
  cat("rmarkdown", as.character(utils::packageVersion("rmarkdown")), "and Pandoc",
      as.character(rmarkdown::pandoc_version()), "\n")
  cat(system2("pdflatex", "--version", stdout = TRUE)[1L], "\n")
  cat("Working directory:", normalizePath(work, winslash = "/"), "\n")
  template_dir <- system.file("report-templates", package = "CoAirSensor", mustWork = TRUE)
  templates <- list.files(template_dir, all.files = TRUE, recursive = TRUE, full.names = TRUE)
  template_hashes <- tools::md5sum(templates)

  csv <- file.path(work, "CSV")
  imports <- file.path(csv, "Imports")
  exports <- file.path(csv, "Qualtrics", "Monthly")
  for (folder in c(imports, exports, file.path(csv, c("Exports", "QATimeshift")))) {
    dir.create(folder, recursive = TRUE)
  }
  monthly_log <- file.path(csv, "Exports", "QualtricsMonthlyLog.csv")
  responses_path <- file.path(exports, "Qualtrics_Monthly_Response_monthOf_2026-04-01.csv")
  descriptions_path <- file.path(exports, "QuestionDescription_monthOf_2026-04-01.csv")
  roster <- file.path(imports, "MainPersonnel.csv")
  tracker <- file.path(imports, "UnresolvedMonitor.csv")
  shortlist_path <- file.path(imports, "MonthlyUpdateQuestion.csv")
  shortlist <- system.file("extdata", "CSV", "Imports", "MonthlyUpdateQuestion.csv",
                           package = "CoAirSensor", mustWork = TRUE)
  stopifnot(file.copy(shortlist, shortlist_path))
  writeLines(c("FirstName,LastName,Email,Role", "Taylor,Chen,analyst@example.test,Analyst"), roster)
  writeLines(c("OriginDate,DeviceID,SiteName,Reason,Resolved", "2026-03-01,555903,Earlier site,HealthFail,No"), tracker)
  utils::write.csv(data.frame(
    OriginDate = rep("2026-04-01", 2L), Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = basename(c(responses_path, descriptions_path))
  ), monthly_log, row.names = FALSE)

  devices <- data.frame(
    Label = c("PA-APR", "CN-APR"), Type = c("PurpleAir", "Clarity"), `API ID` = c("555901", "CLAPR001"),
    `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = c("APPA", "APCL"),
    `Deployed Site Location` = c("Purple April Station", "Clarity April Station"), `Data Sharing Setting` = "public",
    check.names = FALSE
  )
  snapshot <- file.path(csv, "QATimeshift", "CAMNMonitorTracking_2026-04-01.xlsx")
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::writeData(workbook, "MonitorStatus", devices, startRow = 2L)
  openxlsx::saveWorkbook(workbook, snapshot)

  questions <- utils::read.csv(shortlist_path)
  sensor_row <- match(questions$SensorType, devices$Type)
  stopifnot(!anyNA(sensor_row))
  tags <- paste(questions$QuestionTag, sensor_row, sep = "_")
  question_answers <- rep("No", nrow(questions))
  question_answers[grepl("^(PAD|CD)", questions$QuestionTag)] <- "Complete"
  question_answers[questions$QuestionTag == "CHQuestion1"] <- "Healthy"
  question_answers[endsWith(questions$QuestionColumnName, "Notes")] <- "April site check recorded"
  response <- data.frame(ResponseId = "R_MQAprilPdf", RecipientEmail = "analyst@example.test",
                         EndDate = "2026-04-18 11:00:00", Unresolve_3 = "No", UnresolveNotes_3 = "Follow-up scheduled")
  response[tags] <- as.list(question_answers)
  utils::write.csv(response, responses_path, row.names = FALSE)
  descriptions <- c("Response ID", "Recipient Email", "End Date", questions$QuestionColumnName,
                    "Is the issue resolved?", "Follow-up notes")
  utils::write.csv(data.frame(
    qname = c("ResponseId", "RecipientEmail", "EndDate", tags, "Unresolve_3", "UnresolveNotes_3"),
    description = descriptions, main = descriptions,
    sub = c(rep("", 3L), paste(devices$`API ID`[sensor_row], devices$Type[sensor_row],
                              devices$`Deployed Site Location`[sensor_row], sep = ", "),
            rep("2026-03-01, 555903, Earlier site, HealthFail", 2L)),
    ImportId = c("_recordId", "recipientEmail", "endDate", paste(questions$QuestionID, sensor_row, sep = "_"),
                 "QID66_3", "QID67_3"),
    timeZone = c(NA_character_, NA_character_, "UTC", rep(NA_character_, nrow(questions) + 2L)),
    choiceId = c(rep(NA_character_, 3L), as.character(sensor_row), "3", "3")
  ), descriptions_path, row.names = FALSE)

  inputs <- c(monthly_log, responses_path, descriptions_path, roster, tracker, shortlist_path, snapshot)
  input_hashes <- tools::md5sum(inputs)
  testthat::test_that("MQ-I14: the installed monthly template renders the April PDF", {
    testthat::expect_identical(normalizePath(find.package("CoAirSensor"), winslash = "/"),
                               normalizePath(file.path(args[[1L]], "CoAirSensor"), winslash = "/"))
    testthat::expect_identical(default_report_template("Qualtrics_Monthly_SurveyReportTemplate.Rmd"),
                               normalizePath(file.path(template_dir, "Qualtrics_Monthly_SurveyReportTemplate.Rmd"),
                                             winslash = "/"))
    qualtrics_generate_monthly_report(upload_root_folder = work, current_date = as.Date("2026-04-18"), send_email = FALSE)
    pdf <- file.path(exports, "Reports", "DataQAReport - 2026-04-01.pdf")
    testthat::expect_identical(readBin(pdf, "raw", n = 5L), charToRaw("%PDF-"))
    extracted <- system2(extractor, vapply(c(extractor_args, pdf), shQuote, character(1)), stdout = TRUE)
    testthat::expect_null(attr(extracted, "status"))
    text <- gsub("[[:space:]]+", " ", paste(extracted, collapse = " "))
    text <- gsub("[\u2010-\u2015\u2212]", "-", text)
    for (marker in c("Month of 4 - 2026", "555901", "CLAPR001", "APPA", "APCL")) {
      testthat::expect_match(text, marker, fixed = TRUE)
    }
    testthat::expect_length(external_calls, 0L)
    testthat::expect_identical(list.files(template_dir, all.files = TRUE, recursive = TRUE, full.names = TRUE), templates)
    testthat::expect_identical(tools::md5sum(templates), template_hashes)
    testthat::expect_identical(tools::md5sum(inputs), input_hashes)
    cat("PDF:", pdf, "\n")
    cat("PDF bytes:", file.info(pdf)$size, "\n")
    cat("PDF MD5:", unname(tools::md5sum(pdf)), "\n")
  })
}

if (length(args) == 2L) {
  check_installed_render()
} else {
  check_installed_monthly_pdf(args[[4L]], args[-seq_len(4L)])
}
