test_that("TEST-WQL-668: the bundled weekly PDF can be generated and sent", {
  skip_if_not(rmarkdown::pandoc_available("2.8"), "Pandoc is required for the weekly PDF")
  skip_if(!nzchar(Sys.which("pdflatex")), "pdfLaTeX is required for the weekly PDF")

  root <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  withr::local_dir(root)
  withr::local_envvar(REPORT_TEMPLATE_FOLDER = "", TZ = "UTC")
  withr::local_options(lubridate.week.start = 7L, tinytex.install_packages = FALSE)
  local_mocked_bindings(Sys.Date = function() as.Date("2026-04-10"), .package = "base")

  date <- as.Date("2026-04-02")
  week <- "2026-03-29"
  csv <- file.path(root, "CSV")
  logs <- file.path(csv, "Exports")
  imports <- file.path(csv, "Imports")
  snapshots <- file.path(csv, "QATimeshift")
  weekly <- file.path(csv, "Qualtrics", "Weekly")
  for (directory in c(logs, imports, snapshots, weekly)) {
    dir.create(directory, recursive = TRUE)
  }
  responses_name <- "Qualtrics_Weekly_Response_weekOf_2026-03-29.csv"
  questions_name <- "QuestionDescription_weekOf_2026-03-29.csv"
  log_path <- file.path(logs, "QualtricsWeeklyLog.csv")
  initial_log <- data.frame(
    OriginDate = week, Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(responses_name, questions_name)
  )
  utils::write.csv(initial_log, log_path, row.names = FALSE)
  initial_log_hash <- tools::md5sum(log_path)

  hosts <- data.frame(
    `Host Contact Person` = c("Alex Host", "Blair Host"), Email = c("alex@example.test", "blair@example.test"),
    `Short Code` = c("ALP", "BRV"), check.names = FALSE
  )
  monitors <- data.frame(
    Label = c("PA-ALP", "CN-BRV"), Type = c("PurpleAir", "Clarity"), `API ID` = c("123456", "D-BRAVO-2"),
    `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = c("ALP", "BRV"),
    `Deployed Site Location` = c("Alpha site", "Bravo site"), `Data Sharing Setting` = "public",
    check.names = FALSE
  )
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::addWorksheet(workbook, "SitesAndHosts")
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
  openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2L)
  openxlsx::saveWorkbook(workbook, file.path(snapshots, "CAMNMonitorTracking_2026-04-01.xlsx"))

  utils::write.csv(data.frame(
    Email = c("maintainer@example.test", "admin@example.test", "analyst@example.test"),
    Role = c("Maintainer", "Admin", "Analyst")
  ), file.path(imports, "MainPersonnel.csv"), row.names = FALSE)
  shortlist <- system.file("extdata", "CSV", "Imports", "WeeklyUpdateQuestion.csv",
                           package = "CoAirSensor", mustWork = TRUE)
  stopifnot(file.copy(shortlist, imports))

  responses <- data.frame(
    RecipientEmail = c("alex@example.test", "blair@example.test"),
    PAQuestion1_1 = c("Yes", NA), PAQuestion2_1 = c("No", NA), PAQuestion3_1 = c("Yes", NA),
    ClarityQuestion1_1 = c(NA, "Yes"), ClarityQuestion2_1 = c(NA, "Yes"), ClarityQuestion3_1 = c(NA, "No"),
    FinalQuestion = c("Check the archive", "Check the clock")
  )
  questions <- data.frame(
    qname = names(responses)[-1L],
    main = c("Site online", "Data collected", "Wi-Fi", "Site online", "AQI collected", "Clock correct", "Other notes"),
    sub = c(rep("123456,PurpleAir,ALP", 3L), rep("D-BRAVO-2,Clarity,BRV", 3L), NA_character_)
  )
  utils::write.csv(responses, file.path(weekly, responses_name), row.names = FALSE)
  utils::write.csv(questions, file.path(weekly, questions_name), row.names = FALSE)

  smtp_url <- "https://api.smtp2go.com/v3/email/send"
  smtp_token <- "weekly-smtp-mock-token"
  requests <- list()
  log_at_submission <- NULL
  httr2::local_mocked_responses(function(req) {
    if (!identical(req$method, "POST") || !identical(as.character(req$url), smtp_url) ||
        !identical(req$headers[["X-Smtp2go-Api-Key"]], smtp_token)) {
      stop("Unexpected weekly report request: ", req$method, " ", req$url, call. = FALSE)
    }
    log_at_submission <<- tools::md5sum(log_path)
    requests[[length(requests) + 1L]] <<- req$body$data
    httr2::response(status_code = 200L, url = smtp_url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw('{"request_id":"weekly-report","data":{"succeeded":2,"failed":0,"failures":[]}}'))
  })

  report <- function(send_email = FALSE) {
    qualtrics_generate_weekly_report(date, root, smtp_api = smtp_token, smtp_sender = "reports@example.test",
                                     send_email = send_email)
  }
  pdf_name <- "WeeklyCommunitySensorReport - 2026-03-29.pdf"
  pdf_path <- file.path(weekly, "Reports", pdf_name)
  report()
  expect_true(file.exists(pdf_path))
  expect_identical(readBin(pdf_path, "raw", n = 5L), charToRaw("%PDF-"))
  expect_length(requests, 0L)
  expect_identical(tools::md5sum(log_path), initial_log_hash)

  report(send_email = TRUE)
  expect_length(requests, 1L)
  payload <- requests[[1L]]
  expect_identical(payload$sender, "reports@example.test")
  expect_identical(payload$to, list("maintainer@example.test", "admin@example.test"))
  expect_identical(payload$subject, "RWeather - Weekly Health Check - 2026-03-29")
  expect_length(payload$attachments, 1L)
  attachment <- payload$attachments[[1L]]
  expect_identical(attachment$filename, pdf_name)
  expect_identical(attachment$mimetype, "application/pdf")
  expect_identical(jsonlite::base64_dec(attachment$fileblob), readBin(pdf_path, "raw", n = file.info(pdf_path)$size))
  expect_identical(log_at_submission, initial_log_hash)
  final_log <- utils::read.csv(log_path)
  expect_identical(final_log[seq_len(nrow(initial_log)), ], initial_log)
  expect_identical(final_log$Action, c("RetrieveResponse", "RetrieveQuestionDesc", "SendReport"))
  expect_identical(final_log$OriginDate, rep(week, 3L))
})
