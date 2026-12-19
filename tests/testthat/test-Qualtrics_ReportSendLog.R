f20_report_fixture <- function() {
  scope <- parent.frame()
  root <- withr::local_tempdir(.local_envir = scope)
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = root), .local_envir = scope)
  date <- Sys.Date()
  dir.create(file.path(root, "CSV", "Exports"), recursive = TRUE)
  dir.create(file.path(root, "CSV", "Imports"))
  writeLines("OriginDate,DeviceID,SiteName,Reason,Resolved",
             file.path(root, "CSV", "Imports", "UnresolvedMonitor.csv"))
  periods <- list(Weekly = lubridate::floor_date(date, "week"),
                  Monthly = lubridate::floor_date(date, "month"))
  for (name in names(periods)) {
    utils::write.csv(data.frame(OriginDate = periods[[name]], Action = "RetrieveResponse",
                                SaveData = "synthetic.csv"),
                     file.path(root, "CSV", "Exports", paste0("Qualtrics", name, "Log.csv")),
                     row.names = FALSE)
  }

  state <- new.env()
  state$outputs <- character()
  state$attachments <- character()
  state$recipient_reads <- 0L
  state$email_calls <- 0L
  state$reply <- list(data = list(succeeded = 1L, failed = 0L, failures = list()))
  local_mocked_bindings(
    qualtrics_concentrate_data_from_responses_weekly = function(...) list(),
    qualtrics_concentrate_monthly_data_from_responses = function(...) {
      list(RawResponses = data.frame(EndDate = "2026-04-01"),
           UnresolvedMonitor = data.frame(Resolved = character()),
           UnresolvedUpdates = tibble::tibble(OriginDate = character(), DeviceID = character(),
                                             Reason = character(), Resolved = character()))
    },
    concentrate_unresolved_monitor_qualtrics = function(data, original, ...) original,
    render_report_template = function(path, params, output_file) {
      dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
      writeLines("Synthetic report", output_file)
      state$outputs <- c(state$outputs, output_file)
    },
    get_main_personnel_list = function(...) {
      state$recipient_reads <- state$recipient_reads + 1L
      data.frame(Email = "maintainer@example.test")
    },
    send_email_smtp2go_attachment = function(..., attachment_path) {
      state$email_calls <- state$email_calls + 1L
      state$attachments <- c(state$attachments, basename(attachment_path))
      if (inherits(state$reply, "error")) stop(state$reply)
      state$reply
    },
    .package = "CoAirSensor", .env = scope
  )
  list(
    state = state,
    reports = list(
      weekly = function(...) {
        qualtrics_generate_weekly_report(
          date, root, smtp_api = "dummy", smtp_sender = "reports@example.test",
          rmd_template = "synthetic.Rmd", ...
        )
      },
      monthly = function(...) {
        qualtrics_generate_monthly_report(
          root, rmd_template = "synthetic.Rmd", smtp_api = "dummy", smtp_sender = "reports@example.test", ...
        )
      }
    ),
    logs = function() list(weekly = get_weekly_log(root), monthly = get_monthly_log(root)),
    actions = function() list(weekly = get_weekly_log(root)$Action, monthly = get_monthly_log(root)$Action)
  )
}

test_that("TC-F20-001: PDF-only reports stay eligible for a later email", {
  fixture <- f20_report_fixture()
  for (report in fixture$reports) report()

  expect_length(fixture$state$outputs, 2L)
  expect_true(all(file.exists(fixture$state$outputs)))
  expect_identical(fixture$state$recipient_reads, 0L)
  expect_identical(fixture$state$email_calls, 0L)
  expect_identical(fixture$actions(), list(weekly = "RetrieveResponse", monthly = "RetrieveResponse"))

  for (report in fixture$reports) report(send_email = TRUE)
  expect_identical(fixture$state$email_calls, 2L)
  expect_identical(fixture$actions(), list(
    weekly = c("RetrieveResponse", "SendReport"), monthly = c("RetrieveResponse", "SendReport")
  ))
  logged_filenames <- vapply(fixture$logs(), function(log) log$SaveData[log$Action == "SendReport"], character(1))
  expect_identical(fixture$state$attachments, basename(fixture$state$outputs[3:4]))
  expect_identical(unname(logged_filenames), fixture$state$attachments)
})

test_that("TC-F20-002: failed or unconfirmed emails leave both send logs intact", {
  fixture <- f20_report_fixture()
  before <- fixture$actions()
  for (report in fixture$reports) {
    fixture$state$reply <- simpleError("Synthetic SMTP2GO rejection")
    expect_error(report(send_email = TRUE), "Synthetic SMTP2GO rejection", fixed = TRUE)
    expect_identical(fixture$actions(), before)

    fixture$state$reply <- list(data = list(succeeded = 0L, failed = 0L))
    expect_error(report(send_email = TRUE), "SMTP2GO did not confirm email acceptance", fixed = TRUE)
    expect_identical(fixture$actions(), before)

    fixture$state$reply <- list(request_id = "synthetic")
    expect_error(report(send_email = TRUE), "SMTP2GO did not confirm email acceptance", fixed = TRUE)
    expect_identical(fixture$actions(), before)
  }
  expect_identical(fixture$state$email_calls, 6L)
})

mq_april_report_fixture <- function(root) {
  csv <- file.path(root, "CSV")
  imports <- file.path(csv, "Imports")
  exports <- file.path(csv, "Qualtrics", "Monthly")
  for (folder in c(imports, exports, file.path(csv, c("Exports", "QATimeshift")))) {
    dir.create(folder, recursive = TRUE)
  }
  monthly_log <- file.path(csv, "Exports", "QualtricsMonthlyLog.csv")
  response_path <- file.path(exports, "Qualtrics_Monthly_Response_monthOf_2026-04-01.csv")
  questions_path <- file.path(exports, "QuestionDescription_monthOf_2026-04-01.csv")
  tracker <- file.path(imports, "UnresolvedMonitor.csv")
  roster <- file.path(imports, "MainPersonnel.csv")
  shortlist <- file.path(imports, "MonthlyUpdateQuestion.csv")
  snapshot <- file.path(csv, "QATimeshift", "CAMNMonitorTracking_2026-04-01.xlsx")

  log_entries <- data.frame(
    OriginDate = rep("2026-04-01", 2L), Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = basename(c(response_path, questions_path))
  )
  utils::write.csv(log_entries, monthly_log, row.names = FALSE)
  writeLines(c("FirstName,LastName,Email,Role",
               "Taylor,Chen,analyst@example.test,Analyst",
               "Morgan,Reed,maintainer@example.test,Maintainer",
               "Casey,Diaz,admin@example.test,Admin"), roster)
  writeLines(c("QuestionID,SensorType,QuestionTag,QuestionColumnName,NotNormalAnswer",
               "QID1,PurpleAir,PATQuestion1,Site Check,"), shortlist)
  writeLines(c("OriginDate,DeviceID,SiteName,Reason,Resolved", "2026-03-01,555901,April site,HealthFail,No"), tracker)
  writeLines(c("ResponseId,RecipientEmail,EndDate,PATQuestion1_1,Unresolve_3,UnresolveNotes_3",
               "R_MQApril2026,analyst@example.test,2026-04-18 11:00:00,Online,No,Site visit pending"), response_path)
  descriptions <- c("Response ID", "Recipient Email", "End Date", "Site Check", "Is the issue resolved?", "Follow-up notes")
  utils::write.csv(data.frame(
    qname = c("ResponseId", "RecipientEmail", "EndDate", "PATQuestion1_1", "Unresolve_3", "UnresolveNotes_3"),
    description = descriptions, main = descriptions,
    sub = c("", "", "", "555901, PurpleAir, April site", rep("2026-03-01, 555901, April site, HealthFail", 2L)),
    ImportId = c("_recordId", "recipientEmail", "endDate", "QID1_1", "QID66_3", "QID67_3"),
    timeZone = c(NA_character_, NA_character_, "UTC", rep(NA_character_, 3L)),
    choiceId = c(rep(NA_character_, 3L), "1", "3", "3")
  ), questions_path, row.names = FALSE)

  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::writeData(workbook, "MonitorStatus", data.frame(
    Label = "PA-APR", Type = "PurpleAir", `API ID` = "555901", `Dashboard/API Organization ID` = "TESTORG",
    `Location Short Code` = "APR", `Deployed Site Location` = "April site", `Data Sharing Setting` = "public",
    check.names = FALSE
  ), startRow = 2L)
  openxlsx::saveWorkbook(workbook, snapshot)

  list(log = monthly_log, log_entries = log_entries, snapshot = snapshot,
       inputs = c(response_path, questions_path, roster, shortlist, tracker),
       report_path = file.path(exports, "Reports", "DataQAReport - 2026-04-01.pdf"))
}

test_that("MQ-I11: accepted monthly report email is recorded and a repeat exits early", {
  # REQ-F19-001, REQ-F20-001, and REQ-F20-002 govern the payload, the
  # timing of the send entry, and the earlier-period duplicate guard.
  root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), REPORT_TEMPLATE_FOLDER = "")
  local_mocked_bindings(Sys.Date = function() as.Date("2026-05-18"), .package = "base")
  fixture <- mq_april_report_fixture(root)
  log_before <- tools::md5sum(fixture$log)
  input_hashes <- tools::md5sum(c(fixture$inputs, fixture$snapshot))

  unexpected_qualtrics_call <- function(...) stop("Unexpected Qualtrics call while sending the April report")
  local_mocked_bindings(
    qualtrics_api_credentials = unexpected_qualtrics_call,
    fetch_survey = unexpected_qualtrics_call,
    .package = "qualtRics"
  )
  report_bytes <- c(charToRaw("%PDF-1.4\nMQ-I11 scratch report\n"), as.raw(c(0, 255)))
  rendered_paths <- character()
  local_mocked_bindings(
    render_report_template = function(template_path, params, output_file) {
      if (length(rendered_paths)) stop("Unexpected second rendering of the April report")
      rendered_paths <<- c(rendered_paths, output_file)
      writeBin(report_bytes, output_file)
    },
    .package = "CoAirSensor"
  )

  smtp_url <- "https://api.smtp2go.com/v3/email/send"
  token <- "monthly-smtp-mock-token"
  requests <- list()
  log_at_submission <- NULL
  httr2::local_mocked_responses(function(req) {
    if (!identical(as.character(req$url), smtp_url) || !identical(req$method, "POST") ||
        !identical(req$headers[["X-Smtp2go-Api-Key"]], token) || length(requests)) {
      stop("Unexpected HTTP request while sending the April report: ", req$method, " ", req$url)
    }
    log_at_submission <<- tools::md5sum(fixture$log)
    wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
    requests[[1L]] <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
    httr2::response(status_code = 200L, url = smtp_url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw('{"request_id":"mq-i11","data":{"succeeded":2,"failed":0,"failures":[]}}'))
  })

  send_report <- function() {
    qualtrics_generate_monthly_report(
      upload_root_folder = root, send_email = TRUE, current_date = as.Date("2026-04-18"),
      smtp_api = token, smtp_sender = "reports@example.test"
    )
  }
  expect_null(send_report())
  expect_identical(rendered_paths, fixture$report_path)
  expect_length(requests, 1L)
  payload <- requests[[1L]]
  expect_identical(payload$sender, "reports@example.test")
  expect_type(payload$to, "list")
  recipients <- vapply(payload$to, identity, character(1))
  expect_identical(sort(recipients), c("admin@example.test", "maintainer@example.test"))
  expect_length(payload$attachments, 1L)
  attachment <- payload$attachments[[1L]]
  expect_identical(attachment$filename, "DataQAReport - 2026-04-01.pdf")
  expect_identical(attachment$mimetype, "application/pdf")
  expect_identical(jsonlite::base64_dec(attachment$fileblob), report_bytes)
  expect_identical(log_at_submission, log_before)
  log_after <- utils::read.csv(fixture$log)
  expect_identical(log_after[seq_len(nrow(fixture$log_entries)), ], fixture$log_entries)
  expect_identical(log_after[log_after$Action == "SendReport", ]$OriginDate, "2026-04-01")
  expect_equal(nrow(log_after), nrow(fixture$log_entries) + 1L)
  expect_identical(tools::md5sum(c(fixture$inputs, fixture$snapshot)), input_hashes)

  preserved_paths <- c(fixture$log, fixture$report_path, fixture$inputs)
  preserved_hashes <- tools::md5sum(preserved_paths)
  expect_true(file.remove(fixture$snapshot))
  expect_null(send_report())
  expect_identical(rendered_paths, fixture$report_path)
  expect_length(requests, 1L)
  expect_identical(tools::md5sum(preserved_paths), preserved_hashes)
})

test_that("MQ-I12: processing failures and zero successes leave the April report eligible to retry", {
  # REQ-F19-002 and REQ-F20-001 require an error and an unchanged log
  # for failed or unconfirmed submissions, even when HTTP status is 200.
  root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), REPORT_TEMPLATE_FOLDER = "")
  local_mocked_bindings(Sys.Date = function() as.Date("2026-05-18"), .package = "base")
  fixture <- mq_april_report_fixture(root)
  preserved_paths <- c(fixture$log, fixture$inputs, fixture$snapshot)
  original_hashes <- tools::md5sum(preserved_paths)

  unexpected_qualtrics_call <- function(...) stop("Unexpected Qualtrics call while sending the April report")
  local_mocked_bindings(
    qualtrics_api_credentials = unexpected_qualtrics_call,
    fetch_survey = unexpected_qualtrics_call,
    .package = "qualtRics"
  )
  report_bytes <- c(charToRaw("%PDF-1.4\nMQ-I12 scratch report\n"), as.raw(c(0, 255)))
  rendered_paths <- character()
  local_mocked_bindings(
    render_report_template = function(template_path, params, output_file) {
      rendered_paths <<- c(rendered_paths, output_file)
      writeBin(report_bytes, output_file)
    },
    .package = "CoAirSensor"
  )

  smtp_url <- "https://api.smtp2go.com/v3/email/send"
  token <- "monthly-smtp-mock-token"
  replies <- list(
    list(request_id = "mq-i12-partial", data = list(
      succeeded = 1L, failed = 1L, failures = list(list(recipient = "admin@example.test", reason = "Synthetic rejection"))
    )),
    list(request_id = "mq-i12-unconfirmed", data = list(succeeded = 0L, failed = 0L, failures = list()))
  )
  requests <- list()
  httr2::local_mocked_responses(function(req) {
    attempt <- length(requests) + 1L
    if (!identical(as.character(req$url), smtp_url) || !identical(req$method, "POST") ||
        !identical(req$headers[["X-Smtp2go-Api-Key"]], token) || attempt > length(replies)) {
      stop("Unexpected HTTP request while retrying the April report: ", req$method, " ", req$url)
    }
    wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
    requests[[attempt]] <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
    httr2::response(status_code = 200L, url = smtp_url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(replies[[attempt]], auto_unbox = TRUE))))
  })

  send_report <- function() {
    qualtrics_generate_monthly_report(
      upload_root_folder = root, send_email = TRUE, current_date = as.Date("2026-04-18"),
      smtp_api = token, smtp_sender = "reports@example.test"
    )
  }

  rejection <- expect_error(send_report(), "SMTP2GO reported processing failures (accepted 1, failed 1).", fixed = TRUE)
  expect_match(conditionMessage(rejection), "admin@example.test", fixed = TRUE)
  expect_match(conditionMessage(rejection), "Synthetic rejection", fixed = TRUE)
  expect_length(requests, 1L)
  expect_identical(tools::md5sum(preserved_paths), original_hashes)

  expect_error(send_report(), "SMTP2GO did not confirm email acceptance.", fixed = TRUE)
  expect_length(requests, 2L)
  expect_identical(rendered_paths, rep(fixture$report_path, 2L))
  attachments <- lapply(requests, function(request) jsonlite::base64_dec(request$attachments[[1L]]$fileblob))
  expect_identical(attachments, rep(list(report_bytes), 2L))
  expect_identical(tools::md5sum(preserved_paths), original_hashes)
})

test_that("MQ-I13: a monthly render error stops submission and preserves the April log", {
  # REQ-MQ-009 and REQ-F20-001 require a generated report before
  # submission and confirmed acceptance before the send entry.
  root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), REPORT_TEMPLATE_FOLDER = "")
  local_mocked_bindings(Sys.Date = function() as.Date("2026-05-18"), .package = "base")
  fixture <- mq_april_report_fixture(root)
  original_paths <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  original_hashes <- tools::md5sum(original_paths)

  external_calls <- character()
  unexpected_call <- function(boundary) {
    external_calls <<- c(external_calls, boundary)
    stop("Unexpected call to ", boundary, call. = FALSE)
  }
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) unexpected_call("Qualtrics credentials"),
    fetch_survey = function(...) unexpected_call("Qualtrics export"),
    .package = "qualtRics"
  )
  httr2::local_mocked_responses(function(req) unexpected_call(paste(req$method, req$url)))

  rendered_paths <- character()
  local_mocked_bindings(
    render_report_template = function(template_path, params, output_file) {
      rendered_paths <<- c(rendered_paths, output_file)
      stop("Synthetic April render failure", call. = FALSE)
    },
    send_email_smtp2go_attachment = function(...) unexpected_call("SMTP2GO attachment sender"),
    .package = "CoAirSensor"
  )

  expect_error(
    qualtrics_generate_monthly_report(
      upload_root_folder = root, send_email = TRUE, current_date = as.Date("2026-04-18"),
      smtp_api = "monthly-smtp-mock-token", smtp_sender = "reports@example.test"
    ),
    "^Synthetic April render failure$"
  )
  expect_identical(rendered_paths, fixture$report_path)
  expect_length(external_calls, 0L)
  expect_false(file.exists(fixture$report_path))
  expect_identical(list.files(root, recursive = TRUE, full.names = TRUE, all.files = TRUE), original_paths)
  expect_identical(tools::md5sum(original_paths), original_hashes)
})
