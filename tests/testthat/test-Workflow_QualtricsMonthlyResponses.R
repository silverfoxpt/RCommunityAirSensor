test_that("MQ-I06: monthly retrieval saves the latest response for the standard recipient email", {
  selected_root <- withr::local_tempdir()
  default_root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = default_root)
  for (root in c(selected_root, default_root)) {
    dir.create(file.path(root, "CSV", "Exports"), recursive = TRUE)
  }

  april_survey <- "SV_MQApril2026"
  may_survey <- "SV_MQMayNew2026"
  decoy_survey <- "SV_MQDefault2026"
  response_name <- "Qualtrics_Monthly_Response_monthOf_2026-04-01.csv"
  questions_name <- "QuestionDescription_monthOf_2026-04-01.csv"
  selected_log <- file.path(selected_root, "CSV", "Exports", "QualtricsMonthlyLog.csv")
  default_log <- file.path(default_root, "CSV", "Exports", "QualtricsMonthlyLog.csv")
  fixture_log <- data.frame(
    OriginDate = c("2026-05-01", "2026-05-01", "2026-04-01", "2026-04-01"),
    Action = rep(c("CreateSurvey", "SendSurvey"), 2L),
    SaveData = rep(c(may_survey, april_survey), each = 2L)
  )
  utils::write.csv(fixture_log, selected_log, row.names = FALSE)
  utils::write.csv(data.frame(
    OriginDate = rep("2026-04-01", 2L),
    Action = c("CreateSurvey", "SendSurvey"),
    SaveData = rep(decoy_survey, 2L)
  ), default_log, row.names = FALSE)

  default_exports <- file.path(default_root, "CSV", "Qualtrics", "Monthly")
  dir.create(default_exports, recursive = TRUE)
  writeLines(c("ResponseId,RecipientEmail", "R_MQDefault2026,decoy@example.test"),
             file.path(default_exports, response_name))
  writeLines(c("qname,description", "Q1,Decoy question"), file.path(default_exports, questions_name))
  decoy_paths <- list.files(default_root, recursive = TRUE, full.names = TRUE)
  decoy_hashes <- tools::md5sum(decoy_paths)

  analyst <- "analyst@example.test"
  responses <- tibble::tibble(
    RecordedDate = as.POSIXct(c("2026-04-18 10:00:00", "2026-04-18 11:00:00", "2026-04-18 09:00:00"), tz = "UTC"),
    ResponseId = c("R_MQTen2026", "R_MQEleven2026", "R_MQNine2026"),
    RecipientEmail = rep(analyst, 3L),
    Q1 = c("Online", "Offline", "Tracking problem")
  )
  question_map <- data.frame(
    qname = c("RecordedDate", "ResponseId", "RecipientEmail", "Q1"),
    description = c("Recorded Date", "Response ID", "Recipient Email", "What is the monitor status?"),
    main = c("Recorded Date", "Response ID", "Recipient Email", "What is the monitor status?"),
    sub = c("", "", "", ""),
    ImportId = c("recordedDate", "_recordId", "recipientEmail", "QID1"),
    timeZone = c("UTC", NA_character_, NA_character_, NA_character_),
    choiceId = NA_character_
  )
  attr(responses, "column_map") <- question_map

  token <- "monthly-mock-token"
  calls <- character()
  credential_args <- NULL
  fetch_args <- NULL
  local_mocked_bindings(
    qualtrics_api_credentials = function(api_key, base_url, install) {
      calls <<- c(calls, "credentials")
      credential_args <<- list(api_key = api_key, base_url = base_url, install = install)
      invisible(NULL)
    },
    fetch_survey = function(surveyID, verbose) {
      calls <<- c(calls, "fetch")
      fetch_args <<- list(surveyID = surveyID, verbose = verbose)
      responses
    },
    .package = "qualtRics"
  )

  result <- qualtrics_retrieve_monthly_response(upload_root_folder = selected_root, qualtrics_api_key = token,
                                               current_date = as.Date("2026-04-18"))

  expect_identical(calls, c("credentials", "fetch"))
  expect_identical(credential_args, list(api_key = token, base_url = "usf.az1.qualtrics.com", install = FALSE))
  expect_identical(fetch_args, list(surveyID = april_survey, verbose = FALSE))
  selected_exports <- file.path(selected_root, "CSV", "Qualtrics", "Monthly")
  response_path <- file.path(selected_exports, response_name)
  questions_path <- file.path(selected_exports, questions_name)
  expect_identical(result, list(main = response_path, question_desc = questions_path))
  expect_setequal(list.files(selected_exports), c(response_name, questions_name))
  expect_identical(utils::read.csv(response_path), data.frame(
    RecordedDate = "2026-04-18 11:00:00", ResponseId = "R_MQEleven2026", RecipientEmail = analyst, Q1 = "Offline"
  ))
  expect_identical(utils::read.csv(questions_path, colClasses = "character"), question_map)
  expect_identical(utils::read.csv(selected_log), rbind(fixture_log, data.frame(
    OriginDate = rep("2026-04-01", 2L),
    Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(response_name, questions_name)
  )))
  expect_identical(tools::md5sum(list.files(default_root, recursive = TRUE, full.names = TRUE)), decoy_hashes)
})

test_that("MQ-I07: a failed response export preserves the prior monthly exports and log", {
  root <- withr::local_tempdir()
  log_dir <- file.path(root, "CSV", "Exports")
  export_dir <- file.path(root, "CSV", "Qualtrics", "Monthly")
  dir.create(log_dir, recursive = TRUE)
  dir.create(export_dir, recursive = TRUE)

  april_survey <- "SV_MQApril2026"
  response_name <- "Qualtrics_Monthly_Response_monthOf_2026-04-01.csv"
  questions_name <- "QuestionDescription_monthOf_2026-04-01.csv"
  monthly_log <- file.path(log_dir, "QualtricsMonthlyLog.csv")
  utils::write.csv(data.frame(
    OriginDate = rep("2026-04-01", 4L),
    Action = c("CreateSurvey", "SendSurvey", "RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(april_survey, april_survey, response_name, questions_name)
  ), monthly_log, row.names = FALSE)
  writeLines(c("RecordedDate,ResponseId,RecipientEmail,Q1",
               "2026-04-18 09:00:00,R_MQNine2026,analyst@example.test,Offline"),
             file.path(export_dir, response_name))
  writeLines(c("qname,description", "Q1,What is the monitor status?"), file.path(export_dir, questions_name))

  paths <- list.files(root, recursive = TRUE, full.names = TRUE)
  original_hashes <- tools::md5sum(paths)
  calls <- character()
  install_credentials <- NULL
  fetched_survey <- NULL
  export_error <- "Qualtrics failed to return a progress ID for your download request"
  local_mocked_bindings(
    qualtrics_api_credentials = function(api_key, base_url, install) {
      calls <<- c(calls, "credentials")
      install_credentials <<- install
      invisible(NULL)
    },
    fetch_survey = function(surveyID, verbose) {
      calls <<- c(calls, "fetch")
      fetched_survey <<- surveyID
      rlang::abort(c(export_error, "Please re-run your query."))
    },
    .package = "qualtRics"
  )

  expect_error(
    qualtrics_retrieve_monthly_response(upload_root_folder = root, qualtrics_api_key = "monthly-mock-token",
                                       current_date = as.Date("2026-04-18")),
    export_error, class = "rlang_error"
  )
  expect_identical(calls, c("credentials", "fetch"))
  expect_identical(install_credentials, FALSE)
  expect_identical(fetched_survey, april_survey)
  expect_identical(list.files(root, recursive = TRUE, full.names = TRUE), paths)
  expect_identical(tools::md5sum(paths), original_hashes)
})

test_that("MQ-I08: the historical report uses the newly retrieved April data", {
  selected_root <- withr::local_tempdir()
  default_root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = default_root, REPORT_TEMPLATE_FOLDER = "")
  local_mocked_bindings(Sys.Date = function() as.Date("2026-05-18"), .package = "base")

  csv <- file.path(selected_root, "CSV")
  export_dir <- file.path(csv, "Qualtrics", "Monthly")
  for (folder in c(file.path(csv, "Imports"), file.path(csv, "Exports"), export_dir)) {
    dir.create(folder, recursive = TRUE)
  }
  write_snapshot <- function(root, month, device_id, site_code, site_name) {
    snapshot <- file.path(root, "CSV", "QATimeshift", paste0("CAMNMonitorTracking_", month, ".xlsx"))
    dir.create(dirname(snapshot), recursive = TRUE, showWarnings = FALSE)
    workbook <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(workbook, "MonitorStatus")
    openxlsx::writeData(workbook, "MonitorStatus", data.frame(
      Label = paste0("PA-", site_code), Type = "PurpleAir", `Hardware ID` = paste0("HW-", site_code),
      `API ID` = device_id, `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = site_code,
      `Deployed Site Location` = site_name, `Data Sharing Setting` = "public", Owner = "Test Owner",
      check.names = FALSE
    ), startRow = 2L)
    openxlsx::saveWorkbook(workbook, snapshot)
    snapshot
  }
  april_snapshot <- write_snapshot(selected_root, "2026-04-01", "555901", "APR", "April site")
  may_snapshot <- write_snapshot(selected_root, "2026-05-01", "555902", "MAY", "May site")
  decoy_snapshot <- write_snapshot(default_root, "2026-04-01", "555903", "DEC", "Decoy site")

  analyst <- "analyst@example.test"
  roster <- file.path(csv, "Imports", "MainPersonnel.csv")
  questions <- file.path(csv, "Imports", "MonthlyUpdateQuestion.csv")
  tracker <- file.path(csv, "Imports", "UnresolvedMonitor.csv")
  writeLines(c("FirstName,LastName,Email,Role", paste0("Taylor,Chen,", analyst, ",Analyst")), roster)
  writeLines(c("QuestionID,SensorType,QuestionTag,QuestionColumnName,NotNormalAnswer",
               "QID1,PurpleAir,PATQuestion1,Site Check,"), questions)
  writeLines(c("OriginDate,DeviceID,SiteName,Reason,Resolved", "2026-03-01,555901,April site,HealthFail,No"), tracker)

  april_survey <- "SV_MQApril2026"
  may_survey <- "SV_MQMayNew2026"
  stale_response_name <- "OlderAprilResponse.csv"
  stale_response <- file.path(export_dir, stale_response_name)
  writeLines(c("RecipientEmail,EndDate,PATQuestion1_1,Unresolve_3,UnresolveNotes_3",
               paste0(analyst, ",2026-04-18 09:00:00,Offline,No,Earlier follow-up")), stale_response)
  monthly_log <- file.path(csv, "Exports", "QualtricsMonthlyLog.csv")
  log_before <- data.frame(
    OriginDate = c(rep("2026-04-01", 3L), rep("2026-05-01", 2L)),
    Action = c("CreateSurvey", "SendSurvey", "RetrieveResponse", "CreateSurvey", "SendSurvey"),
    SaveData = c(april_survey, april_survey, stale_response_name, may_survey, may_survey)
  )
  utils::write.csv(log_before, monthly_log, row.names = FALSE)
  preserved_inputs <- c(april_snapshot, may_snapshot, decoy_snapshot, roster, questions, tracker, stale_response)
  input_hashes <- tools::md5sum(preserved_inputs)

  submitted_at <- as.POSIXct("2026-04-18 11:00:00", tz = "UTC")
  response <- tibble::tibble(
    RecordedDate = submitted_at, EndDate = submitted_at, ResponseId = "R_MQEleven2026", RecipientEmail = analyst,
    PATQuestion1_1 = "Online", Unresolve_3 = "Yes", UnresolveNotes_3 = "Reconnected at site"
  )
  question_text <- c("Recorded Date", "End Date", "Response ID", "Recipient Email", "Site Check",
                     "Is the issue resolved?", "Follow-up notes")
  attr(response, "column_map") <- data.frame(
    qname = c("RecordedDate", "EndDate", "ResponseId", "RecipientEmail", "PATQuestion1_1", "Unresolve_3", "UnresolveNotes_3"),
    description = question_text,
    main = question_text,
    sub = c("", "", "", "", "555901, PurpleAir, April site", rep("2026-03-01, 555901, April site, HealthFail", 2L)),
    ImportId = c("recordedDate", "endDate", "_recordId", "recipientEmail", "QID1_1", "QID66_3", "QID67_3"),
    timeZone = c("UTC", "UTC", rep(NA_character_, 5L)),
    choiceId = c(rep(NA_character_, 4L), "1", "3", "3")
  )
  calls <- character()
  local_mocked_bindings(
    qualtrics_api_credentials = function(api_key, base_url, install) {
      calls <<- c(calls, "credentials")
      invisible(NULL)
    },
    fetch_survey = function(surveyID, verbose) {
      calls <<- c(calls, surveyID)
      response
    },
    .package = "qualtRics"
  )
  rendering <- list()
  placeholder <- charToRaw("Offline renderer fixture for MQ-I08")
  local_mocked_bindings(
    render_report_template = function(template_path, params, output_file) {
      rendering[[length(rendering) + 1L]] <<- list(params = params, path = output_file)
      writeBin(placeholder, output_file)
    },
    send_email_smtp2go_attachment = function(...) stop("Unexpected SMTP2GO call during the historical report"),
    .package = "CoAirSensor"
  )

  april_date <- as.Date("2026-04-18")
  qualtrics_retrieve_monthly_response(upload_root_folder = selected_root, qualtrics_api_key = "monthly-mock-token",
                                     current_date = april_date)
  qualtrics_generate_monthly_report(upload_root_folder = selected_root, send_email = FALSE, current_date = april_date)

  expect_identical(calls, c("credentials", april_survey))
  expect_length(rendering, 1L)
  report_path <- file.path(export_dir, "Reports", "DataQAReport - 2026-04-01.pdf")
  expect_identical(rendering[[1L]]$path, report_path)
  expect_identical(readBin(report_path, "raw", n = file.info(report_path)$size), placeholder)
  report <- rendering[[1L]]$params$myData
  expect_identical(report$RawResponses$ResponseId, "R_MQEleven2026")
  expect_identical(report$PersonnelInfo[c("Email", "Submitted")], tibble::tibble(Email = analyst, Submitted = "Yes"))
  expect_identical(report$Monitors[c("DeviceID", "SiteName", "PATQuestion1")], tibble::tibble(
    DeviceID = "555901", SiteName = "April site", PATQuestion1 = "Online"
  ))
  expect_identical(report$UnresolvedNotes[c("OriginDate", "DeviceID", "Reason", "Resolved", "Notes")], tibble::tibble(
    OriginDate = "2026-03-01", DeviceID = "555901", Reason = "HealthFail", Resolved = "Yes", Notes = "Reconnected at site"
  ))
  expect_identical(utils::read.csv(monthly_log), rbind(log_before, data.frame(
    OriginDate = rep("2026-04-01", 2L),
    Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c("Qualtrics_Monthly_Response_monthOf_2026-04-01.csv", "QuestionDescription_monthOf_2026-04-01.csv")
  )))
  expect_identical(tools::md5sum(preserved_inputs), input_hashes)
  expect_identical(list.files(default_root, recursive = TRUE, full.names = TRUE), decoy_snapshot)
})

test_that("MQ-I09: a missing historical question file stops the monthly report", {
  # REQ-F20-002 and REQ-F04-002 require the selected period's saved inputs
  # under the selected root. The matching decoy file exposes a fallback.
  selected_root <- withr::local_tempdir()
  default_root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = default_root, REPORT_TEMPLATE_FOLDER = "")
  local_mocked_bindings(Sys.Date = function() as.Date("2026-05-18"), .package = "base")

  selected_csv <- file.path(selected_root, "CSV")
  monthly_exports <- file.path("CSV", "Qualtrics", "Monthly")
  selected_exports <- file.path(selected_root, monthly_exports)
  default_exports <- file.path(default_root, monthly_exports)
  for (folder in c(selected_exports, default_exports, file.path(selected_csv, c("Exports", "Imports", "QATimeshift")))) {
    dir.create(folder, recursive = TRUE)
  }

  response_name <- "Qualtrics_Monthly_Response_monthOf_2026-04-01.csv"
  questions_name <- "QuestionDescription_monthOf_2026-04-01.csv"
  missing_questions <- file.path(selected_exports, questions_name)
  utils::write.csv(data.frame(
    OriginDate = rep("2026-04-01", 2L),
    Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(response_name, questions_name)
  ), file.path(selected_csv, "Exports", "QualtricsMonthlyLog.csv"), row.names = FALSE)
  writeLines(c("ResponseId,RecipientEmail,EndDate,PATQuestion1_1",
               "R_MQApril2026,analyst@example.test,2026-04-18 11:00:00,Online"),
             file.path(selected_exports, response_name))
  utils::write.csv(data.frame(
    qname = "PATQuestion1_1", description = "Site Check", main = "Site Check",
    sub = "555903, PurpleAir, Decoy site", ImportId = "QID1_1", timeZone = NA_character_, choiceId = "1"
  ), file.path(default_exports, questions_name), row.names = FALSE)
  writeLines(c("OriginDate,DeviceID,SiteName,Reason,Resolved", "2026-03-01,555901,April site,HealthFail,No"),
             file.path(selected_csv, "Imports", "UnresolvedMonitor.csv"))

  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::writeData(workbook, "MonitorStatus", data.frame(
    Label = "PA-APR", Type = "PurpleAir", `API ID` = "555901", `Dashboard/API Organization ID` = "TESTORG",
    `Location Short Code` = "APR", `Deployed Site Location` = "April site", `Data Sharing Setting` = "public",
    check.names = FALSE
  ), startRow = 2L)
  openxlsx::saveWorkbook(workbook, file.path(selected_csv, "QATimeshift", "CAMNMonitorTracking_2026-04-01.xlsx"))

  paths <- list.files(c(selected_root, default_root), all.files = TRUE, recursive = TRUE, full.names = TRUE)
  hashes <- tools::md5sum(paths)
  calls <- character()
  unexpected_call <- function(boundary) {
    calls <<- c(calls, boundary)
    stop("Unexpected call to ", boundary, call. = FALSE)
  }
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) unexpected_call("Qualtrics credentials"),
    fetch_survey = function(...) unexpected_call("Qualtrics export"),
    .package = "qualtRics"
  )
  local_mocked_bindings(
    req_perform = function(...) unexpected_call("HTTP"),
    .package = "httr2"
  )
  local_mocked_bindings(
    render_report_template = function(...) unexpected_call("renderer"),
    send_email_smtp2go_attachment = function(...) unexpected_call("SMTP2GO"),
    .package = "CoAirSensor"
  )

  expect_error(
    qualtrics_generate_monthly_report(
      upload_root_folder = selected_root, current_date = as.Date("2026-04-18"),
      send_email = TRUE, smtp_api = "monthly-mock-token", smtp_sender = "maintainer@example.test"
    ),
    paste0("file not found: ", missing_questions), fixed = TRUE
  )
  expect_length(calls, 0L)
  expect_identical(list.files(c(selected_root, default_root), all.files = TRUE, recursive = TRUE, full.names = TRUE), paths)
  expect_identical(tools::md5sum(paths), hashes)
  expect_false(dir.exists(file.path(selected_exports, "Reports")))
})

test_that("MQ-I10: the current report retains open issues and adds one starred health issue", {
  # REQ-F02-001, REQ-F20-003, and REQ-F20-001 specify the carry-forward,
  # literal asterisk, and PDF-only logging behavior.
  root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), REPORT_TEMPLATE_FOLDER = "")
  local_mocked_bindings(Sys.Date = function() as.Date("2026-05-18"), .package = "base")

  csv <- file.path(root, "CSV")
  imports <- file.path(csv, "Imports")
  exports <- file.path(csv, "Qualtrics", "Monthly")
  for (folder in c(imports, exports, file.path(csv, c("Exports", "QATimeshift")))) {
    dir.create(folder, recursive = TRUE)
  }
  response_path <- file.path(exports, "Qualtrics_Monthly_Response_monthOf_2026-05-01.csv")
  questions_path <- file.path(exports, "QuestionDescription_monthOf_2026-05-01.csv")
  monthly_log <- file.path(csv, "Exports", "QualtricsMonthlyLog.csv")
  tracker <- file.path(imports, "UnresolvedMonitor.csv")
  roster <- file.path(imports, "MainPersonnel.csv")
  shortlist <- file.path(imports, "MonthlyUpdateQuestion.csv")
  snapshot <- file.path(csv, "QATimeshift", "CAMNMonitorTracking_2026-05-01.xlsx")

  utils::write.csv(data.frame(
    OriginDate = rep("2026-05-01", 2L), Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = basename(c(response_path, questions_path))
  ), monthly_log, row.names = FALSE)
  writeLines(c("FirstName,LastName,Email,Role", "Taylor,Chen,analyst@example.test,Analyst"), roster)
  writeLines(c("OriginDate,DeviceID,SiteName,Reason,Resolved", "2026-04-01,555901,April site,TrackingFail,No"), tracker)

  tags <- c("PATQuestion1", "PAHQuestion1", "PADQuestion1", "CTQuestion1", "CHQuestion1", "CDQuestion1")
  question_ids <- c("QID1", "QID15", "QID23", "QID30", "QID35", "QID49")
  question_labels <- c("Site Check", "Wi-Fi", "Data Files", "Site Check", "Overall Status", "Data Files")
  utils::write.csv(data.frame(
    QuestionID = question_ids, SensorType = rep(c("PurpleAir", "Clarity"), each = 3L),
    QuestionTag = tags, QuestionColumnName = question_labels, NotNormalAnswer = ""
  ), shortlist, row.names = FALSE)
  utils::write.csv(data.frame(
    ResponseId = "R_MQMay2026", RecipientEmail = "analyst@example.test", EndDate = "2026-05-18 11:00:00",
    PATQuestion1_1 = "No", PAHQuestion1_1 = "Weak Wi-Fi (*)", PADQuestion1_1 = "No",
    CTQuestion1_2 = "No", CHQuestion1_2 = "Healthy", CDQuestion1_2 = "No",
    Unresolve_3 = "No", UnresolveNotes_3 = "Site visit still pending"
  ), response_path, row.names = FALSE)
  matrix_rows <- rep(c("1", "2"), each = 3L)
  descriptions <- c("Response ID", "Recipient Email", "End Date", question_labels,
                    "Is the issue resolved?", "Follow-up notes")
  utils::write.csv(data.frame(
    qname = c("ResponseId", "RecipientEmail", "EndDate", paste(tags, matrix_rows, sep = "_"),
              "Unresolve_3", "UnresolveNotes_3"),
    description = descriptions, main = descriptions,
    sub = c(rep("", 3L), rep("555902, PurpleAir, May site", 3L), rep("CL-MAY, Clarity, Clarity site", 3L),
            rep("2026-04-01, 555901, April site, TrackingFail", 2L)),
    ImportId = c("_recordId", "recipientEmail", "endDate", paste(question_ids, matrix_rows, sep = "_"),
                 "QID66_3", "QID67_3"),
    timeZone = c(NA_character_, NA_character_, "UTC", rep(NA_character_, 8L)),
    choiceId = c(rep(NA_character_, 3L), matrix_rows, "3", "3")
  ), questions_path, row.names = FALSE)

  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::writeData(workbook, "MonitorStatus", data.frame(
    Label = c("PA-MAY", "CN-MAY"), Type = c("PurpleAir", "Clarity"), `API ID` = c("555902", "CL-MAY"),
    `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = c("MAY", "CLR"),
    `Deployed Site Location` = c("May site", "Clarity site"), `Data Sharing Setting` = "public",
    check.names = FALSE
  ), startRow = 2L)
  openxlsx::saveWorkbook(workbook, snapshot)

  inputs <- c(monthly_log, response_path, questions_path, snapshot, roster, shortlist)
  original_hashes <- tools::md5sum(inputs)
  calls <- character()
  unexpected_call <- function(boundary) {
    calls <<- c(calls, boundary)
    stop("Unexpected call to ", boundary, call. = FALSE)
  }
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) unexpected_call("Qualtrics credentials"),
    fetch_survey = function(...) unexpected_call("Qualtrics export"),
    .package = "qualtRics"
  )
  local_mocked_bindings(req_perform = function(...) unexpected_call("HTTP"), .package = "httr2")
  rendering <- list()
  placeholder <- charToRaw("Offline renderer fixture for MQ-I10")
  local_mocked_bindings(
    render_report_template = function(template_path, params, output_file) {
      rendering[[length(rendering) + 1L]] <<- list(params = params, path = output_file)
      writeBin(placeholder, output_file)
    },
    send_email_smtp2go_attachment = function(...) unexpected_call("SMTP2GO"),
    .package = "CoAirSensor"
  )

  qualtrics_generate_monthly_report(upload_root_folder = root, send_email = FALSE, current_date = as.Date("2026-05-18"))

  expect_length(rendering, 1L)
  report_path <- file.path(exports, "Reports", "DataQAReport - 2026-05-01.pdf")
  expect_identical(rendering[[1L]]$path, report_path)
  expect_identical(readBin(report_path, "raw", n = file.info(report_path)$size), placeholder)
  report <- rendering[[1L]]$params$myData
  expect_identical(report$RawResponses$ResponseId, "R_MQMay2026")
  expect_identical(report$UnresolvedNotes[c("OriginDate", "DeviceID", "Reason", "Resolved", "Notes")], tibble::tibble(
    OriginDate = "2026-04-01", DeviceID = "555901", Reason = "TrackingFail",
    Resolved = "No", Notes = "Site visit still pending"
  ))
  updated_tracker <- utils::read.csv(tracker, colClasses = "character")
  expect_identical(dplyr::arrange(updated_tracker, OriginDate), data.frame(
    OriginDate = c("2026-04-01", "2026-05-01"), DeviceID = c("555901", "555902"),
    SiteName = c("April site", "May site"), Reason = c("TrackingFail", "HealthFail"), Resolved = c("No", "No")
  ))
  expect_identical(tools::md5sum(inputs), original_hashes)
  expect_length(calls, 0L)
})
