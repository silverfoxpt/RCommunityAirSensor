test_that("MQ-B01: the May invitation identifies the May review and survey", {
  # REQ-MQ-005. SOP F1c v5 pairs the current-month invitation with a
  # review of the previous month's measurements. The API exposes the
  # invitation subject and survey ID in the distribution request.
  root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), TZ = "UTC")
  review_date <- as.Date("2026-05-04")
  review_time <- as.POSIXct("2026-05-04 12:00:00", tz = "UTC")
  local_mocked_bindings(Sys.Date = function() review_date, Sys.time = function() review_time, .package = "base")

  imports <- file.path(root, "CSV", "Imports")
  exports <- file.path(root, "CSV", "Exports")
  dir.create(imports, recursive = TRUE)
  dir.create(exports, recursive = TRUE)
  analyst <- "analyst@example.test"
  roster <- file.path(imports, "MainPersonnel.csv")
  writeLines(c("FirstName,LastName,Email,Role", paste("Taylor,Chen", analyst, "Analyst", sep = ",")), roster)
  roster_hash <- tools::md5sum(roster)

  april_survey <- "SV_R2cM712V"
  may_survey <- "SV_N7dF396X"
  monthly_log <- file.path(exports, "QualtricsMonthlyLog.csv")
  original_entries <- data.frame(OriginDate = c("2026-04-01", "2026-05-01"), Action = "CreateSurvey",
                                 SaveData = c(april_survey, may_survey))
  utils::write.csv(original_entries, monthly_log, row.names = FALSE)
  original_log <- tools::md5sum(monthly_log)

  origin <- "https://usf.az1.qualtrics.com"
  token <- "monthly-acceptance-mock-token"
  directory_id <- "POOL_MQAcceptance"
  library_id <- "UR_MQAcceptance"
  message_id <- "MS_MQAcceptance"
  mailing_list <- "CG_MQMayList"
  distribution_id <- "EMD_MQMayInvitation"
  list_url <- paste0(origin, "/API/v3/directories/", directory_id, "/mailinglists")
  routes <- c(list = list_url, contact = paste0(list_url, "/", mailing_list, "/contacts"),
              distribution = paste0(origin, "/API/v3/distributions"))
  ids <- c(list = mailing_list, contact = "CID_MQAnalyst", distribution = distribution_id)
  requests <- list()
  log_at_distribution <- NULL
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    route <- names(routes)[match(url, routes)]
    if (is.na(route) || route %in% names(requests) || !identical(req$method, "POST") ||
        !identical(req$headers[["X-API-TOKEN"]], token)) {
      stop("Unexpected monthly invitation request: ", req$method, " ", url, call. = FALSE)
    }
    wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
    requests[[route]] <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
    if (identical(route, "distribution")) log_at_distribution <<- tools::md5sum(monthly_log)
    reply <- list(result = list(id = ids[[route]]), meta = list(
      httpStatus = "200 - OK", requestId = sprintf("00000000-0000-4000-8000-%012d", length(requests))
    ))
    httr2::response(status_code = 200L, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  qualtrics_send_monthly_survey(current_date = review_date, qualtrics_api_key = token, directory_id = directory_id,
                                library_id = library_id, message_id = message_id, base_url = origin, upload_root_folder = root)

  expect_identical(names(requests), names(routes))
  expect_identical(requests$contact$email, analyst)
  invitation <- requests$distribution
  cat("MQ-B01 invitation subject:", invitation$header$subject, "\n")
  cat("MQ-B01 invitation survey:", invitation$surveyLink$surveyId, "\n")
  expect_identical(invitation$recipients$mailingListId, mailing_list)
  expect_identical(invitation$surveyLink$surveyId, may_survey)
  may_formats <- c("May(?:[[:space:],.-]+[0-9]{1,2})?[[:space:],.-]+2026", "2026[[:space:],.-]+May",
                   "2026[-/.]0?5", "0?5[-/.]2026")
  expect_match(invitation$header$subject, paste0("\\b(?:", paste(may_formats, collapse = "|"), ")\\b"),
               ignore.case = TRUE, perl = TRUE)
  expect_identical(log_at_distribution, original_log)
  logged_entries <- utils::read.csv(monthly_log)
  expect_identical(head(logged_entries, nrow(original_entries)), original_entries)
  send_entry <- logged_entries[-seq_len(nrow(original_entries)), c("OriginDate", "Action")]
  rownames(send_entry) <- NULL
  expect_identical(send_entry, data.frame(OriginDate = "2026-05-01", Action = "SendSurvey"))
  expect_identical(tools::md5sum(roster), roster_hash)
})

test_that("MQ-B02: the PurpleAir checklist includes each eligible device at a shared site", {
  # REQ-MQ-006. SOP F1c v5, section B, requires the checklist to cover
  # each public PurpleAir II by its 4-to-6-digit sensor index.
  review_date <- as.Date("2026-05-18")
  local_mocked_bindings(Sys.Date = function() review_date, .package = "base")
  public_ids <- c("1234", "654321")
  variants <- list(public = public_ids, mixed = c(public_ids, "34567"))

  check_checklist <- function(variant, device_ids) {
    root <- withr::local_tempdir()
    records <- withr::local_tempdir()
    withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), RECORDS_ROOT_FOLDER = records)
    imports <- file.path(root, "CSV", "Imports")
    exports <- file.path(root, "CSV", "Exports")
    dir.create(imports, recursive = TRUE)
    dir.create(exports, recursive = TRUE)
    shortlist <- file.path(imports, "MonthlyUpdateQuestion.csv")
    tracker <- file.path(imports, "UnresolvedMonitor.csv")
    update_log <- file.path(exports, "QualtricsUpdateLog.csv")
    source_workbook <- file.path(records, "CAMNMonitorTracking.xlsx")
    snapshot <- file.path(root, "CSV", "QATimeshift", "CAMNMonitorTracking_2026-05-01.xlsx")
    writeLines(c("QuestionID,SensorType", "QID1,PurpleAir"), shortlist)
    writeLines("OriginDate,DeviceID,SiteName,Reason,Resolved", tracker)
    writeLines("OriginDate,Action", update_log)

    monitors <- data.frame(
      Label = paste0("PA-", device_ids), Type = "PurpleAir", `Hardware ID` = paste0("HW-", device_ids),
      `API ID` = device_ids, `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = "SHR",
      `Deployed Site Location` = "Shared site", `Data Sharing Setting` = ifelse(device_ids %in% public_ids, "public", "private"),
      Owner = "Test Owner", check.names = FALSE
    )
    hosts <- data.frame(
      `Long Name of Location` = "Shared site", `Dashboard/Map Location Name` = "SHR", `Short Code` = "SHR",
      `Host Contact Person` = "Test Host", `Host Title` = "Host", Email = "host@example.test",
      Cellphone = "000-000-0000", check.names = FALSE
    )
    workbook <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(workbook, "MonitorStatus")
    openxlsx::addWorksheet(workbook, "SitesAndHosts")
    openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
    openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2L)
    openxlsx::saveWorkbook(workbook, source_workbook)
    inputs <- c(source_workbook, shortlist, tracker)
    original_hashes <- tools::md5sum(inputs)
    original_update_log <- tools::md5sum(update_log)

    survey_id <- "SV_MQPublicChecklist"
    token <- "monthly-checklist-mock-token"
    home_host <- "https://usf.az1.qualtrics.com"
    proxy_host <- "https://iad1.qualtrics.com"
    titles <- c(QID1 = "Check monitor tracking", QID66 = "Is the issue resolved?", QID67 = "Issue follow-up")
    question_paths <- paste0("/API/v3/survey-definitions/", survey_id, "/questions/", names(titles))
    calls <- character()
    updates <- list()
    log_hashes_at_update <- character()
    httr2::local_mocked_responses(function(req) {
      url <- as.character(req$url)
      path <- sub("^https://(usf[.]az1|iad1)[.]qualtrics[.]com", "", url)
      question_id <- names(titles)[match(path, question_paths)]
      if (is.na(question_id) || !req$method %in% c("GET", "PUT") ||
          !identical(req$headers[["X-API-TOKEN"]], token)) {
        stop("Unexpected checklist request: ", req$method, " ", url, call. = FALSE)
      }
      calls <<- c(calls, paste(req$method, question_id))
      reply <- list(meta = list(httpStatus = "200 - OK",
                                requestId = sprintf("00000000-0000-4000-8000-%012d", length(calls))))
      if (req$method == "GET") {
        reply$result <- list(
          QuestionID = question_id, QuestionText = titles[[question_id]], QuestionDescription = titles[[question_id]],
          DataExportTag = paste0("QA_", question_id), QuestionType = "Matrix", Selector = "Bipolar", SubSelector = "DL",
          Configuration = list(QuestionDescriptionOption = "UseText"),
          Choices = list("8" = list(Display = "Retired row")), ChoiceOrder = list("8"), NextChoiceId = 9L,
          Answers = list("4" = list(Display = "Confirmed"), "7" = list(Display = "Follow up")),
          AnswerOrder = list("7", "4"), NextAnswerId = 8L
        )
      } else {
        wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
        updates[[question_id]] <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
        log_hashes_at_update <<- c(log_hashes_at_update, unname(tools::md5sum(update_log)))
      }
      if (startsWith(url, proxy_host)) reply$meta$notice <- paste("Request proxied to", home_host)
      httr2::response(status_code = 200L, url = url, headers = list("Content-Type" = "application/json"),
                      body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
    })

    suppressMessages(qualtrics_update_monthly_template_survey(qualtrics_api_key = token, surveyId = survey_id,
                                                             upload_root_folder = root))

    cat("MQ-B02", variant, "requests:", paste(calls, collapse = ", "), "\n")
    expect_identical(sum(calls == "PUT QID1"), 1L, info = variant)
    choices <- updates$QID1$Choices
    choice_order <- as.character(unlist(updates$QID1$ChoiceOrder, use.names = FALSE))
    expect_identical(sort(choice_order), sort(names(choices)), info = variant)
    labels <- vapply(choices[choice_order], function(choice) choice$Display, character(1))
    cat("MQ-B02", variant, "checklist rows:", paste(labels, collapse = " | "), "\n")
    displayed_ids <- regmatches(labels, gregexpr("(?<![0-9])[0-9]{4,6}(?![0-9])", labels, perl = TRUE))
    expect_identical(unname(lengths(displayed_ids)), rep(1L, length(public_ids)), info = variant)
    expect_identical(sort(unlist(displayed_ids, use.names = FALSE)), public_ids, info = variant)
    expect_true(all(log_hashes_at_update == unname(original_update_log)), info = variant)
    expect_identical(utils::read.csv(update_log),
                     data.frame(OriginDate = "2026-05-18", Action = "UpdateMonthlyTemplate"), info = variant)
    expect_identical(unname(tools::md5sum(snapshot)), unname(original_hashes[[source_workbook]]), info = variant)
    expect_identical(tools::md5sum(inputs), original_hashes, info = variant)
  }

  for (variant in names(variants)) {
    check_checklist(variant, variants[[variant]])
  }
})

test_that("MQ-B03: each prior issue keeps its own resolution and follow-up note", {
  # REQ-MQ-007. SOP F1c v5, section D, requires a separate disposition
  # and note for each occurrence, including the earlier resolved issue.
  root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), TZ = "UTC",
                     QUALTRICS_API_KEY = "monthly-issue-mock-token", QUALTRICS_BASE_URL = "monthly.example.test")
  review_date <- as.Date("2026-05-18")
  local_mocked_bindings(Sys.Date = function() review_date, .package = "base")
  csv <- file.path(root, "CSV")
  imports <- file.path(csv, "Imports")
  logs <- file.path(csv, "Exports")
  snapshots <- file.path(csv, "QATimeshift")
  for (directory in c(imports, logs, snapshots)) dir.create(directory, recursive = TRUE)

  monthly_log <- file.path(logs, "QualtricsMonthlyLog.csv")
  tracker <- file.path(imports, "UnresolvedMonitor.csv")
  roster <- file.path(imports, "MainPersonnel.csv")
  shortlist <- file.path(imports, "MonthlyUpdateQuestion.csv")
  snapshot <- file.path(snapshots, "CAMNMonitorTracking_2026-05-01.xlsx")
  survey_id <- "SV_MQMayIssueReview"
  initial_entries <- data.frame(
    OriginDate = rep("2026-05-01", 2L), Action = c("CreateSurvey", "SendSurvey"), SaveData = survey_id
  )
  utils::write.csv(initial_entries, monthly_log, row.names = FALSE)
  writeLines(c("OriginDate,DeviceID,SiteName,Reason,Resolved",
               "2026-03-01,1234,Shared site,HealthFail,No",
               "2026-04-01,1234,Shared site,HealthFail,No",
               "2026-04-01,1234,Shared site,DataArchiveFail,No"), tracker)
  writeLines(c("FirstName,LastName,Email,Role", "Taylor,Chen,analyst@example.test,Analyst"), roster)
  writeLines(c("QuestionID,SensorType,QuestionTag,QuestionColumnName,NotNormalAnswer",
               "QID1,PurpleAir,PATQuestion1,Site Check,"), shortlist)
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::writeData(workbook, "MonitorStatus", data.frame(
    Label = "PA-SHR", Type = "PurpleAir", `API ID` = "1234", `Dashboard/API Organization ID` = "TESTORG",
    `Location Short Code` = "SHR", `Deployed Site Location` = "Shared site", `Data Sharing Setting` = "public",
    check.names = FALSE
  ), startRow = 2L)
  openxlsx::saveWorkbook(workbook, snapshot)
  original_inputs <- c(tracker, roster, shortlist, snapshot)
  original_hashes <- tools::md5sum(original_inputs)

  submitted_at <- as.POSIXct("2026-05-18 11:00:00", tz = "UTC")
  response <- tibble::tibble(
    RecordedDate = submitted_at, EndDate = submitted_at, ResponseId = "R_MQMayIssueReview",
    RecipientEmail = "analyst@example.test", PATQuestion1_1 = "Online",
    Unresolve_10 = "No", Unresolve_8 = "Yes", Unresolve_3 = "No",
    UnresolveNotes_3 = "Maintenance visit still pending", UnresolveNotes_10 = "Archived file check pending",
    UnresolveNotes_8 = "Repeated in April, follow the April record"
  )
  # Vary issue order across the tracker, resolution columns and note columns.
  issue_labels <- c("2026-04-01, 1234, Shared site, DataArchiveFail",
                    "2026-03-01, 1234, Shared site, HealthFail",
                    "2026-04-01, 1234, Shared site, HealthFail")
  question_text <- c("Recorded Date", "End Date", "Response ID", "Recipient Email", "Site Check",
                     rep("Is the issue resolved?", 3L), rep("Follow-up notes", 3L))
  attr(response, "column_map") <- data.frame(
    qname = names(response), description = question_text, main = question_text,
    sub = c(rep("", 4L), "1234, PurpleAir, Shared site", issue_labels, issue_labels[c(3L, 1L, 2L)]),
    ImportId = c("recordedDate", "endDate", "_recordId", "recipientEmail", "QID1_1",
                 "QID66_10", "QID66_8", "QID66_3", "QID67_3", "QID67_10", "QID67_8"),
    timeZone = c("UTC", "UTC", rep(NA_character_, 9L)),
    choiceId = c(rep(NA_character_, 4L), "1", "10", "8", "3", "3", "10", "8")
  )

  calls <- character()
  local_mocked_bindings(
    qualtrics_api_credentials = function(...) stop("Unexpected credential setup", call. = FALSE),
    fetch_survey = function(surveyID, verbose) {
      calls <<- c(calls, surveyID)
      response
    },
    .package = "qualtRics"
  )
  httr2::local_mocked_responses(function(req) {
    stop("Unexpected request during issue review: ", req$method, " ", req$url, call. = FALSE)
  })

  exports <- file.path(csv, "Qualtrics", "Monthly")
  response_name <- "Qualtrics_Monthly_Response_monthOf_2026-05-01.csv"
  questions_name <- "QuestionDescription_monthOf_2026-05-01.csv"
  saved <- qualtrics_retrieve_monthly_response(upload_root_folder = root, current_date = review_date)
  expect_identical(saved, list(main = file.path(exports, response_name), question_desc = file.path(exports, questions_name)))
  expect_setequal(list.files(exports), c(response_name, questions_name))
  expect_identical(utils::read.csv(monthly_log), rbind(initial_entries, data.frame(
    OriginDate = rep("2026-05-01", 2L), Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = c(response_name, questions_name)
  )))

  saved_hashes <- tools::md5sum(list.files(root, recursive = TRUE, full.names = TRUE))
  report <- qualtrics_concentrate_monthly_data_from_responses(upload_root_folder = root, current_date = review_date)
  expect_identical(calls, survey_id)
  expect_identical(report$RawResponses$ResponseId, "R_MQMayIssueReview")
  expected <- tibble::tibble(
    OriginDate = c("2026-03-01", "2026-04-01", "2026-04-01"), DeviceID = "1234",
    Reason = c("HealthFail", "DataArchiveFail", "HealthFail"), Resolved = c("Yes", "No", "No"),
    Notes = c("Repeated in April, follow the April record", "Archived file check pending", "Maintenance visit still pending")
  )
  notes <- dplyr::arrange(report$UnresolvedNotes[names(expected)], OriginDate, DeviceID, Reason)
  cat("MQ-B03 issue matches:\n")
  cat(paste(notes$OriginDate, notes$DeviceID, notes$Reason, notes$Resolved, notes$Notes, sep = " | "), sep = "\n")
  expect_identical(notes, expected)
  expect_identical(tools::md5sum(list.files(root, recursive = TRUE, full.names = TRUE)), saved_hashes)
  expect_identical(tools::md5sum(original_inputs), original_hashes)
})

test_that("MQ-B04: the issue log may keep resolved rows and the next survey shows open issues", {
  # REQ-MQ-008. Resolved rows may remain in the tracker as a log.
  # Only open occurrences carry forward to the next survey.
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required for the monthly PDF")
  pdf_engine <- Sys.which("pdflatex")
  skip_if(!nzchar(pdf_engine), "pdfTeX is required for the monthly PDF")
  pdf_engine_version <- suppressWarnings(system2(pdf_engine, "--version", stdout = TRUE, stderr = TRUE))
  skip_if(!is.null(attr(pdf_engine_version, "status")), "pdfTeX must be runnable for the monthly PDF")
  cat("MQ-B04 toolchain: rmarkdown", as.character(utils::packageVersion("rmarkdown")),
      "| Pandoc", as.character(rmarkdown::pandoc_version()), "|", pdf_engine_version[[1L]], "\n")

  root <- normalizePath(withr::local_tempdir(), winslash = "/", mustWork = TRUE)
  records <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(UPLOAD_ROOT_FOLDER = withr::local_tempdir(), RECORDS_ROOT_FOLDER = records,
                      REPORT_TEMPLATE_FOLDER = "", TZ = "UTC")
  withr::local_options(list(tinytex.install_packages = FALSE))
  may_date <- as.Date("2026-05-18")
  june_date <- as.Date("2026-06-18")
  workflow_date <- may_date
  local_mocked_bindings(Sys.Date = function() workflow_date, .package = "base")

  csv <- file.path(root, "CSV")
  imports <- file.path(csv, "Imports")
  exports <- file.path(csv, "Qualtrics", "Monthly")
  snapshots <- file.path(csv, "QATimeshift")
  log_dir <- file.path(csv, "Exports")
  for (directory in c(imports, exports, snapshots, log_dir)) dir.create(directory, recursive = TRUE)

  monthly_log <- file.path(log_dir, "QualtricsMonthlyLog.csv")
  update_log <- file.path(log_dir, "QualtricsUpdateLog.csv")
  tracker <- file.path(imports, "UnresolvedMonitor.csv")
  roster <- file.path(imports, "MainPersonnel.csv")
  shortlist_path <- file.path(imports, "MonthlyUpdateQuestion.csv")
  responses_path <- file.path(exports, "Qualtrics_Monthly_Response_monthOf_2026-05-01.csv")
  questions_path <- file.path(exports, "QuestionDescription_monthOf_2026-05-01.csv")
  shortlist <- system.file("extdata", "CSV", "Imports", "MonthlyUpdateQuestion.csv",
                           package = "CoAirSensor", mustWork = TRUE)
  stopifnot(file.copy(shortlist, shortlist_path))
  writeLines(c("FirstName,LastName,Email,Role", "Taylor,Chen,analyst@example.test,Analyst"), roster)
  writeLines(c("OriginDate,DeviceID,SiteName,Reason,Resolved",
               "2026-01-01,1234,Shared site,HealthFail,Yes", "2026-02-01,1234,Shared site,HealthFail,No",
               "2026-03-01,1234,Shared site,HealthFail,No", "2026-04-01,1234,Shared site,HealthFail,No"), tracker)
  writeLines("OriginDate,Action", update_log)
  utils::write.csv(data.frame(
    OriginDate = rep("2026-05-01", 2L), Action = c("RetrieveResponse", "RetrieveQuestionDesc"),
    SaveData = basename(c(responses_path, questions_path))
  ), monthly_log, row.names = FALSE)

  devices <- data.frame(
    Label = c("PA-SHR", "CN-MAY"), Type = c("PurpleAir", "Clarity"), `API ID` = c("1234", "CLMAY001"),
    `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = c("SHR", "MAYC"),
    `Deployed Site Location` = c("Shared site", "Clarity site"), `Data Sharing Setting` = "public", check.names = FALSE
  )
  hosts <- data.frame(
    `Long Name of Location` = devices$`Deployed Site Location`, `Short Code` = devices$`Location Short Code`,
    `Host Contact Person` = "Test Host", Email = "host@example.test", check.names = FALSE
  )
  source_workbook <- file.path(records, "CAMNMonitorTracking.xlsx")
  may_snapshot <- file.path(snapshots, "CAMNMonitorTracking_2026-05-01.xlsx")
  june_snapshot <- file.path(snapshots, "CAMNMonitorTracking_2026-06-01.xlsx")
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::addWorksheet(workbook, "SitesAndHosts")
  openxlsx::writeData(workbook, "MonitorStatus", devices, startRow = 2L)
  openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2L)
  openxlsx::saveWorkbook(workbook, source_workbook)
  stopifnot(file.copy(source_workbook, may_snapshot))

  questions <- utils::read.csv(shortlist_path)
  sensor_row <- match(questions$SensorType, devices$Type)
  stopifnot(!anyNA(sensor_row))
  tags <- paste(questions$QuestionTag, sensor_row, sep = "_")
  answers <- rep("No", nrow(questions))
  answers[grepl("^(PAD|CD)", questions$QuestionTag)] <- "Complete"
  answers[questions$QuestionTag == "PAHQuestion1"] <- "Needs follow-up (*)"
  answers[questions$QuestionTag == "CHQuestion1"] <- "Healthy"
  answers[endsWith(questions$QuestionColumnName, "Notes")] <- "May site check recorded"
  response <- data.frame(
    ResponseId = "R_MQMayCarryForward", RecipientEmail = "analyst@example.test", EndDate = "2026-05-18 11:00:00",
    Unresolve_3 = "Yes", Unresolve_4 = "No", UnresolveNotes_3 = "Repeated in April, follow the April record",
    UnresolveNotes_4 = "Maintenance visit still pending"
  )
  response[tags] <- as.list(answers)
  utils::write.csv(response, responses_path, row.names = FALSE)
  issue_labels <- c("2026-03-01, 1234, Shared site, HealthFail", "2026-04-01, 1234, Shared site, HealthFail")
  descriptions <- c("Response ID", "Recipient Email", "End Date", questions$QuestionColumnName,
                    rep("Is the issue resolved?", 2L), rep("Follow-up notes", 2L))
  utils::write.csv(data.frame(
    qname = c("ResponseId", "RecipientEmail", "EndDate", tags,
              "Unresolve_3", "Unresolve_4", "UnresolveNotes_3", "UnresolveNotes_4"),
    description = descriptions, main = descriptions,
    sub = c(rep("", 3L), paste(devices$`API ID`[sensor_row], devices$Type[sensor_row],
                              devices$`Deployed Site Location`[sensor_row], sep = ", "), rep(issue_labels, 2L)),
    ImportId = c("_recordId", "recipientEmail", "endDate", paste(questions$QuestionID, sensor_row, sep = "_"),
                 "QID66_3", "QID66_4", "QID67_3", "QID67_4"),
    timeZone = c(NA_character_, NA_character_, "UTC", rep(NA_character_, nrow(questions) + 4L)),
    choiceId = c(rep(NA_character_, 3L), as.character(sensor_row), "3", "4", "3", "4")
  ), questions_path, row.names = FALSE)
  inputs <- c(monthly_log, responses_path, questions_path, may_snapshot, roster, shortlist_path, source_workbook)
  input_hashes <- tools::md5sum(inputs)

  reject_export <- function(...) stop("Unexpected Qualtrics export call in MQ-B04", call. = FALSE)
  local_mocked_bindings(qualtrics_api_credentials = reject_export, fetch_survey = reject_export, .package = "qualtRics")
  local_mocked_bindings(
    send_email_smtp2go_attachment = function(...) stop("Unexpected SMTP2GO call in MQ-B04", call. = FALSE),
    .package = "CoAirSensor"
  )
  survey_id <- "SV_MQJuneTemplate"
  token <- "monthly-carry-forward-mock-token"
  titles <- c(QID1 = "Check monitor tracking", QID66 = "Is the issue resolved?", QID67 = "Issue follow-up")
  question_paths <- paste0("/API/v3/survey-definitions/", survey_id, "/questions/", names(titles))
  calls <- character()
  updates <- list()
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    path <- sub("^https://(usf[.]az1|iad1)[.]qualtrics[.]com", "", url)
    question_id <- names(titles)[match(path, question_paths)]
    if (workflow_date != june_date || is.na(question_id) || !req$method %in% c("GET", "PUT") ||
        !identical(req$headers[["X-API-TOKEN"]], token)) {
      stop("Unexpected request in MQ-B04: ", req$method, " ", url, call. = FALSE)
    }
    calls <<- c(calls, paste(req$method, question_id))
    reply <- list(meta = list(httpStatus = "200 - OK",
                              requestId = sprintf("00000000-0000-4000-8000-%012d", length(calls))))
    if (req$method == "GET") {
      reply$result <- list(
        QuestionID = question_id, QuestionText = titles[[question_id]], QuestionDescription = titles[[question_id]],
        DataExportTag = paste0("QA_", question_id), QuestionType = "Matrix", Selector = "Bipolar", SubSelector = "DL",
        Configuration = list(QuestionDescriptionOption = "UseText"),
        Choices = list("8" = list(Display = "Retired row")), ChoiceOrder = list("8"), NextChoiceId = 9L,
        Answers = list("4" = list(Display = "Confirmed"), "7" = list(Display = "Follow up")),
        AnswerOrder = list("7", "4"), NextAnswerId = 8L
      )
    } else {
      wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
      updates[[question_id]] <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
    }
    if (startsWith(url, "https://iad1.qualtrics.com")) reply$meta$notice <- "Request proxied to https://usf.az1.qualtrics.com"
    httr2::response(status_code = 200L, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  qualtrics_generate_monthly_report(upload_root_folder = root, current_date = may_date, send_email = FALSE)
  pdf <- file.path(exports, "Reports", "DataQAReport - 2026-05-01.pdf")
  expect_identical(readBin(pdf, "raw", n = 5L), charToRaw("%PDF-"))
  cat("MQ-B04 May PDF bytes:", file.info(pdf)$size, "\n")
  expect_length(calls, 0L)
  after_may <- utils::read.csv(tracker, colClasses = "character")
  tracker_after_may <- tools::md5sum(tracker)
  qualtrics_generate_monthly_report(upload_root_folder = root, current_date = may_date, send_email = FALSE)
  expect_identical(tools::md5sum(tracker), tracker_after_may)
  cat("MQ-B04 tracker after the May report:\n")
  utils::write.table(after_may, row.names = FALSE, sep = "|", quote = FALSE)

  workflow_date <- june_date
  suppressMessages(qualtrics_update_monthly_template_survey(
    qualtrics_api_key = token, surveyId = survey_id, upload_root_folder = root,
    questionShort = tibble::tibble(QuestionID = "QID1", SensorType = "PurpleAir")
  ))
  cat("MQ-B04 June requests:", paste(calls, collapse = ", "), "\n")
  expect_identical(sort(calls), c("GET QID1", "GET QID66", "GET QID67", "PUT QID1", "PUT QID66", "PUT QID67"))
  for (question_id in c("QID66", "QID67")) {
    rows <- vapply(updates[[question_id]]$Choices, function(choice) choice$Display, character(1))
    cat("MQ-B04", question_id, "June follow-up rows:", paste(rows, collapse = " | "), "\n")
    expect_identical(unname(rows), paste0(c("2026-02-01", "2026-04-01", "2026-05-01"),
                                          ", 1234, Shared site, HealthFail"), info = question_id)
  }
  expect_identical(utils::read.csv(update_log), data.frame(OriginDate = "2026-06-18", Action = "UpdateMonthlyTemplate"))
  expect_identical(unname(tools::md5sum(june_snapshot)), unname(input_hashes[[source_workbook]]))
  expect_identical(tools::md5sum(inputs), input_hashes)
  expect_identical(tools::md5sum(tracker), tracker_after_may)
  expected_tracker <- tibble::tibble(
    OriginDate = sprintf("2026-%02d-01", 1:5), DeviceID = "1234", SiteName = "Shared site",
    Reason = "HealthFail", Resolved = c("Yes", "No", "Yes", "No", "No")
  )
  expect_identical(dplyr::arrange(tibble::as_tibble(after_may), OriginDate), expected_tracker)
})
