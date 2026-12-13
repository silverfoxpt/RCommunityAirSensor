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
