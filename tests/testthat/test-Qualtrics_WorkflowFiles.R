write_workflow_tracking_workbook <- function(path, ids, sites, rows = seq_along(ids) + 2L) {
  monitors <- data.frame(
    Label = paste0("PA-", sites), Type = "PurpleAir", `Hardware ID` = paste0("HW-", sites),
    `API ID` = ids, `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = sites,
    `Deployed Site Location` = paste("Test site", sites), `Data Sharing Setting` = "public",
    Owner = "Test Owner", check.names = FALSE
  )
  references <- data.frame(
    `Datasource ID` = paste0("REF-", sites), `Site Name` = paste("Reference site", sites),
    `Short Code` = sites, `Collect PM2.5` = TRUE, `Collect NO2` = TRUE, check.names = FALSE
  )
  hosts <- data.frame(
    `Long Name of Location` = paste("Test site", sites), `Dashboard/Map Location Name` = sites,
    `Short Code` = sites, `Host Contact Person` = "Test Host", `Host Title` = "Host",
    Email = paste0(tolower(sites), "@example.test"), Cellphone = "000-000-0000", check.names = FALSE
  )
  workbook <- openxlsx::createWorkbook()
  sheets <- list(MonitorStatus = monitors, ReferenceSiteData = references, SitesAndHosts = hosts)
  for (sheet in names(sheets)) {
    data <- sheets[[sheet]]
    openxlsx::addWorksheet(workbook, sheet)
    openxlsx::writeData(workbook, sheet, "Tracking workbook", startRow = 1L)
    openxlsx::writeData(workbook, sheet, data[0L, ], startRow = 2L)
    for (i in seq_along(rows)) {
      openxlsx::writeData(workbook, sheet, data[i, ], startRow = rows[[i]], colNames = FALSE)
    }
  }
  openxlsx::saveWorkbook(workbook, path)
}

test_that("TC-F20-009: all workbook readers keep the last populated row after gaps", {
  root <- withr::local_tempdir()
  tracking <- file.path(root, "CAMNMonitorTracking.xlsx")
  archive <- file.path(root, "CSV", "QATimeshift")
  dir.create(archive, recursive = TRUE)
  date <- as.Date("2026-04-16")
  ids <- c("555003", "555100", "555101")
  sites <- c("SITE003", "SITE100", "SITE101")
  write_workflow_tracking_workbook(tracking, ids, sites, rows = c(3L, 100L, 101L))
  stopifnot(file.copy(tracking, file.path(archive, "CAMNMonitorTracking_2026-04-01.xlsx")))

  expect_true(check_excel_file(root))
  expect_identical(read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = root)$DeviceID, ids)
  expect_identical(read_reference_info_from_monitor_tracking(root)$DatasourceID, paste0("REF-", sites))
  expect_identical(get_monitor_sites(date, root)$DeviceID, ids)
  expect_identical(get_weekly_personnel_list(date, root)$SiteShortCode, sites)
})

test_that("TC-F20-010: tracking readers infer data types from a populated row after 1000 blanks", {
  root <- withr::local_tempdir()
  tracking <- file.path(root, "CAMNMonitorTracking.xlsx")
  archive <- file.path(root, "CSV", "QATimeshift")
  dir.create(archive, recursive = TRUE)
  date <- as.Date("2026-04-16")
  write_workflow_tracking_workbook(tracking, "555901", "SITE-TAIL", rows = 1101L)
  stopifnot(file.copy(tracking, file.path(archive, "CAMNMonitorTracking_2026-04-01.xlsx")))

  expect_identical(read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = root)$DeviceID, "555901")
  expect_identical(read_reference_info_from_monitor_tracking(root)$DatasourceID, "REF-SITE-TAIL")
  expect_identical(get_monitor_sites(date, root)$DeviceID, "555901")
  expect_identical(get_weekly_personnel_list(date, root)$SiteShortCode, "SITE-TAIL")
})

qualtrics_workflow_files <- function() {
  scope <- parent.frame()
  root <- withr::local_tempdir(.local_envir = scope)
  roots <- list(a = file.path(root, "A"), b = file.path(root, "B"), records = file.path(root, "records"))
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = roots$a, RECORDS_ROOT_FOLDER = roots$records),
                     .local_envir = scope)
  date <- Sys.Date()
  week <- date - as.POSIXlt(date)$wday
  month <- as.Date(format(date, "%Y-%m-01"))
  empty_log <- data.frame(OriginDate = character(), Action = character(), SaveData = character())
  for (site in c("a", "b")) {
    csv <- file.path(roots[[site]], "CSV")
    for (folder in c("Exports", "Imports", "QATimeshift")) {
      dir.create(file.path(csv, folder), recursive = TRUE, showWarnings = FALSE)
    }
    id <- if (site == "a") "555901" else "555902"
    write_workflow_tracking_workbook(file.path(csv, "QATimeshift", paste0("CAMNMonitorTracking_", month, ".xlsx")),
                                     id, paste0("SITE-", toupper(site)))

    for (frequency in c("Weekly", "Monthly")) {
      date_key <- if (frequency == "Weekly") week else month
      log <- if (site == "a") data.frame(OriginDate = date_key, Action = "CreateSurvey", SaveData = "SV-default") else empty_log
      utils::write.csv(log, file.path(csv, "Exports", paste0("Qualtrics", frequency, "Log.csv")), row.names = FALSE)
    }
    writeLines("OriginDate,Action", file.path(csv, "Exports", "QualtricsUpdateLog.csv"))
    utils::write.csv(data.frame(Role = "Analyst", Email = paste0("analyst-", site, "@example.test")),
                     file.path(csv, "Imports", "MainPersonnel.csv"), row.names = FALSE)
    utils::write.csv(data.frame(QuestionID = paste0("QID-", site), SensorType = "PurpleAir"),
                     file.path(csv, "Imports", "MonthlyUpdateQuestion.csv"), row.names = FALSE)
    utils::write.csv(data.frame(OriginDate = "2026-04-01", DeviceID = id, SiteName = paste("Site", site),
                                Reason = "HealthFail", Resolved = "No"),
                     file.path(csv, "Imports", "UnresolvedMonitor.csv"), row.names = FALSE)
  }
  dir.create(roots$records)
  write_workflow_tracking_workbook(file.path(roots$records, "CAMNMonitorTracking.xlsx"), "555903", "SITE-R")
  roots
}

test_that("TC-F04-009: survey creation and sending use the same selected root", {
  roots <- qualtrics_workflow_files()
  run_date <- Sys.Date()
  writeLines(c("OriginDate,Action", paste(run_date, "UpdateMonthlyTemplate", sep = ",")),
             file.path(roots$b, "CSV", "Exports", "QualtricsUpdateLog.csv"))
  created <- 0L
  recipients <- character()
  sent <- character()
  local_mocked_bindings(
    get_survey_qsf = function(...) "fixture-qsf",
    create_survey_qsf = function(...) {
      created <<- created + 1L
      paste0("SV-created-", created)
    },
    set_qualtrics_survey_active = function(...) invisible(NULL),
    publish_survey = function(qualtrics_api_key, surveyID) {
      list(result = list(metadata = list(surveyID = surveyID, published = TRUE)))
    },
    create_and_add_contact_from_personnel_list = function(key, directory, name, participants, ...) {
      recipients <<- c(recipients, participants$Email)
      "LIST-test"
    },
    distribute_qualtrics_survey = function(key, library, message, list, subject, survey, ...) {
      sent <<- c(sent, survey)
    },
    .package = "CoAirSensor"
  )
  create_args <- list(qualtrics_api_key = "dummy-key", template_id = "SV-template",
                      current_date = run_date, upload_root_folder = roots$b)
  send_args <- list(qualtrics_api_key = "dummy-key", directory_id = "DIR-test", library_id = "LIB-test",
                    message_id = "MSG-test", upload_root_folder = roots$b)
  expect_identical(do.call(qualtrics_create_weekly_survey, create_args), "SV-created-1")
  expect_identical(do.call(qualtrics_create_monthly_survey, create_args), "SV-created-2")
  expect_null(do.call(qualtrics_create_weekly_survey, create_args))
  expect_null(do.call(qualtrics_create_monthly_survey, create_args))
  do.call(qualtrics_send_weekly_survey, send_args)
  do.call(qualtrics_send_monthly_survey, send_args)

  expect_identical(recipients, c("site-b@example.test", "analyst-b@example.test"))
  expect_identical(sent, c("SV-created-1", "SV-created-2"))
  expect_identical(get_weekly_log(roots$b)$Action, c("CreateSurvey", "SendSurvey"))
  expect_identical(get_monthly_log(roots$b)$Action, c("CreateSurvey", "SendSurvey"))
  expect_identical(get_weekly_log()$SaveData, "SV-default")
  expect_identical(get_monthly_log()$SaveData, "SV-default")
})

test_that("TC-F04-010: weekly template choices and update log share one root", {
  roots <- qualtrics_workflow_files()
  choices <- character()
  local_mocked_bindings(
    get_single_qualtrics_question = function(...) list(result = list()),
    modify_qualtrics_question = function(key, question, survey, id, base_url) {
      choices <<- c(choices, question$Choices[[1L]]$Display)
    },
    .package = "CoAirSensor"
  )
  args <- list(qualtrics_api_key = "dummy-key", survey_id = "SV-test", question_ids = "QID1", sensor_types = "PurpleAir")
  do.call(qualtrics_update_weekly_template_survey, c(args, list(log_root_folder = roots$b)))
  expect_identical(choices, "555902, PurpleAir, Test site SITE-B")
  expect_identical(get_update_log(roots$b)$Action, "UpdateWeeklyTemplate")
  expect_equal(nrow(get_update_log(roots$a)), 0L)

  do.call(qualtrics_update_weekly_template_survey, c(args, list(log_root_folder = roots$a, upload_root_folder = roots$b)))
  do.call(qualtrics_update_weekly_template_survey, args)
  expect_identical(choices, c(rep("555902, PurpleAir, Test site SITE-B", 2L), "555901, PurpleAir, Test site SITE-A"))
  expect_identical(get_update_log(roots$a)$Action, "UpdateWeeklyTemplate")
  expect_identical(get_update_log(roots$b)$Action, rep("UpdateWeeklyTemplate", 2L))
})

test_that("TC-F04-011: monthly template uses the selected snapshot, question files and log", {
  roots <- qualtrics_workflow_files()
  choices <- list()
  local_mocked_bindings(
    get_single_qualtrics_question = function(...) list(result = list()),
    modify_qualtrics_question = function(key, question, survey, id, base_url) {
      choices[[id]] <<- question$Choices[[1L]]$Display
    },
    .package = "CoAirSensor"
  )
  expect_true(qualtrics_update_monthly_template_survey("dummy-key", "SV-test", upload_root_folder = roots$b))
  expect_identical(get_monitor_sites(root_folder = roots$b)$DeviceID, "555903")
  expect_identical(get_monitor_sites(root_folder = roots$a)$DeviceID, "555901")
  expect_identical(choices, list(
    `QID-b` = "555903, PurpleAir, Test site SITE-R",
    QID66 = "2026-04-01, 555902, Site b, HealthFail",
    QID67 = "2026-04-01, 555902, Site b, HealthFail"
  ))
  expect_equal(nrow(get_update_log(roots$a)), 0L)
  expect_identical(get_update_log(roots$b)$Action, "UpdateMonthlyTemplate")
  expect_identical(Sys.getenv("UPLOAD_ROOT_FOLDER"), roots$a)
})

test_that("MQ-I01: the monthly template uses the dated workbook and updates all selected questions", {
  today <- as.Date("2026-05-18")
  local_mocked_bindings(Sys.Date = function() today, .package = "base")
  roots <- qualtrics_workflow_files()
  imports <- file.path(roots$b, "CSV", "Imports")
  source_workbook <- file.path(roots$records, "CAMNMonitorTracking.xlsx")
  snapshot <- file.path(roots$b, "CSV", "QATimeshift", "CAMNMonitorTracking_2026-05-01.xlsx")
  update_log <- file.path(roots$b, "CSV", "Exports", "QualtricsUpdateLog.csv")
  writeLines(c("QuestionID,SensorType", "QID1,PurpleAir"), file.path(imports, "MonthlyUpdateQuestion.csv"))
  writeLines(c(
    "OriginDate,DeviceID,SiteName,Reason,Resolved",
    "2026-03-01,555902,Site b,HealthFail,Yes",
    "2026-04-01,555902,Site b,HealthFail,No"
  ), file.path(imports, "UnresolvedMonitor.csv"))
  source_hash <- tools::md5sum(source_workbook)
  decoy_hashes <- tools::md5sum(list.files(roots$a, recursive = TRUE, full.names = TRUE))

  survey <- "SV_MQTemplate2026"
  titles <- c(QID1 = "Check monitor tracking", QID66 = "Is the issue resolved?", QID67 = "Issue follow-up")
  templates <- lapply(names(titles), function(id) {
    list(
      QuestionID = id, QuestionText = titles[[id]], DataExportTag = paste0("QA_", id),
      QuestionDescription = titles[[id]], QuestionType = "Matrix",
      Selector = "Bipolar", SubSelector = "DL",
      Configuration = list(QuestionDescriptionOption = "UseText"),
      Choices = list("8" = list(Display = paste("Retired row", id))), ChoiceOrder = list("8"),
      Answers = list("4" = list(Display = "Confirmed"), "7" = list(Display = "Follow up")),
      AnswerOrder = list("7", "4"), NextChoiceId = 9L, NextAnswerId = 8L,
      DisplayLogic = list(
        "0" = list("0" = list(LogicType = "EmbeddedField", LeftOperand = "MonthlyReview",
                              Operator = "EqualTo", RightOperand = "Yes", Type = "Expression"),
                   Type = "If"),
        Type = "BooleanExpression", inPage = FALSE
      )
    )
  })
  names(templates) <- names(titles)
  question_paths <- paste0("/API/v3/survey-definitions/", survey, "/questions/", names(templates))
  home_host <- "https://usf.az1.qualtrics.com"
  proxy_host <- "https://iad1.qualtrics.com"
  dummy_token <- "monthly-mock-token"
  captured <- new.env(parent = emptyenv())
  captured$calls <- character()
  captured$writes <- list()
  captured$log_lines <- integer()
  local_mocked_bindings(
    req_perform = function(request) {
      url <- as.character(request$url)
      route <- sub("^https://(usf[.]az1|iad1)[.]qualtrics[.]com", "", url)
      id <- names(templates)[match(route, question_paths)]
      if (is.na(id) || !request$method %in% c("GET", "PUT")) {
        stop("Unexpected monthly Qualtrics request: ", request$method, " ", url)
      }
      if (!identical(request$headers[["X-API-TOKEN"]], dummy_token)) {
        stop("Unexpected token on the mocked Qualtrics request")
      }
      captured$calls <- c(captured$calls, paste(request$method, id))
      reply <- list(meta = list(httpStatus = "200 - OK",
                                requestId = sprintf("00000000-0000-4000-8000-%012d", length(captured$calls))))
      if (identical(request$method, "GET")) {
        reply$result <- templates[[id]]
      } else {
        wire <- capture.output(httr2::req_dry_run(request, pretty_json = FALSE))
        expect_true(any(grepl("^Content-Type: application/json", wire, ignore.case = TRUE)))
        captured$writes[[id]] <- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
        captured$log_lines <- c(captured$log_lines, length(readLines(update_log)))
      }
      if (startsWith(url, proxy_host)) {
        reply$meta$notice <- paste("Request proxied to", home_host)
      }
      httr2::response(status_code = 200L, url = url, headers = list("Content-Type" = "application/json"),
                      body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
    },
    .package = "httr2"
  )

  expect_true(suppressMessages(qualtrics_update_monthly_template_survey(dummy_token, survey,
                                                                          upload_root_folder = roots$b)))

  expect_length(captured$calls, 6L)
  expect_setequal(captured$calls, c(paste("GET", names(templates)), paste("PUT", names(templates))))
  expect_identical(captured$log_lines, rep(1L, 3L))
  follow_up <- "2026-04-01, 555902, Site b, HealthFail"
  expected_rows <- c(QID1 = "555903, PurpleAir, Test site SITE-R", QID66 = follow_up, QID67 = follow_up)
  for (id in names(expected_rows)) {
    question <- captured$writes[[id]]
    expect_identical(question$Choices, list("1" = list(Display = expected_rows[[id]])))
    expect_identical(question$ChoiceOrder, list("1"))
    preserved <- setdiff(names(templates[[id]]), c("Choices", "ChoiceOrder"))
    expect_identical(question[preserved], templates[[id]][preserved])
  }

  expect_identical(unname(tools::md5sum(snapshot)), unname(source_hash))
  expect_identical(tools::md5sum(source_workbook), source_hash)
  expect_identical(tools::md5sum(list.files(roots$a, recursive = TRUE, full.names = TRUE)), decoy_hashes)
  expect_identical(utils::read.csv(update_log),
                   data.frame(OriginDate = "2026-05-18", Action = "UpdateMonthlyTemplate"))
})

test_that("MQ-I02: a failed follow-up question update leaves the template log untouched", {
  today <- as.Date("2026-05-18")
  local_mocked_bindings(Sys.Date = function() today, .package = "base")
  roots <- qualtrics_workflow_files()
  imports <- file.path(roots$b, "CSV", "Imports")
  exports <- file.path(roots$b, "CSV", "Exports")
  source_workbook <- file.path(roots$records, "CAMNMonitorTracking.xlsx")
  snapshot <- file.path(roots$b, "CSV", "QATimeshift", "CAMNMonitorTracking_2026-05-01.xlsx")
  update_log <- file.path(exports, "QualtricsUpdateLog.csv")
  writeLines(c("QuestionID,SensorType", "QID1,PurpleAir"), file.path(imports, "MonthlyUpdateQuestion.csv"))
  writeLines(c(
    "OriginDate,DeviceID,SiteName,Reason,Resolved",
    "2026-03-01,555902,Site b,HealthFail,Yes",
    "2026-04-01,555902,Site b,HealthFail,No"
  ), file.path(imports, "UnresolvedMonitor.csv"))
  preserved_files <- c(source_workbook, list.files(imports, full.names = TRUE),
                       list.files(exports, full.names = TRUE),
                       list.files(roots$a, recursive = TRUE, full.names = TRUE))
  original_hashes <- tools::md5sum(preserved_files)
  previous_snapshot_hash <- unname(tools::md5sum(snapshot))

  survey <- "SV_MQTemplate2026"
  question_ids <- c("QID1", "QID66")
  question_paths <- paste0("/API/v3/survey-definitions/", survey, "/questions/", question_ids)
  statuses <- c("GET QID1" = 200L, "PUT QID1" = 200L, "GET QID66" = 200L, "PUT QID66" = 503L)
  dummy_token <- "monthly-mock-token"
  calls <- character()
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    route <- sub("^https://(usf[.]az1|iad1)[.]qualtrics[.]com", "", url)
    id <- question_ids[match(route, question_paths)]
    call <- paste(req$method, id)
    status <- unname(statuses[call])
    if (is.na(status) || !identical(req$headers[["X-API-TOKEN"]], dummy_token)) {
      stop("Unexpected monthly Qualtrics request: ", req$method, " ", url)
    }
    calls <<- c(calls, call)
    reply <- list(meta = list(
      httpStatus = if (status == 503L) "503 - Temporary Internal Server Error" else "200 - OK",
      requestId = sprintf("00000000-0000-4000-8000-%012d", length(calls))
    ))
    if (identical(req$method, "GET")) {
      reply$result <- list(
        QuestionID = id, QuestionText = paste("Prior matrix", id), QuestionType = "Matrix",
        Selector = "Bipolar", SubSelector = "DL",
        Configuration = list(QuestionDescriptionOption = "UseText"),
        Choices = list("8" = list(Display = "Retired row")), ChoiceOrder = list("8"),
        Answers = list("1" = list(Display = "Yes"), "2" = list(Display = "No")),
        AnswerOrder = list("1", "2"), NextChoiceId = 9L, NextAnswerId = 3L
      )
    }
    if (status == 503L) {
      reply$meta$error <- list(errorCode = "SYNTHETIC_OUTAGE", errorMessage = "Temporary question update outage")
    }
    httr2::response(status_code = status, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  expect_error(
    suppressMessages(qualtrics_update_monthly_template_survey(dummy_token, survey, upload_root_folder = roots$b)),
    "HTTP 503", class = "httr2_http_503"
  )

  expect_identical(calls, names(statuses))
  expect_identical(tools::md5sum(preserved_files), original_hashes)
  expect_equal(nrow(utils::read.csv(update_log)), 0L)
  expect_false(identical(previous_snapshot_hash, unname(original_hashes[[source_workbook]])))
  expect_identical(unname(tools::md5sum(snapshot)), unname(original_hashes[[source_workbook]]))
})

test_that("MQ-I03: the monthly workflow imports the hosted QSF and publishes the new survey once", {
  selected_root <- withr::local_tempdir()
  default_root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = default_root)
  selected_exports <- file.path(selected_root, "CSV", "Exports")
  default_exports <- file.path(default_root, "CSV", "Exports")
  dir.create(selected_exports, recursive = TRUE)
  dir.create(default_exports, recursive = TRUE)
  monthly_log <- file.path(selected_exports, "QualtricsMonthlyLog.csv")
  default_log <- file.path(default_exports, "QualtricsMonthlyLog.csv")
  update_log <- file.path(selected_exports, "QualtricsUpdateLog.csv")
  log_header <- "OriginDate,Action,SaveData"
  writeLines(c(log_header, "2026-04-01,CreateSurvey,SV_MQApril2026"), monthly_log)
  writeLines(c(log_header, "2026-05-01,CreateSurvey,SV_MQDefault2026"), default_log)
  writeLines(c("OriginDate,Action", "2026-05-18,UpdateMonthlyTemplate"), update_log)
  preserved_logs <- c(default_log, update_log)
  preserved_hashes <- tools::md5sum(preserved_logs)

  template_id <- "SV_MQTemplate2026"
  new_id <- "SV_MQMayNew2026"
  survey_name <- "Monthly Community Sensor Data Quality Assurance survey - Month of 2026-05-01"
  hosted_qsf <- list(
    SurveyEntry = list(SurveyID = template_id, SurveyName = "Monthly QA template", SurveyLanguage = "EN"),
    SurveyElements = list(
      list(SurveyID = template_id, Element = "SQ", PrimaryAttribute = "QID66", Payload = list(
        QuestionID = "QID66", QuestionText = "Is the issue resolved?", QuestionType = "Matrix",
        Choices = list("1" = list(Display = "2026-04-01, 555902, Site b, HealthFail")),
        ChoiceOrder = list("1")
      )),
      list(SurveyID = template_id, Element = "SO", PrimaryAttribute = "Survey Options",
           Payload = list(BackButton = "true", SurveyProtection = "PublicSurvey"))
    )
  )
  expected_qsf <- hosted_qsf
  expected_qsf$SurveyEntry$SurveyName <- survey_name
  base_url <- "https://usf.az1.qualtrics.com/API/v3"
  routes <- c(
    export = paste0("GET ", base_url, "/survey-definitions/", template_id, "?format=qsf"),
    import = paste0("POST ", base_url, "/surveys"),
    activate = paste0("PUT ", base_url, "/surveys/", new_id),
    publish = paste0("POST ", base_url, "/survey-definitions/", new_id, "/versions")
  )
  dummy_token <- "monthly-mock-token"
  publisher_id <- "UR_MQAnalyst2026"
  published_at <- "2026-05-18T15:00:00Z"
  calls <- character()
  upload_path <- NULL
  uploaded_qsf <- NULL
  request_bodies <- list()
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    route <- names(routes)[match(paste(req$method, url), routes)]
    if (is.na(route) || !identical(req$headers[["X-API-TOKEN"]], dummy_token)) {
      stop("Unexpected monthly Qualtrics request: ", req$method, " ", url)
    }
    calls <<- c(calls, route)
    request_bodies[[route]] <<- req$body$data
    if (identical(route, "import")) {
      expect_identical(req$body$type, "multipart")
      upload_path <<- req$body$data$file$path
      uploaded_qsf <<- jsonlite::read_json(upload_path)
    }
    result <- switch(route,
      export = hosted_qsf,
      import = list(id = new_id),
      activate = NULL,
      publish = list(metadata = list(
        surveyID = new_id, versionID = "SV_VersionMay2026", versionNumber = 1L, description = "Version",
        userID = publisher_id, creationDate = published_at, published = TRUE, wasPublished = TRUE,
        publishEvents = list(list(date = published_at, userID = publisher_id))
      ))
    )
    reply <- list(meta = list(
      httpStatus = "200 - OK",
      requestId = sprintf("00000000-0000-4000-8000-%012d", length(calls))
    ))
    reply$result <- result
    httr2::response(status_code = 200L, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  args <- list(qualtrics_api_key = dummy_token, template_id = template_id,
               current_date = as.Date("2026-05-18"), upload_root_folder = selected_root)
  expect_identical(do.call(qualtrics_create_monthly_survey, args), new_id)
  expect_identical(calls, names(routes))
  expect_identical(request_bodies$import$name, survey_name)
  expect_identical(request_bodies$import$file$type, "application/vnd.qualtrics.survey.qsf")
  expect_identical(tools::file_ext(upload_path), "qsf")
  expect_false(file.exists(upload_path))
  expect_identical(uploaded_qsf, expected_qsf)
  expect_identical(request_bodies$activate, list(isActive = TRUE))
  expect_identical(request_bodies$publish, list(Description = "Version", Published = TRUE))
  expect_identical(utils::read.csv(monthly_log), data.frame(
    OriginDate = c("2026-04-01", "2026-05-01"), Action = rep("CreateSurvey", 2L),
    SaveData = c("SV_MQApril2026", new_id)
  ))
  monthly_hash <- tools::md5sum(monthly_log)
  expect_null(do.call(qualtrics_create_monthly_survey, args))
  expect_identical(calls, names(routes))
  expect_identical(tools::md5sum(monthly_log), monthly_hash)
  expect_identical(tools::md5sum(preserved_logs), preserved_hashes)
})

test_that("MQ-I04: the sender submits the logged monthly survey to the analyst once", {
  selected_root <- withr::local_tempdir()
  default_root <- withr::local_tempdir()
  withr::local_envvar(UPLOAD_ROOT_FOLDER = default_root)
  for (root in c(selected_root, default_root)) {
    dir.create(file.path(root, "CSV", "Imports"), recursive = TRUE)
    dir.create(file.path(root, "CSV", "Exports"), recursive = TRUE)
  }

  monthly_log <- file.path(selected_root, "CSV", "Exports", "QualtricsMonthlyLog.csv")
  default_log <- file.path(default_root, "CSV", "Exports", "QualtricsMonthlyLog.csv")
  roster <- file.path(selected_root, "CSV", "Imports", "MainPersonnel.csv")
  default_roster <- file.path(default_root, "CSV", "Imports", "MainPersonnel.csv")
  log_header <- "OriginDate,Action,SaveData"
  roster_header <- "FirstName,LastName,Email,Role"
  may_survey <- "SV_MQMayNew2026"
  writeLines(c(log_header, "2026-04-01,CreateSurvey,SV_MQApril2026",
               paste("2026-05-01,CreateSurvey", may_survey, sep = ",")), monthly_log)
  writeLines(c(log_header, "2026-05-01,CreateSurvey,SV_MQDefault2026"), default_log)
  writeLines(c(roster_header, "Taylor,Chen,analyst@example.test,Analyst",
               "Morgan,Reed,maintainer@example.test,Maintainer"), roster)
  writeLines(c(roster_header, "Casey,Diaz,decoy@example.test,Analyst"), default_roster)
  original_log_hash <- tools::md5sum(monthly_log)
  preserved_files <- c(roster, default_roster, default_log)
  preserved_hashes <- tools::md5sum(preserved_files)

  now <- as.POSIXct("2026-05-18 12:00:00", tz = "UTC")
  local_mocked_bindings(Sys.time = function() now, .package = "base")
  create_list_and_contact <- create_and_add_contact_from_personnel_list
  mockery::stub(create_list_and_contact, "Sys.sleep", function(seconds) invisible(NULL))
  local_mocked_bindings(create_and_add_contact_from_personnel_list = create_list_and_contact,
                        .package = "CoAirSensor")

  origin <- "https://ca1.qualtrics.com"
  directory <- "POOL_MQTest2026"
  mailing_list <- "CG_MQMayList2026"
  library_id <- "UR_MQTestLib2026"
  message_id <- "MS_MQMayEmail2026"
  token <- "monthly-mock-token"
  list_url <- paste0(origin, "/API/v3/directories/", directory, "/mailinglists")
  routes <- c(mailing_list = list_url, contact = paste0(list_url, "/", mailing_list, "/contacts"),
              distribution = paste0(origin, "/API/v3/distributions"))
  response_ids <- c(mailing_list = mailing_list, contact = "CID_MQAnalyst2026",
                    distribution = "EMD_MQMayDist2026")
  calls <- character()
  bodies <- list()
  log_hash_at_submission <- NULL
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    route <- names(routes)[match(url, routes)]
    if (is.na(route) || !identical(req$method, "POST") || !identical(req$headers[["X-API-TOKEN"]], token)) {
      stop("Unexpected monthly Qualtrics request: ", req$method, " ", url)
    }
    calls <<- c(calls, route)
    wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
    bodies[[route]] <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
    if (identical(route, "distribution")) {
      log_hash_at_submission <<- tools::md5sum(monthly_log)
    }
    reply <- list(result = list(id = response_ids[[route]]), meta = list(
      httpStatus = "200 - OK",
      requestId = sprintf("00000000-0000-4000-8000-%012d", length(calls))
    ))
    httr2::response(status_code = 200L, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  args <- list(current_date = as.Date("2026-05-18"), qualtrics_api_key = token, directory_id = directory,
               library_id = library_id, message_id = message_id, base_url = origin, upload_root_folder = selected_root)
  expect_null(do.call(qualtrics_send_monthly_survey, args))
  expect_identical(calls, names(routes))
  expect_match(bodies$mailing_list$name, ".+")
  expect_identical(bodies$contact, list(firstName = "Taylor", lastName = "Chen", email = "analyst@example.test"))
  expect_identical(bodies$distribution$recipients$mailingListId, mailing_list)
  expect_identical(bodies$distribution$message, list(libraryId = library_id, messageId = message_id))
  expect_identical(bodies$distribution$surveyLink$surveyId, may_survey)
  expect_identical(bodies$distribution$surveyLink$type, "Multiple")
  expect_identical(log_hash_at_submission, original_log_hash)
  expect_identical(utils::read.csv(monthly_log), data.frame(
    OriginDate = c("2026-04-01", "2026-05-01", "2026-05-01"),
    Action = c("CreateSurvey", "CreateSurvey", "SendSurvey"),
    SaveData = c("SV_MQApril2026", may_survey, may_survey)
  ))
  logged_hash <- tools::md5sum(monthly_log)
  expect_null(do.call(qualtrics_send_monthly_survey, args))
  expect_identical(calls, names(routes))
  expect_identical(tools::md5sum(monthly_log), logged_hash)
  expect_identical(tools::md5sum(preserved_files), preserved_hashes)
})

test_that("MQ-I05: an HTTP 500 from distribution leaves the monthly send eligible for retry", {
  root <- withr::local_tempdir()
  imports <- file.path(root, "CSV", "Imports")
  exports <- file.path(root, "CSV", "Exports")
  dir.create(imports, recursive = TRUE)
  dir.create(exports, recursive = TRUE)
  monthly_log <- file.path(exports, "QualtricsMonthlyLog.csv")
  roster <- file.path(imports, "MainPersonnel.csv")
  survey_id <- "SV_MQMayNew2026"
  writeLines(c("OriginDate,Action,SaveData", paste0("2026-05-01,CreateSurvey,", survey_id)), monthly_log)
  writeLines(c("FirstName,LastName,Email,Role", "Taylor,Chen,analyst@example.test,Analyst"), roster)
  fixture_paths <- c(monthly_log, roster)
  original_hashes <- tools::md5sum(fixture_paths)

  now <- as.POSIXct("2026-05-18 12:00:00", tz = "UTC")
  local_mocked_bindings(Sys.time = function() now, .package = "base")
  create_list_and_contact <- create_and_add_contact_from_personnel_list
  mockery::stub(create_list_and_contact, "Sys.sleep", function(seconds) invisible(NULL))
  local_mocked_bindings(create_and_add_contact_from_personnel_list = create_list_and_contact,
                        .package = "CoAirSensor")

  origin <- "https://ca1.qualtrics.com"
  directory <- "POOL_MQTest2026"
  mailing_list <- "CG_MQMayList2026"
  token <- "monthly-mock-token"
  list_url <- paste0(origin, "/API/v3/directories/", directory, "/mailinglists")
  routes <- c(mailing_list = list_url, contact = paste0(list_url, "/", mailing_list, "/contacts"),
              distribution = paste0(origin, "/API/v3/distributions"))
  response_ids <- c(mailing_list = mailing_list, contact = "CID_MQAnalyst2026")
  calls <- character()
  attempted_distribution <- NULL
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    route <- names(routes)[match(url, routes)]
    if (is.na(route) || !identical(req$method, "POST") || !identical(req$headers[["X-API-TOKEN"]], token)) {
      stop("Unexpected monthly Qualtrics request: ", req$method, " ", url)
    }
    calls <<- c(calls, route)
    reply <- list(meta = list(requestId = sprintf("00000000-0000-4000-8000-%012d", length(calls))))
    if (identical(route, "distribution")) {
      wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
      attempted_distribution <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
      status <- 500L
      reply$meta$httpStatus <- "500 - Internal Server Error"
      reply$meta$error <- list(errorCode = "SYNTHETIC_DISTRIBUTION_ERROR",
                              errorMessage = "Internal server error for the distribution request")
    } else {
      status <- 200L
      reply$meta$httpStatus <- "200 - OK"
      reply$result <- list(id = response_ids[[route]])
    }
    httr2::response(status_code = status, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  expect_error(
    qualtrics_send_monthly_survey(current_date = as.Date("2026-05-18"), qualtrics_api_key = token,
                                directory_id = directory, library_id = "UR_MQTestLib2026", message_id = "MS_MQMayEmail2026",
                                base_url = origin, upload_root_folder = root),
    "HTTP 500", class = "httr2_http_500"
  )
  expect_identical(calls, names(routes))
  expect_identical(attempted_distribution$recipients$mailingListId, mailing_list)
  expect_identical(attempted_distribution$surveyLink$surveyId, survey_id)
  expect_identical(tools::md5sum(fixture_paths), original_hashes)
  expect_false("SendSurvey" %in% utils::read.csv(monthly_log)$Action)
})
