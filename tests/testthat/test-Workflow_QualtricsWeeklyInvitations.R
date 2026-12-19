test_that("TEST-WQL-669: a failed weekly invitation remains eligible for retry", {
  root <- withr::local_tempdir()
  exports <- file.path(root, "CSV", "Exports")
  snapshots <- file.path(root, "CSV", "QATimeshift")
  dir.create(exports, recursive = TRUE)
  dir.create(snapshots, recursive = TRUE)
  date <- as.Date("2026-04-02")
  week <- "2026-03-29"
  survey_id <- "SV_week_published"
  log_path <- file.path(exports, "QualtricsWeeklyLog.csv")
  initial_log <- data.frame(OriginDate = week, Action = "CreateSurvey", SaveData = survey_id)
  utils::write.csv(initial_log, log_path, row.names = FALSE)
  original_hash <- tools::md5sum(log_path)

  hosts <- data.frame(
    `Host Contact Person` = c("Alex Host", "Blair Host"), Email = c("alex@example.test", "blair@example.test"),
    `Short Code` = c("ALP", "BRV"), check.names = FALSE
  )
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "SitesAndHosts")
  openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2L)
  openxlsx::saveWorkbook(workbook, file.path(snapshots, "CAMNMonitorTracking_2026-04-01.xlsx"))

  withr::local_envvar(TZ = "UTC")
  withr::local_options(lubridate.week.start = 7L)
  now <- as.POSIXct("2026-04-02 12:00:00", tz = "UTC")
  local_mocked_bindings(Sys.Date = function() date, Sys.time = function() now, .package = "base")
  create_list_and_contacts <- create_and_add_contact_from_personnel_list
  mockery::stub(create_list_and_contacts, "Sys.sleep", function(seconds) invisible(NULL))
  local_mocked_bindings(create_and_add_contact_from_personnel_list = create_list_and_contacts,
                        .package = "CoAirSensor")

  origin <- "https://ca1.qualtrics.com"
  directory <- "DIR-week"
  mailing_list <- "LIST-week"
  token <- "weekly-mock-token"
  list_url <- paste0(origin, "/API/v3/directories/", directory, "/mailinglists")
  routes <- c(mailing_list = list_url, contact = paste0(list_url, "/", mailing_list, "/contacts"),
              distribution = paste0(origin, "/API/v3/distributions"))
  response_ids <- c(mailing_list = mailing_list, contact = "CID-week", distribution = "DIST-week")
  calls <- character()
  contacts <- character()
  distributions <- list()
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    route <- names(routes)[match(url, routes)]
    if (is.na(route) || !identical(req$method, "POST") || !identical(req$headers[["X-API-TOKEN"]], token)) {
      stop("Unexpected weekly invitation request: ", req$method, " ", url, call. = FALSE)
    }
    calls <<- c(calls, route)
    status <- 200L
    reply <- list(result = list(id = response_ids[[route]]))
    if (route == "mailing_list") {
      contacts <<- character()
    } else if (route == "contact") {
      contacts <<- c(contacts, req$body$data$email)
    } else {
      distributions[[length(distributions) + 1L]] <<- list(
        survey = req$body$data$surveyLink$surveyId,
        mailing_list = req$body$data$recipients$mailingListId,
        emails = sort(contacts)
      )
      if (length(distributions) == 1L) {
        status <- 500L
        reply <- list(meta = list(httpStatus = "500 - Internal Server Error",
                                  error = list(errorMessage = "Synthetic distribution rejection")))
      }
    }
    httr2::response(status_code = status, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  send <- function() {
    qualtrics_send_weekly_survey(current_date = date, qualtrics_api_key = token, directory_id = directory,
                                library_id = "LIB-week", message_id = "MSG-week", base_url = origin,
                                upload_root_folder = root)
  }
  expected_distribution <- list(survey = survey_id, mailing_list = mailing_list,
                                emails = c("alex@example.test", "blair@example.test"))
  send_error <- tryCatch(send(), error = identity)
  expect_s3_class(send_error, "httr2_http_500")
  expect_identical(calls, c("mailing_list", "contact", "contact", "distribution"))
  expect_identical(distributions, list(expected_distribution))
  after_failure_hash <- tools::md5sum(log_path)
  expect_identical(after_failure_hash, original_hash)

  if (inherits(send_error, "httr2_http_500") && identical(after_failure_hash, original_hash)) {
    expect_identical(send(), survey_id)
    expect_identical(distributions, rep(list(expected_distribution), 2L))
    expected_log <- rbind(initial_log, data.frame(OriginDate = week, Action = "SendSurvey", SaveData = survey_id))
    expect_identical(utils::read.csv(log_path), expected_log)
    calls_after_retry <- calls
    expect_null(send())
    expect_identical(calls, calls_after_retry)
    expect_identical(utils::read.csv(log_path), expected_log)
  }
})
