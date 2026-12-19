test_that("TEST-WQL-667: weekly survey creation completes after confirmed publication", {
  root <- withr::local_tempdir()
  exports <- file.path(root, "CSV", "Exports")
  dir.create(exports, recursive = TRUE)
  writeLines("OriginDate,Action,SaveData", file.path(exports, "QualtricsWeeklyLog.csv"))
  writeLines(c("OriginDate,Action", "2026-04-02,UpdateWeeklyTemplate"),
             file.path(exports, "QualtricsUpdateLog.csv"))
  withr::local_options(lubridate.week.start = 7L)

  token <- "weekly-mock-token"
  date <- as.Date("2026-04-02")
  local_mocked_bindings(Sys.Date = function() date, .package = "base")
  week <- "2026-03-29"
  template_id <- "SV_week_template"
  survey_id <- "SV-week"
  hosted_qsf <- list(SurveyEntry = list(SurveyID = template_id, SurveyName = "Weekly template"))
  base_url <- "https://usf.az1.qualtrics.com/API/v3"
  routes <- c(
    export = paste0("GET ", base_url, "/survey-definitions/", template_id, "?format=qsf"),
    import = paste0("POST ", base_url, "/surveys"),
    activate = paste0("PUT ", base_url, "/surveys/", survey_id),
    publish = paste0("POST ", base_url, "/survey-definitions/", survey_id, "/versions")
  )
  completed_creation <- function() {
    log <- get_weekly_log(root)
    log[log$OriginDate == week & log$Action == "CreateSurvey", ]
  }

  requests <- character()
  completion_at_publication <- logical()
  publication_available <- FALSE
  httr2::local_mocked_responses(function(req) {
    request <- paste(req$method, req$url)
    requests <<- c(requests, request)
    route <- names(routes)[match(request, routes)]
    if (is.na(route) || !identical(req$headers[["X-API-TOKEN"]], token)) {
      stop("Unexpected weekly Qualtrics request: ", request, call. = FALSE)
    }
    status <- 200L
    if (route == "publish") {
      completion_at_publication <<- c(completion_at_publication, nrow(completed_creation()) > 0L)
      if (!publication_available) {
        status <- 503L
      }
    }
    reply <- switch(route,
      export = list(result = hosted_qsf),
      import = list(result = list(id = survey_id)),
      activate = list(meta = list(httpStatus = "200 - OK")),
      publish = if (status == 503L) {
        list(meta = list(httpStatus = "503 - Service Unavailable",
                         error = list(errorMessage = "Synthetic publication outage")))
      } else {
        list(result = list(metadata = list(surveyID = survey_id, published = TRUE)))
      }
    )
    httr2::response(status_code = status, url = req$url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  create <- function(selected_date = date) {
    qualtrics_create_weekly_survey(current_date = selected_date, qualtrics_api_key = token,
                                   template_id = template_id, upload_root_folder = root)
  }
  initial_files <- list.files(exports)
  expect_error(create(date + 1L), "cannot select a future date")
  expect_error(create(as.Date("2026-06-14")), "cannot select a future date")
  expect_length(requests, 0L)
  expect_identical(list.files(exports), initial_files)
  expect_equal(nrow(get_weekly_log(root)), 0L)

  publication_error <- tryCatch(create(), error = identity)
  expect_s3_class(publication_error, "httr2_http_503")
  expect_identical(requests, unname(routes))
  expect_identical(completion_at_publication, FALSE)
  expect_equal(nrow(completed_creation()), 0L)

  requests_after_failure <- requests
  send_result <- tryCatch(
    qualtrics_send_weekly_survey(
      current_date = date, qualtrics_api_key = token, directory_id = "DIR-test",
      library_id = "LIB-test", message_id = "MSG-test", upload_root_folder = root,
      participants = data.frame(FirstName = "Alex", LastName = "Host", Email = "alex@example.test")
    ),
    error = identity
  )
  expect_null(send_result)
  expect_identical(requests, requests_after_failure)
  expect_false("SendSurvey" %in% get_weekly_log(root)$Action)

  if (inherits(publication_error, "httr2_http_503") && nrow(completed_creation()) == 0L && is.null(send_result)) {
    publication_available <- TRUE
    expect_identical(create(), survey_id)
    expect_length(requests[requests == routes[["import"]]], 1L)
    expect_identical(requests[requests == routes[["publish"]]], rep(routes[["publish"]], 2L))
    expect_identical(completion_at_publication, c(FALSE, FALSE))
    expect_identical(as.data.frame(completed_creation()),
                     data.frame(OriginDate = week, Action = "CreateSurvey", SaveData = survey_id))
  }
})
