local_qualtrics_requests <- function(reply, .env = parent.frame()) {
  capture <- new.env(parent = emptyenv())
  capture$requests <- list()
  response <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/json"),
    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE)))
  )
  local_mocked_bindings(
    req_perform = function(request) {
      capture$requests <- c(capture$requests, list(request))
      response
    },
    .package = "httr2",
    .env = .env
  )
  capture
}

qualtrics_request_json <- function(request) {
  wire <- capture.output(httr2::req_dry_run(request, pretty_json = FALSE))
  jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
}

test_that("MQ-U01: QSF retrieval renames the survey and preserves its elements", {
  elements <- list(list(Element = "SQ", PrimaryAttribute = "QID42"))
  captured <- local_qualtrics_requests(list(result = list(
    SurveyEntry = list(SurveyName = "Template", SurveyID = "SV-TEMPLATE"),
    SurveyElements = elements
  )))

  qsf <- get_survey_qsf("dummy-token", "SV-TEMPLATE", "May QA")

  expect_identical(qsf, list(
    SurveyEntry = list(SurveyName = "May QA", SurveyID = "SV-TEMPLATE"),
    SurveyElements = elements
  ))
  expect_length(captured$requests, 1L)
  request <- captured$requests[[1L]]
  expect_identical(request$method, "GET")
  expect_identical(as.character(request$url),
                   "https://usf.az1.qualtrics.com/API/v3/survey-definitions/SV-TEMPLATE?format=qsf")
})

test_that("MQ-U01: QSF import uploads the definition and returns the new survey ID", {
  qsf <- jsonlite::fromJSON(
    paste0('{"SurveyEntry":{"SurveyName":"May QA"},',
           '"SurveyElements":[{"Element":"SQ","PrimaryAttribute":"QID42",',
           '"Payload":{"Options":{},"Choices":[],"Notes":null,"Weight":0.12345678901234567}}]}'),
    simplifyVector = FALSE
  )
  captured <- new.env(parent = emptyenv())
  httr2::local_mocked_responses(function(req) {
    captured$request <- req
    captured$wire <- sub("\r+$", "", capture.output(httr2::req_dry_run(req, pretty_json = FALSE)))
    httr2::response(
      status_code = 200L,
      headers = list("Content-Type" = "application/json"),
      body = charToRaw('{"result":{"id":"SV_MQMayTest2026"},"meta":{"httpStatus":"200 - OK"}}')
    )
  })

  expect_identical(create_survey_qsf("dummy-token", qsf, base_url = "https://ca1.qualtrics.com"),
                   "SV_MQMayTest2026")

  request <- captured$request
  wire <- captured$wire
  expect_identical(request$method, "POST")
  expect_identical(as.character(request$url), "https://ca1.qualtrics.com/API/v3/surveys")
  expect_identical(request$headers[["X-API-TOKEN"]], "dummy-token")
  expect_true(any(grepl("^Content-Type: multipart/form-data; boundary=", wire, ignore.case = TRUE)))
  expect_true('Content-Disposition: form-data; name="name"' %in% wire)
  expect_true("May QA" %in% wire)
  expect_true(any(grepl('name="file"; filename="[^"]+[.]qsf"', wire)))
  expect_true("Content-Type: application/vnd.qualtrics.survey.qsf" %in% wire)
  expect_identical(jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE), qsf)
  expect_false(file.exists(request$body$data$file$path))
})

test_that("MQ-U01: failed QSF imports remove the temporary upload file", {
  upload_path <- NULL
  httr2::local_mocked_responses(function(req) {
    upload_path <<- req$body$data$file$path
    expect_true(file.exists(upload_path))
    httr2::response(status_code = 400L, url = req$url)
  })
  qsf <- list(SurveyEntry = list(SurveyName = "May QA"), SurveyElements = list())

  expect_error(create_survey_qsf("dummy-token", qsf), class = "httr2_http_400")
  expect_false(file.exists(upload_path))
})

test_that("MQ-U01: an import response must identify the new survey", {
  local_qualtrics_requests(list(result = list(), meta = list(httpStatus = "200 - OK")))
  qsf <- list(SurveyEntry = list(SurveyName = "May QA"), SurveyElements = list())

  expect_error(create_survey_qsf("dummy-token", qsf), "Qualtrics did not return a survey ID", fixed = TRUE)
})

test_that("MQ-U01: activation and publication target the requested survey", {
  captured <- local_qualtrics_requests(list(result = list(SurveyID = "SV-MAY")))

  set_qualtrics_survey_active("dummy-token", "SV-MAY")
  publish_survey("dummy-token", "SV-MAY")

  expect_length(captured$requests, 2L)
  activation <- captured$requests[[1L]]
  publication <- captured$requests[[2L]]
  expect_identical(activation$method, "PUT")
  expect_identical(as.character(activation$url), "https://usf.az1.qualtrics.com/API/v3/surveys/SV-MAY")
  expect_identical(qualtrics_request_json(activation)$isActive, TRUE)
  expect_identical(publication$method, "POST")
  expect_identical(as.character(publication$url),
                   "https://usf.az1.qualtrics.com/API/v3/survey-definitions/SV-MAY/versions")
  expect_identical(qualtrics_request_json(publication)$Published, TRUE)
})

test_that("MQ-F03-U01: question requests use the USF default or explicit host", {
  # White-box, REQ-MQ-010. The user chose USF, and the question API defines the paths.
  captured <- local_qualtrics_requests(list(result = list(QuestionID = "QID1")))
  payload <- list(QuestionText = "Check tracking")
  alternate <- "https://ca1.qualtrics.com"

  get_single_qualtrics_question("token", "SV-test", "QID1")
  create_new_qualtrics_question("token", payload, "SV-test")
  modify_qualtrics_question("token", payload, "SV-test", "QID1")
  get_single_qualtrics_question("token", "SV-test", "QID1", base_url = alternate)
  create_new_qualtrics_question("token", payload, "SV-test", base_url = alternate)
  modify_qualtrics_question("token", payload, "SV-test", "QID1", base_url = alternate)

  paths <- c("/API/v3/survey-definitions/SV-test/questions/QID1",
             "/API/v3/survey-definitions/SV-test/questions",
             "/API/v3/survey-definitions/SV-test/questions/QID1")
  expect_identical(vapply(captured$requests, function(req) req$method, character(1)),
                   rep(c("GET", "POST", "PUT"), 2L))
  expect_identical(vapply(captured$requests, function(req) as.character(req$url), character(1)),
                   c(paste0("https://usf.az1.qualtrics.com", paths), paste0(alternate, paths)))
})

test_that("MQ-U02: mailing-list helpers send their inputs to the selected datacenter", {
  captured <- local_qualtrics_requests(list(result = list(id = "LIST-MAY")))
  host <- "https://ca1.qualtrics.com"

  expect_identical(create_mailing_list("dummy-token", "DIR-TEST", "May QA", base_url = host), "LIST-MAY")
  add_mailing_contact("dummy-token", "DIR-TEST", "LIST-MAY", "Sam", "Example",
                      "analyst@example.test", base_url = host)

  expect_length(captured$requests, 2L)
  mailing_list <- captured$requests[[1L]]
  contact <- captured$requests[[2L]]
  expect_identical(mailing_list$method, "POST")
  expect_identical(as.character(mailing_list$url), paste0(host, "/API/v3/directories/DIR-TEST/mailinglists"))
  expect_identical(qualtrics_request_json(mailing_list), list(name = "May QA"))
  expect_identical(contact$method, "POST")
  expect_identical(as.character(contact$url), paste0(host, "/API/v3/directories/DIR-TEST/mailinglists/LIST-MAY/contacts"))
  expect_identical(qualtrics_request_json(contact),
                   list(firstName = "Sam", lastName = "Example", email = "analyst@example.test"))
})

test_that("MQ-U02: a monthly distribution links the requested survey, list and message", {
  captured <- local_qualtrics_requests(list(result = list(id = "DIST-MAY")))
  now <- as.POSIXct("2026-05-18 12:00:00", tz = "UTC")
  local_mocked_bindings(Sys.time = function() now, .package = "base")

  distribute_qualtrics_survey("dummy-token", "LIB-TEST", "MSG-TEST", "LIST-MAY", "May QA", "SV-MAY",
                             isMultiple = TRUE)

  expect_length(captured$requests, 1L)
  request <- captured$requests[[1L]]
  expect_identical(request$method, "POST")
  expect_identical(as.character(request$url), "https://usf.az1.qualtrics.com/API/v3/distributions")
  payload <- qualtrics_request_json(request)
  expect_identical(payload$message, list(libraryId = "LIB-TEST", messageId = "MSG-TEST"))
  expect_identical(payload$recipients, list(mailingListId = "LIST-MAY"))
  expect_identical(payload$header$subject, "May QA - month of 05-2026")
  expect_identical(payload$sendDate, "2026-05-18T12:02:00Z")
  expect_identical(payload$surveyLink$surveyId, "SV-MAY")
  expect_identical(payload$surveyLink$type, "Multiple")
  expect_identical(payload$surveyLink$expirationDate, "2026-06-18T12:00:00Z")
})

test_that("Qualtrics link expiry rolls back to the last day of the next UTC month", {
  captured <- local_qualtrics_requests(list(result = list(id = "DIST-test")))
  # The New York instant is already March 1 in UTC.
  cases <- data.frame(
    time = c("2026-01-31 12:00:00", "2024-01-31 12:00:00", "2026-02-28 19:30:00"),
    timezone = c("UTC", "UTC", "America/New_York"),
    expiry = c("2026-02-28T12:00:00Z", "2024-02-29T12:00:00Z", "2026-04-01T00:30:00Z")
  )
  local_mocked_bindings(Sys.time = function() now, .package = "base")

  for (i in seq_len(nrow(cases))) {
    now <- as.POSIXct(cases$time[[i]], tz = cases$timezone[[i]])
    distribute_qualtrics_survey("dummy-token", "LIB-test", "MSG-test", "LIST-test", "Test", "SV-test",
                               isMultiple = TRUE)
    payload <- qualtrics_request_json(captured$requests[[i]])
    expect_identical(payload$surveyLink$expirationDate, cases$expiry[[i]],
                     info = paste(cases$time[[i]], cases$timezone[[i]]))
  }
})
