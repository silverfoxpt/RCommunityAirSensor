# REQ-F08-001: mailing-list creation, contacts and distribution use the selected host.
f08_capture_requests <- function(.env = parent.frame()) {
  capture <- new.env()
  capture$requests <- character()
  local_mocked_bindings(
    req_perform = function(request) {
      capture$requests <- c(capture$requests, paste(request$method, request$url))
      list(result = list(id = "LIST-test"))
    },
    resp_body_json = identity,
    .package = "httr2", .env = .env
  )
  mailing <- create_and_add_contact_from_personnel_list
  mockery::stub(mailing, "Sys.sleep", function(seconds) invisible(NULL))
  # Load the existing numeric months() method used for distribution expiration.
  loadNamespace("lubridate")
  local_mocked_bindings(
    create_and_add_contact_from_personnel_list = mailing,
    .package = "CoAirSensor", .env = .env
  )
  capture
}

f08_participants <- function() {
  data.frame(FirstName = "Synthetic", LastName = "Participant", Email = "person@example.test")
}

f08_list_paths <- c(
  "/API/v3/directories/DIR-test/mailinglists",
  "/API/v3/directories/DIR-test/mailinglists/LIST-test/contacts"
)
f08_distribution_path <- "/API/v3/distributions"

test_that("TC-F08-001: distribution honors the host and defaults to USF", {
  capture <- f08_capture_requests()
  distribute_qualtrics_survey("dummy-token", "LIB-test", "MSG-test", "LIST-test", "Test", "SURVEY-test")
  distribute_qualtrics_survey("dummy-token", "LIB-test", "MSG-test", "LIST-test", "Test", "SURVEY-test",
                             base_url = "https://ca1.qualtrics.com")
  expect_identical(capture$requests, paste0("POST ",
    c("https://usf.az1.qualtrics.com", "https://ca1.qualtrics.com"), f08_distribution_path))
})

test_that("TC-F08-002: the mailing-list helper uses the chosen host for both requests", {
  capture <- f08_capture_requests()
  create_and_add_contact_from_personnel_list("dummy-token", "DIR-test", "Test", f08_participants())
  expect_identical(capture$requests, paste0("POST https://usf.az1.qualtrics.com", f08_list_paths))
  capture$requests <- character()
  create_and_add_contact_from_personnel_list("dummy-token", "DIR-test", "Test", f08_participants(),
                                             base_url = "https://ca1.qualtrics.com")
  expect_identical(capture$requests, paste0("POST https://ca1.qualtrics.com", f08_list_paths))
})

f08_expect_send_hosts <- function(send, ...) {
  capture <- f08_capture_requests()
  current_date <- as.Date("2026-03-01")
  local_mocked_bindings(
    get_weekly_log = function(...) {
      tibble::tibble(
        OriginDate = c(current_date, current_date, current_date + 7),
        Action = c("CreateSurvey", "RetrieveResponse", "RetrieveResponse"),
        SaveData = c("SURVEY-test", "response.csv", "other-week.csv")
      )
    },
    get_monthly_log = function(...) {
      data.frame(OriginDate = current_date, Action = "CreateSurvey", SaveData = "SURVEY-test")
    },
    check_folder_and_file_structure = function(...) TRUE,
    get_weekly_personnel_list = function(...) f08_participants(),
    get_main_personnel_list = function(...) f08_participants(),
    get_unresponsed_personnel_list = function(file_name, ...) {
      expect_identical(file_name, "response.csv")
      f08_participants()
    },
    write_to_weekly_log = function(...) invisible(NULL),
    write_to_monthly_log = function(...) invisible(NULL),
    .package = "CoAirSensor"
  )
  arguments <- list(
    current_date = current_date, qualtrics_api_key = "dummy-token", directory_id = "DIR-test",
    library_id = "LIB-test", message_id = "MSG-test", ...
  )
  expected_paths <- c(f08_list_paths, f08_distribution_path)
  do.call(send, arguments)
  expect_identical(capture$requests, paste0("POST https://usf.az1.qualtrics.com", expected_paths))
  capture$requests <- character()
  do.call(send, c(arguments, list(base_url = "https://ca1.qualtrics.com")))
  expect_identical(capture$requests, paste0("POST https://ca1.qualtrics.com", expected_paths))
}

test_that("TC-F08-003: the weekly survey sender uses one host for all requests", {
  f08_expect_send_hosts(qualtrics_send_weekly_survey)
})

test_that("TC-F08-004: the monthly survey sender uses one host for all requests", {
  f08_expect_send_hosts(qualtrics_send_monthly_survey)
})

test_that("TC-F08-005: the weekly reminder sender uses one host for all requests", {
  f08_expect_send_hosts(qualtrics_send_reminder_email, upload_root_folder = "unused-test-root")
})
