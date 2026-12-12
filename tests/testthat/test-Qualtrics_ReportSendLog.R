f20_report_fixture <- function() {
  scope <- parent.frame()
  root <- withr::local_tempdir(.local_envir = scope)
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = root), .local_envir = scope)
  date <- Sys.Date()
  dir.create(file.path(root, "CSV", "Exports"), recursive = TRUE)
  dir.create(file.path(root, "CSV", "Imports"))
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
  state$recipient_reads <- 0L
  state$email_calls <- 0L
  state$reply <- list(data = list(succeeded = 1L, failed = 0L, failures = list()))
  local_mocked_bindings(
    qualtrics_concentrate_data_from_responses_weekly = function(...) list(),
    qualtrics_concentrate_monthly_data_from_responses = function(...) {
      list(RawResponses = data.frame(EndDate = "2026-04-01"),
           UnresolvedMonitor = data.frame(Resolved = character()))
    },
    concentrate_unresolved_monitor_qualtrics = function(data, original) original,
    render_report_template = function(path, params, output_file) {
      dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
      writeLines("Synthetic report", output_file)
      state$outputs <- c(state$outputs, output_file)
    },
    get_main_personnel_list = function(...) {
      state$recipient_reads <- state$recipient_reads + 1L
      data.frame(Email = "maintainer@example.test")
    },
    send_email_smtp2go_attachment = function(...) {
      state$email_calls <- state$email_calls + 1L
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
