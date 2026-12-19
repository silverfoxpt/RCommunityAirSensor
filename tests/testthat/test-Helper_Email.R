test_that(".send_email_smtp2go_request builds the expected request and returns the response body", {
  captured <- new.env(parent = emptyenv())

  result <- .send_email_smtp2go_request(
    payload = list(
      sender = "sender@example.com",
      to = list("recipient@example.com"),
      subject = "Test Email",
      text_body = "This is a test message"
    ),
    api_key = "test-api-key",
    request_fun = function(url) {
      captured$url <- url
      list()
    },
    req_method_fun = function(req, method) {
      captured$method <- method
      req
    },
    req_headers_fun = function(req, ...) {
      captured$headers <- list(...)
      req
    },
    req_body_json_fun = function(req, body) {
      captured$body <- body
      req
    },
    req_perform_fun = function(req) {
      captured$performed <- TRUE
      list(response = list(message = "sent", id = 123))
    },
    resp_body_json_fun = function(resp) {
      resp$response
    }
  )

  expect_equal(captured$url, "https://api.smtp2go.com/v3/email/send")
  expect_equal(captured$method, "POST")
  expect_equal(
    captured$headers,
    list(
      "Content-Type" = "application/json",
      "X-Smtp2go-Api-Key" = "test-api-key",
      "accept" = "application/json"
    )
  )
  expect_equal(
    captured$body,
    list(
      sender = "sender@example.com",
      to = list("recipient@example.com"),
      subject = "Test Email",
      text_body = "This is a test message"
    )
  )
  expect_true(isTRUE(captured$performed))
  expect_equal(result, list(message = "sent", id = 123))
})

test_that(".send_email_smtp2go_request propagates request failures", {
  expect_error(
    .send_email_smtp2go_request(
      payload = list(sender = "sender@example.com"),
      api_key = "test-api-key",
      request_fun = function(url) list(),
      req_method_fun = function(req, method) req,
      req_headers_fun = function(req, ...) req,
      req_body_json_fun = function(req, body) req,
      req_perform_fun = function(req) {
        stop("simulated request failure")
      },
      resp_body_json_fun = function(resp) resp
    ),
    "simulated request failure"
  )
})

test_that("TC-F19-002: HTTP 200 processing failures raise an SMTP2GO error", {
  send_with_reply <- function(data) {
    reply <- list(request_id = "synthetic-200", data = data)
    response <- httr2::response(
      status_code = 200L,
      headers = list("Content-Type" = "application/json"),
      body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE)))
    )
    .send_email_smtp2go_request(
      payload = list(to = c("one@example.test", "two@example.test")),
      api_key = "dummy",
      req_perform_fun = function(req) response
    )
  }

  accepted <- list(succeeded = 2L, failed = 0L, failures = list(), email_id = "synthetic-email")
  expect_identical(send_with_reply(accepted), list(request_id = "synthetic-200", data = accepted))
  partial <- list(
    succeeded = 1L, failed = 1L,
    failures = list(list(recipient = "two@example.test", reason = "Synthetic rejection"))
  )
  expect_error(send_with_reply(partial), "accepted 1, failed 1.*two@example[.]test.*Synthetic rejection")

  expect_error(send_with_reply(list(succeeded = 0L, failed = 2L)),
    "accepted 0, failed 2",
    fixed = TRUE
  )
  expect_error(send_with_reply(list(succeeded = 1L, failures = list("Synthetic rejection"))),
    "accepted 1, failed unknown",
    fixed = TRUE
  )
})

test_that("MQ-U08: SMTP2GO acceptance requires a positive succeeded count", {
  expect_no_error(require_smtp2go_acceptance(list(data = list(succeeded = 1L))))

  for (reply in list(list(data = list(succeeded = 0L)), list(request_id = "synthetic"))) {
    expect_error(require_smtp2go_acceptance(reply), "SMTP2GO did not confirm email acceptance", fixed = TRUE)
  }
})

with_mocked_send_email_helper <- function(mock, code) {
  # Temporarily swap the internal helper so the exported wrappers stay isolated.
  namespace <- asNamespace("CoAirSensor")
  original <- get(".send_email_smtp2go_request", envir = namespace)

  unlockBinding(".send_email_smtp2go_request", namespace)
  assign(".send_email_smtp2go_request", mock, envir = namespace)
  lockBinding(".send_email_smtp2go_request", namespace)

  on.exit(
    {
      unlockBinding(".send_email_smtp2go_request", namespace)
      assign(".send_email_smtp2go_request", original, envir = namespace)
      lockBinding(".send_email_smtp2go_request", namespace)
    },
    add = TRUE
  )

  force(code)
}

test_that("TC-F19-001: both SMTP2GO helpers send a flat array of recipient strings", {
  attachment <- tempfile(fileext = ".txt")
  writeLines("Synthetic attachment", attachment)
  withr::defer(unlink(attachment))
  build_request <- .send_email_smtp2go_request
  first <- "one@example.test"
  second <- "two@example.test"
  cases <- list(
    list(input = first, expected = list(first)),
    list(input = c(first, second), expected = list(first, second)),
    list(input = c(first = first, second = second), expected = list(first, second))
  )

  with_mocked_send_email_helper(
    function(payload, api_key) {
      build_request(
        payload, api_key,
        req_perform_fun = function(req) {
          wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
          json <- grep("^\\{", wire, value = TRUE)
          jsonlite::fromJSON(json, simplifyVector = FALSE)$to
        },
        resp_body_json_fun = identity
      )
    },
    {
      for (case in cases) {
        plain <- send_email_smtp2go("dummy", "sender@example.test", case$input, "Test", "Synthetic")
        attached <- send_email_smtp2go_attachment(
          "dummy", "sender@example.test", case$input, "Test", "Synthetic", attachment
        )
        expect_identical(plain, case$expected)
        expect_identical(attached, case$expected)
      }
    }
  )
})

test_that("send_email_smtp2go forwards plain email payload to the helper", {
  captured <- new.env(parent = emptyenv())

  with_mocked_send_email_helper(
    function(payload, api_key, ...) {
      captured$payload <- payload
      captured$api_key <- api_key
      list(message = "sent")
    },
    {
      result <- send_email_smtp2go(
        api_key = "test-api-key",
        sender = "sender@example.com",
        recipient = "recipient@example.com",
        subject = "Test Email",
        text_body = "This is a test message"
      )

      expect_equal(
        captured$payload,
        list(
          sender = "sender@example.com",
          to = list("recipient@example.com"),
          subject = "Test Email",
          text_body = "This is a test message"
        )
      )
      expect_equal(captured$api_key, "test-api-key")
      expect_equal(result, list(message = "sent"))
    }
  )
})

test_that("ISSUE-08: attachment payload preserves the expected encoding and MIME type", {
  captured <- new.env(parent = emptyenv())
  # Create a real attachment path so the helper can base64-encode it.
  attachment_path <- file.path(withr::local_tempdir(), "report.txt")
  writeBin(charToRaw("abc"), attachment_path)

  with_mocked_send_email_helper(
    function(payload, api_key, ...) {
      captured$payload <- payload
      captured$api_key <- api_key
      list(message = "sent with attachment")
    },
    {
      result <- send_email_smtp2go_attachment(
        api_key = "test-api-key",
        sender = "sender@example.com",
        recipient = "recipient@example.com",
        subject = "Report",
        text_body = "Please find the report attached",
        attachment_path = attachment_path
      )

      expect_equal(
        captured$payload,
        list(
          sender = "sender@example.com",
          to = "recipient@example.com",
          subject = "Report",
          text_body = "Please find the report attached",
          attachments = list(
            list(
              filename = "report.txt",
              fileblob = "YWJj",
              mimetype = "text/plain"
            )
          )
        )
      )
      expect_equal(captured$api_key, "test-api-key")
      expect_equal(result, list(message = "sent with attachment"))
    }
  )
})
