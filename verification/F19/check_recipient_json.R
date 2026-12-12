# Capture the real httr2 request body and intercept the send before network I/O.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L), dir.exists(args[[1L]]))
email <- new.env()
email$`%>%` <- magrittr::`%>%`
sys.source(file.path(args[[1L]], "R", "Helper_Email.R"), envir = email)
build_request <- email$.send_email_smtp2go_request
email$.send_email_smtp2go_request <- function(payload, api_key) {
  build_request(
    payload, api_key,
    req_perform_fun = function(req) {
      wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
      json <- grep("^\\{", wire, value = TRUE)
      stopifnot(length(json) == 1L)
      jsonlite::fromJSON(json, simplifyVector = FALSE)$to
    },
    resp_body_json_fun = identity
  )
}

attachment <- tempfile(fileext = ".txt")
writeLines("Synthetic attachment", attachment)
first <- "one@example.test"
second <- "two@example.test"
both <- c(first, second)

plain <- function(to) email$send_email_smtp2go("dummy", "sender@example.test", to, "Test", "Synthetic")
attached <- function(to) {
  email$send_email_smtp2go_attachment("dummy", "sender@example.test", to, "Test", "Synthetic", attachment)
}
recipients <- list("Plain, one" = plain(first), "Plain, two" = plain(both),
                   "Attachment, one" = attached(first), "Attachment, two" = attached(both))
for (label in names(recipients)) {
  cat(label, ":", as.character(jsonlite::toJSON(recipients[[label]], auto_unbox = TRUE)), "\n")
}
if (identical(args[2L], "--fixed")) {
  stopifnot(identical(recipients[["Plain, one"]], list(first)),
            identical(recipients[["Plain, two"]], list(first, second)),
            identical(recipients[["Attachment, one"]], list(first)),
            identical(recipients[["Attachment, two"]], list(first, second)))
} else {
  stopifnot(identical(recipients[["Plain, one"]], list(first)),
            identical(recipients[["Plain, two"]], list(list(first, second))),
            identical(recipients[["Attachment, one"]], first),
            identical(recipients[["Attachment, two"]], list(first, second)))
}
