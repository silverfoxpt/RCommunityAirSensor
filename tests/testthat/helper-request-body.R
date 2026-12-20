request_json_body <- function(request) {
  expect_identical(httr2::req_get_body_type(request), "json")
  expect_identical(request$body$content_type, "application/json")
  # Use the request's JSON options so arrays and scalars behave as they do
  # when httr2 serializes the body for transport.
  data <- httr2::req_get_body(request)
  encoded <- do.call(jsonlite::toJSON, c(list(x = data), request$body$params))
  jsonlite::fromJSON(encoded, simplifyVector = FALSE)
}
