# White-box. REQ-UT-005 requires the inclusive dates of the previous month.
# February 2024 starts on the 1st and ends on the 29th for any March run date.
test_that("UT-008a: PurpleAir writer uses the previous leap February on March 31", {
  root <- withr::local_tempdir()
  save_aq_to_csv(
    "12345", data.frame(time_stamp = "2024-02-01T00:00:00Z"), "Owner", "SITE",
    "Hourly", root, as.Date("2024-03-31")
  )

  expect_identical(list.files(root), "20240201-20240229_PA_12345-Owner_SITE_Hourly_PM25-atm-alt-T-H.csv")
})

# Black-box. REQ-UT-007 requires readings to keep their sensor IDs and fields.
# The status contract maps JSON null to NA and preserves a genuine zero.
test_that("UT-007a: PurpleAir status preserves sensor IDs and distinguishes missing and zero", {
  sensor_ids <- c("12345", "123456")
  payload <- paste0(
    '{"fields":["sensor_index","humidity","temperature"],',
    '"data":[[123456,48,70],[12345,null,0]]}'
  )
  local_mocked_bindings(
    req_perform = function(req, ...) {
      httr2::response(headers = list("content-type" = "application/json"), body = charToRaw(payload))
    },
    .package = "httr2"
  )
  status <- get_multi_sensors_status(
    sensor_ids = sensor_ids,
    neededFields = "humidity,temperature",
    api_key = "synthetic",
    api_base_url = "https://status.example.test/v1"
  )

  actual_ids <- as.character(status$sensor_index)
  expect_identical(sort(actual_ids), sensor_ids)
  status <- status[match(sensor_ids, actual_ids), ]
  expect_equal(status$humidity, c(NA_real_, 48))
  expect_equal(status$temperature, c(0, 70))
})

# White-box. REQ-UT-007 requires a single comma-separated show_only value.
# Both documented vector types and the instant report's prejoined value must work.
test_that("UT-007b: PurpleAir status sends both full IDs as one query value", {
  requested_ids <- character()
  local_mocked_bindings(
    req_perform = function(req, ...) {
      requested_ids <<- c(requested_ids, httr2::url_parse(req$url)$query$show_only)
      httr2::response_json(body = list(fields = list("sensor_index"), data = list(list(12345))))
    },
    .package = "httr2"
  )

  for (ids in list(c(12345, 123456), c("12345", "123456"), "12345,123456")) {
    get_multi_sensors_status(ids, "sensor_index", "synthetic", "https://status.example.test/v1")
  }

  expect_identical(requested_ids, rep("12345,123456", 3L))
})

# White-box. REQ-UT-007 requires the requested sensor, fields and time bounds.
# The provider's fields array identifies each reading. JSON null maps to NA.
test_that("UT-007c: PurpleAir history preserves UTC times and named measurements", {
  payload <- paste0(
    '{"sensor_index":123456,"fields":["time_stamp","humidity","pm2.5_alt","pm2.5_atm"],',
    '"data":[[1706745600,45,0,12.5],[1706749200,48,2.5,null]]}'
  )
  request_url <- NULL
  local_mocked_bindings(
    req_perform = function(req, ...) {
      request_url <<- httr2::url_parse(req$url)
      httr2::response(headers = list("content-type" = "application/json"), body = charToRaw(payload))
    },
    .package = "httr2"
  )

  history <- get_single_sensor_data_custom(
    sensor_id = "123456",
    neededFields = "humidity,pm2.5_alt,pm2.5_atm",
    starting = 1706745600L,
    ending = 1706752800L,
    gap = 60L,
    api_key = "synthetic",
    api_base_url = "https://history.example.test/v1"
  )

  expect_identical(request_url$path, "/v1/sensors/123456/history")
  expect_identical(request_url$query[c("fields", "start_timestamp", "end_timestamp", "average")], list(
    fields = "humidity,pm2.5_alt,pm2.5_atm",
    start_timestamp = "1706745600",
    end_timestamp = "1706752800",
    average = "60"
  ))
  expect_identical(as.character(history$sensor_index), rep("123456", 2L))
  history <- history[order(history$time_stamp), ]
  expect_identical(history$time_stamp, c("2024-02-01T00:00:00Z", "2024-02-01T01:00:00Z"))
  expect_equal(history$humidity, c(45, 48))
  expect_equal(history$pm2.5_alt, c(0, 2.5))
  expect_equal(history$pm2.5_atm, c(12.5, NA_real_))
})
