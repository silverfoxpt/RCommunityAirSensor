# White-box. REQ-UT-005 requires the first and last dates of the previous month.
# The leap February filenames detect dependence on the run date's day number.
test_that("UT-006a: Clarity writers use the previous leap February on March 31", {
  root <- withr::local_tempdir()
  date <- as.Date("2024-03-31")
  save_clarity_aq_to_csv(
    "D_TEST", data.frame(datasourceId = "D_TEST"), "Owner", "SITE", "Hourly", root, date
  )
  save_clarity_aq_reference_to_csv(data.frame(datasourceId = "R_TEST"), "Hourly", root, date)

  expect_identical(sort(list.files(root)), c(
    "20240201-20240229_CN_D_TEST-Owner_SITE_Hourly.csv",
    "240201-240229_R_TEST_Hourly.csv"
  ))
})

# White-box. REQ-UT-018 requires a clear user-facing error for NULL reference data.
# Without reference data, the writer cannot form an archive filename with a datasource ID.
test_that("UT-006b: Clarity reference writer explains NULL data without writing a CSV", {
  root <- withr::local_tempdir()

  expect_error(
    save_clarity_aq_reference_to_csv(NULL, "Hourly", root, as.Date("2024-03-02")),
    "No Clarity reference data.*datasourceId"
  )
  expect_length(list.files(root, all.files = TRUE, no.. = TRUE), 0L)
})

# White-box. REQ-UT-018 requires a clear error for an empty reference table
# or any row without a datasource ID, including rows after the first one.
test_that("UT-006c: Clarity reference writer rejects empty and unidentified rows", {
  root <- withr::local_tempdir()
  date <- as.Date("2024-03-02")
  expect_error(
    save_clarity_aq_reference_to_csv(data.frame(datasourceId = character()), "Hourly", root, date),
    "No Clarity reference data"
  )
  for (reference in list(
    data.frame(sourceId = "R_TEST"),
    data.frame(datasourceId = c("R_TEST", NA_character_)),
    data.frame(datasourceId = c("R_TEST", " "))
  )) {
    expect_error(
      save_clarity_aq_reference_to_csv(reference, "Hourly", root, date),
      "Clarity reference.*datasourceId for every row"
    )
  }
  expect_length(list.files(root, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("TC-CLARITY-TRACKING-002: Clarity reference splitting returns an empty list for no matches", {
  local_mocked_bindings(
    read_reference_info_from_monitor_tracking = function(...) data.frame(DatasourceID = "R_TEST"),
    .package = "CoAirSensor"
  )
  measurements <- data.frame(sourceId = "D_TEST", datasourceId = "D_TEST")

  result <- split_clarity_reference_data_by_datasource(measurements, withr::local_tempdir())
  expect_type(result, "list")
  expect_length(result, 0L)
})

# White-box. REQ-UT-006 requires the device POST to forward the supplied dates,
# organization and frequency, with a datasource IDs array for that device.
test_that("UT-005a: Clarity POST limits history to the requested datasource", {
  request <- NULL
  local_mocked_bindings(
    req_perform = function(req, ...) {
      request <<- req
      httr2::response_json(body = list(reportId = "JOB0001"))
    },
    .package = "httr2"
  )

  report <- clarity_post_single_device_report(
    deviceID = "D_TEST", organization = "ORG_TEST", clarityKey = "synthetic",
    averageTime = "hour", startT = "2024-02-05T03:00:00Z", endT = "2024-02-05T08:00:00Z"
  )

  expect_identical(report$reportId, "JOB0001")
  expect_identical(request$method, "POST")
  expect_identical(httr2::url_parse(request$url)$path, "/v2/report-requests")
  expected <- list(
    org = "ORG_TEST", outputFrequency = "hour", report = "datasource-measurements",
    startTime = "2024-02-05T03:00:00Z", endTime = "2024-02-05T08:00:00Z",
    datasourceIds = list("D_TEST")
  )
  expect_named(request$body$data, names(expected), ignore.order = TRUE)
  expect_identical(request$body$data[names(expected)], expected)
})
