test_that("ISSUE-12: Clarity writers use the previous leap February on March 31", {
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

test_that("ISSUE-12: Clarity reference splitting handles an unmatched tracked station", {
  local_mocked_bindings(
    read_reference_info_from_monitor_tracking = function(...) data.frame(DatasourceID = "R_TEST"),
    .package = "CoAirSensor"
  )
  measurements <- data.frame(sourceId = "D_TEST", datasourceId = "D_TEST")

  # The helper documents a no-match result. The workflow disposition is open.
  expect_no_error(split_clarity_reference_data_by_datasource(measurements, withr::local_tempdir()))
})
