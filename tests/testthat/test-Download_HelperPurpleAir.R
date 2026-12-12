test_that("ISSUE-12: PurpleAir writer uses the previous leap February on March 31", {
  root <- withr::local_tempdir()
  save_aq_to_csv(
    "12345", data.frame(time_stamp = "2024-02-01T00:00:00Z"), "Owner", "SITE",
    "Hourly", root, as.Date("2024-03-31")
  )

  expect_identical(list.files(root), "20240201-20240229_PA_12345-Owner_SITE_Hourly_PM25-atm-alt-T-H.csv")
})
