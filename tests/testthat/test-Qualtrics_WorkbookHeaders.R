# REQ-F01-001: the user-approved workbook headings are the interface contract.
# Specify the fixture independently; do not derive it from production setup.
write_canonical_qualtrics_workbook <- function(path) {
  monitors <- data.frame(
    Label = c("CN-PUBLIC", "PA-PRIVATE", "PA-PUBLIC", "CN-SHORT"),
    Type = c("Clarity", "PurpleAir", "PurpleAir", "Clarity"),
    `Hardware ID` = c("H1", "H2", "H3", "H4"),
    `API ID` = c("DTEST01", "555001", "555002", "DTEST02"),
    `Dashboard/API Organization ID` = rep("ORGTEST", 4),
    `Location Short Code` = c("SITE-A", "SITE-B", "SITE-C", "X"),
    `Deployed Site Location` = c("Park A", "Private B", "School C", "Short D"),
    `Data Sharing Setting` = c("public", "private", "public", "public"),
    Owner = rep("Test Owner", 4),
    check.names = FALSE
  )
  hosts <- data.frame(
    `Long Name of Location` = c("Park A", "School C", "Short D"),
    `Dashboard/Map Location Name` = c("Park", "School", "Short"),
    `Short Code` = c("SITE-A", "SITE-C", "X"),
    `Host Contact Person` = c("Alex Avery", "Casey Cole", "Skip Short"),
    `Host Title` = rep("Host", 3),
    Email = c("alex@example.test", "casey@example.test", "skip@example.test"),
    Cellphone = rep("000-000-0000", 3),
    check.names = FALSE
  )

  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2)
  openxlsx::addWorksheet(workbook, "SitesAndHosts")
  openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2)
  openxlsx::saveWorkbook(workbook, path, overwrite = TRUE)
}

test_that("TC-F01-001: Qualtrics metadata reads canonical sharing headings", {
  records_root <- withr::local_tempdir()
  write_canonical_qualtrics_workbook(
    file.path(records_root, "CAMNMonitorTracking.xlsx")
  )
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = records_root))

  monitors <- read_monitor_info_from_monitor_tracking("Qualtrics")

  # The public SITE-A and SITE-C rows retain their device/site associations.
  expect_equal(
    dplyr::select(monitors, DeviceID, ShortCode, SiteName),
    tibble::tibble(
      DeviceID = c("DTEST01", "555002"),
      ShortCode = c("SITE-A", "SITE-C"),
      SiteName = c("Park A", "School C")
    )
  )
})

test_that("TC-F01-002: snapshot monitor sites read canonical location headings", {
  upload_root <- withr::local_tempdir()
  snapshot_directory <- file.path(upload_root, "CSV", "QATimeshift")
  dir.create(snapshot_directory, recursive = TRUE)
  write_canonical_qualtrics_workbook(
    file.path(snapshot_directory, "CAMNMonitorTracking_2026-04-01.xlsx")
  )

  monitors <- get_monitor_sites(as.Date("2026-04-15"), root_folder = upload_root)

  expect_equal(
    dplyr::select(monitors, DeviceID, ShortCode, SiteName),
    tibble::tibble(
      DeviceID = c("DTEST01", "555002"),
      ShortCode = c("SITE-A", "SITE-C"),
      SiteName = c("Park A", "School C")
    )
  )
})

test_that("TC-F01-003: snapshot personnel read canonical host and code headings", {
  upload_root <- withr::local_tempdir()
  snapshot_directory <- file.path(upload_root, "CSV", "QATimeshift")
  dir.create(snapshot_directory, recursive = TRUE)
  write_canonical_qualtrics_workbook(
    file.path(snapshot_directory, "CAMNMonitorTracking_2026-04-01.xlsx")
  )

  personnel <- get_weekly_personnel_list(
    as.Date("2026-04-15"),
    root_folder = upload_root
  )

  expect_equal(
    personnel,
    tibble::tibble(
      Name = c("Alex Avery", "Casey Cole"),
      Email = c("alex@example.test", "casey@example.test"),
      SiteShortCode = c("SITE-A", "SITE-C"),
      FirstName = c("Alex", "Casey"),
      LastName = c("Avery", "Cole")
    )
  )
})
