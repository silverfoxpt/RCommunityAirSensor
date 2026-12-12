expect_clarity_replay_archives <- function(root, report_data, ids, reference = FALSE) {
  archive <- if (reference) "Clarity-Reference" else "Clarity"
  folder <- file.path(root, "CSV", archive, "Clarity.2026-04-01.2026-04-30")
  prefix <- if (reference) "260401-260430_" else "20260401-20260430_CN_"
  counts <- vapply(c("day", "hour"), function(period) {
    frequency <- if (period == "day") "Daily" else "Hourly"
    path_pattern <- paste0("^", prefix, ".*_", frequency, "\\.csv$")
    files <- list.files(folder, pattern = path_pattern, full.names = TRUE)
    id_pattern <- paste0("^", prefix, "([[:alnum:]]+)[_-].*$")
    file_ids <- sub(id_pattern, "\\1", basename(files))
    expect_identical(sort(file_ids), sort(ids))

    metric <- if (period == "day") "pm2_5ConcMass24HourMean" else "pm2_5ConcMass1HourMean"
    measurements <- paste0(metric, c(".raw", ".value"))
    fields <- c(
      "datasourceId", "sourceId", "sourceType", "outputFrequency",
      "startOfPeriod", "endOfPeriod", measurements
    )
    # CSV columns containing only missing measurements still represent numbers.
    column_types <- do.call(readr::cols, stats::setNames(rep(list(readr::col_double()), 2L), measurements))
    inputs <- Filter(function(report) report$outputFrequency[[1L]] == period, report_data)
    input <- dplyr::bind_rows(lapply(inputs, function(report) report[, fields]))
    input[measurements] <- lapply(input[measurements], as.double)
    for (i in seq_along(files)) {
      actual <- readr::read_csv(files[[i]], col_types = column_types, show_col_types = FALSE)
      expected <- input[input$datasourceId == file_ids[[i]], ]
      expect_gt(nrow(expected), 0L)
      expect_equal(actual[, fields], expected, info = basename(files[[i]]))
    }
    length(files)
  }, integer(1))
  expect_length(list.files(folder, pattern = "\\.csv$"), sum(counts))
}

test_that("ISSUE-09: Clarity replay preserves sensor and reference rows and completes the month", {
  root <- download_replay_root(withr::local_tempdir())
  withr::local_options(httptest2.mock.paths = testthat::test_path("fixtures"))
  reports <- list()
  local_mocked_bindings(
    clarity_fetch_csv_from_url_through_httr2 = function(url, reportId) {
      expect_type(url, "character")
      expect_length(url, 1L)
      report <- readr::read_csv(
        testthat::test_path("fixtures", "amazons3", "historical", reportId, paste0(reportId, ".csv")),
        show_col_types = FALSE, name_repair = "unique_quiet"
      )
      reports[[reportId]] <<- report
      report
    },
    .package = "CoAirSensor"
  )
  warnings <- character()
  withCallingHandlers(
    httptest2::with_mock_api(
      save_clarity_to_csv(as.Date("2026-05-02"), root, root, "REDACTED_CLARITY_SAMPLE_KEY")
    ),
    warning = function(condition) {
      warnings <<- c(warnings, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(warnings, c(
    "Skipping unlisted Clarity datasource IDs for Daily data: DJMZR0558, DSBZR5076",
    "Skipping unlisted Clarity datasource IDs for Hourly data: DJMZR0558, DSBZR5076"
  ))

  expect_setequal(names(reports), c("JB3PMDEN8U", "JBA76DTATM", "JBUT7VYDXJ", "JBWVGQEQZA"))
  # The tracked workbook defines the devices selected for this replay.
  sensor_ids <- c(
    "DBBZF7614", "DCPBW0873", "DDVSM6797", "DFHCH1094", "DHFAN0350", "DIIFF8249",
    "DIXNS3805", "DJKLH2034", "DJKZB2341", "DPBRS7478", "DPBUF7716", "DRHEW5865",
    "DRQPE4506", "DRSHV5775", "DVBLZ3967", "DVLVC4264", "DWIHP2270", "DWMFT9519",
    "DXWDI9782", "DXWZH5118", "DYKLN2140", "DZBYA9467", "DZYFJ6640"
  )
  expect_clarity_replay_archives(root, reports, sensor_ids)
  expect_clarity_replay_archives(root, reports, c("DAYCD0657", "DQVRH5452"), reference = TRUE)
  expect_equal(
    utils::read.csv(file.path(root, "CSV", "Exports", "ClarityLog.csv")),
    data.frame(OriginDate = "2026-04-01", Complete = "COMPLETED")
  )
})

test_that("ISSUE-12: Clarity requests the exclusive next-month UTC boundary", {
  root <- download_replay_root(withr::local_tempdir())
  request_body <- NULL
  local_mocked_bindings(
    req_perform = function(req, ...) {
      request_body <<- req$body$data
      stop("Stopped at the synthetic HTTP boundary")
    },
    .package = "httr2"
  )

  for (period in c("day", "hour")) {
    expect_error(
      save_clarity_to_csv(as.Date("2024-03-02"), root, root, "synthetic", period),
      "Stopped at the synthetic HTTP boundary"
    )
    expect_identical(request_body$outputFrequency, period)
    expect_identical(request_body$startTime, "2024-02-01T00:00:00Z")
    # Clarity v2 includes startTime and excludes endTime.
    expect_identical(request_body$endTime, "2024-03-01T00:00:00Z")
  }
})

test_that("TC-CLARITY-TRACKING-001: unlisted Clarity datasources warn and stay out of the archive", {
  root <- withr::local_tempdir()
  suppressMessages(setup_folder_and_file_structure(root))
  workbook <- openxlsx::createWorkbook()
  for (sheet in c("MonitorStatus", "ReferenceSiteData", "SitesAndHosts")) {
    openxlsx::addWorksheet(workbook, sheet)
  }
  monitors <- data.frame(
    Label = c("CN-active", "CN-inactive"), Type = "Clarity", `Hardware ID` = "NODE",
    `API ID` = c("D_TRACKED", "D_INACTIVE"),
    `Dashboard/API Organization ID` = c("ORG001", ""),
    `Location Short Code` = "SITE", `Deployed Site Location` = "Synthetic site",
    `Data Sharing Setting` = "public", Owner = "Owner", check.names = FALSE
  )
  references <- data.frame(
    `Datasource ID` = "D_REFERENCE", `Site Name` = "Reference", `Short Code` = "REF",
    `Collect PM2.5` = TRUE, `Collect NO2` = TRUE, check.names = FALSE
  )
  hosts <- data.frame(
    `Long Name of Location` = "Synthetic site", `Dashboard/Map Location Name` = "Site",
    `Short Code` = "SITE", `Host Contact Person` = "Test Host", `Host Title` = "Host",
    Email = "host@example.test", Cellphone = "000-000-0000", check.names = FALSE
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2)
  openxlsx::writeData(workbook, "ReferenceSiteData", references, startRow = 2)
  openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2)
  openxlsx::saveWorkbook(workbook, file.path(root, "CAMNMonitorTracking.xlsx"))

  local_mocked_bindings(
    clarity_get_organization_data = function(...) data.frame(
      datasourceId = c("D_TRACKED", "D_INACTIVE", "D_UNKNOWN", "D_UNKNOWN", "D_UNLISTED_REF"),
      sourceId = c("NODE-1", "NODE-2", "NODE-3", "NODE-3", "R-OUTSIDE"),
      startOfPeriod = "2026-04-01T00:00:00Z", endOfPeriod = "2026-04-01T01:00:00Z",
      pm25 = c(12, 24, 36, 48, 60)
    ),
    .package = "CoAirSensor"
  )

  expect_warning(
    save_clarity_to_csv(as.Date("2026-05-02"), root, root, "synthetic", "hour"),
    "Skipping unlisted Clarity datasource IDs for Hourly data: D_UNKNOWN, D_UNLISTED_REF",
    fixed = TRUE
  )
  month <- "Clarity.2026-04-01.2026-04-30"
  files <- list.files(file.path(root, "CSV", "Clarity", month), full.names = TRUE)
  expect_identical(basename(files), "20260401-20260430_CN_D_TRACKED-Owner_SITE_Hourly.csv")
  expect_equal(utils::read.csv(files)[c("datasourceId", "pm25")],
               data.frame(datasourceId = "D_TRACKED", pm25 = 12))
  expect_length(list.files(file.path(root, "CSV", "Clarity-Reference", month)), 0L)
  expect_equal(utils::read.csv(file.path(root, "CSV", "Exports", "ClarityLog.csv")),
               data.frame(OriginDate = "2026-04-01", Complete = "COMPLETED"))
})
