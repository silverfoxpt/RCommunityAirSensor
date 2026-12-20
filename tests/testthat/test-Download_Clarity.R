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

# White-box. REQ-IT-003 requires the full previous UTC month in the provider request.
# Clarity v2 excludes endTime. A last-second endpoint cuts the window short.
test_that("IT-004a: Clarity requests the exclusive next-month UTC boundary", {
  root <- download_replay_root(withr::local_tempdir())
  request_body <- NULL
  download <- save_clarity_to_csv
  mockery::stub(download, "interactive", function() FALSE)
  local_mocked_bindings(
    req_perform = function(req, ...) {
      request_body <<- req$body$data
      stop("Stopped at the synthetic HTTP boundary")
    },
    .package = "httr2"
  )

  for (period in c("day", "hour")) {
    expect_message(
      download(as.Date("2024-03-02"), root, root, "synthetic", period),
      "Stopped at the synthetic HTTP boundary"
    )
    expect_identical(request_body$outputFrequency, period)
    expect_identical(request_body$startTime, "2024-02-01T00:00:00Z")
    # Clarity v2 includes startTime and excludes endTime.
    expect_identical(request_body$endTime, "2024-03-01T00:00:00Z")
  }
})

local_clarity_report_csv <- function(get_csv, .env = parent.frame()) {
  local_mocked_bindings(
    req_perform = function(req, ...) {
      switch(httr2::url_parse(req$url)$path,
        "/v2/report-requests" = httr2::response_json(body = list(reportId = "REPORT-TEST")),
        "/v2/report-requests/REPORT-TEST" = httr2::response_json(body = list(
          reportStatus = "succeeded", urls = list("https://clarity-report.example.test/data.csv")
        )),
        "/data.csv" = httr2::response(
          headers = list("content-type" = "text/csv"), body = charToRaw(get_csv())
        ),
        stop("Unexpected synthetic Clarity request")
      )
    },
    .package = "httr2", .env = .env
  )
}

# White-box. REQ-IT-005 requires invalid reports to be excluded from the archive.
# Verify that the monthly run reports the invalid report and that an unattended
# run leaves the archive and log untouched.
test_that("IT-005a: empty and unidentified Clarity CSV rows leave the month incomplete", {
  header <- "datasourceId,sourceId,startOfPeriod,endOfPeriod\n"
  payload <- NULL
  local_clarity_report_csv(function() payload)
  download <- save_clarity_to_csv
  mockery::stub(download, "interactive", function() FALSE)

  invalid <- paste0(
    header,
    "DBBZF7614,NODE-1,2026-04-01T00:00:00Z,2026-04-01T01:00:00Z\n",
    ",NODE-2,2026-04-01T00:00:00Z,2026-04-01T01:00:00Z\n"
  )
  cases <- list(
    list(csv = header, error = "No Clarity report REPORT-TEST data"),
    list(csv = invalid, error = "Clarity report REPORT-TEST.*datasourceId for every row")
  )
  for (case in cases) {
    root <- download_replay_root(withr::local_tempdir())
    log <- file.path(root, "CSV", "Exports", "ClarityLog.csv")
    writeLines(c("OriginDate,Complete", "2026-03-01,COMPLETED"), log)
    original <- readBin(log, "raw", n = file.size(log))
    payload <- case$csv

    expect_message(
      download(as.Date("2026-05-02"), root, root, "synthetic", "hour"),
      case$error
    )
    expect_identical(readBin(log, "raw", n = file.size(log)), original)
    archives <- file.path(root, "CSV", c("Clarity", "Clarity-Reference"))
    expect_length(list.files(archives, pattern = "\\.csv$", recursive = TRUE), 0L)
  }
})

clarity_tracking_root <- function(root, api_ids, organization_ids) {
  suppressMessages(setup_folder_and_file_structure(root))
  workbook <- openxlsx::createWorkbook()
  for (sheet in c("MonitorStatus", "ReferenceSiteData", "SitesAndHosts")) {
    openxlsx::addWorksheet(workbook, sheet)
  }
  monitors <- data.frame(
    Label = paste0("CN-", api_ids), Type = "Clarity", `Hardware ID` = "NODE",
    `API ID` = api_ids,
    `Dashboard/API Organization ID` = organization_ids,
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
  root
}

# White-box. REQ-F03-001 applies the same monthly decision to Clarity. Fake API
# reports let the real archive writer handle sensor and reference data.
test_that("TC-F03-007: Clarity prompts once after all requests and honors Y or N", {
  requests <- character()
  local_mocked_bindings(
    clarity_get_organization_data = function(orgID, clarityKey, averageTime, startT, endT) {
      requests <<- c(requests, paste(orgID, averageTime))
      if (fail_all || orgID != "ORG001" || averageTime != "hour") {
        stop("Simulated report failure")
      }
      data.frame(
        datasourceId = c("D_A", "D_REFERENCE"), sourceId = c("NODE-1", "R-REF"),
        startOfPeriod = "2026-04-01T00:00:00Z", endOfPeriod = "2026-04-01T01:00:00Z",
        pm25 = c(12, 24)
      )
    },
    .package = "CoAirSensor"
  )
  download <- save_clarity_to_csv
  mockery::stub(download, "interactive", function() TRUE)
  mockery::stub(download, "ask_yes_no", function(prompt) {
    prompts <<- prompts + 1L
    expect_match(prompt, "mark the month complete", fixed = TRUE)
    expect_identical(requests, c("ORG001 day", "ORG002 day", "ORG001 hour", "ORG002 hour"))
    expect_length(list.files(archives, recursive = TRUE), 0L)
    expect_equal(nrow(utils::read.csv(log)), 0L)
    answer == "Y"
  })

  cases <- list(
    list(answer = "N", fail_all = FALSE),
    list(answer = "Y", fail_all = FALSE),
    list(answer = "Y", fail_all = TRUE)
  )
  for (case in cases) {
    answer <- case$answer
    fail_all <- case$fail_all
    root <- clarity_tracking_root(withr::local_tempdir(), c("D_A", "D_B"), c("ORG001", "ORG002"))
    archives <- file.path(root, "CSV", c("Clarity", "Clarity-Reference"))
    log <- file.path(root, "CSV", "Exports", "ClarityLog.csv")
    requests <- character()
    prompts <- 0L

    expect_message(
      download(as.Date("2026-05-02"), root, root, "synthetic"),
      "ORG001 \\(daily\\), ORG002 \\(daily\\), .*ORG002 \\(hourly\\)"
    )
    expect_identical(prompts, 1L)
    files <- list.files(archives, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
    if (answer == "N" || fail_all) {
      expect_length(files, 0L)
    } else {
      expect_length(files, 2L)
      data <- dplyr::bind_rows(lapply(files, function(file) utils::read.csv(file)[c("datasourceId", "pm25")]))
      data <- dplyr::arrange(data, datasourceId)
      expect_equal(data, data.frame(datasourceId = c("D_A", "D_REFERENCE"), pm25 = c(12, 24)))
      expect_true(all(endsWith(files, "_Hourly.csv")))
    }
    if (answer == "Y") {
      expect_identical(utils::read.csv(log), data.frame(OriginDate = "2026-04-01", Complete = "COMPLETED"))
      save_clarity_to_csv(as.Date("2026-05-02"), root, root, "")
      expect_identical(prompts, 1L)
    } else {
      expect_equal(nrow(utils::read.csv(log)), 0L)
    }
  }
})

# A workbook containing only inactive monitors previously stopped before logging.
test_that("Clarity leaves the month unlogged when there are no eligible organizations", {
  root <- clarity_tracking_root(withr::local_tempdir(), "D_A", "")
  expect_error(
    save_clarity_to_csv(as.Date("2026-05-02"), root, root, "synthetic"),
    "No eligible Clarity organizations",
    fixed = TRUE
  )
  expect_equal(nrow(utils::read.csv(file.path(root, "CSV", "Exports", "ClarityLog.csv"))), 0L)
})

test_that("TC-CLARITY-TRACKING-001: unlisted Clarity datasources warn and stay out of the archive", {
  root <- clarity_tracking_root(withr::local_tempdir(), c("D_TRACKED", "D_INACTIVE"), c("ORG001", ""))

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
  expect_equal(
    utils::read.csv(files)[c("datasourceId", "pm25")],
    data.frame(datasourceId = "D_TRACKED", pm25 = 12)
  )
  expect_length(list.files(file.path(root, "CSV", "Clarity-Reference", month)), 0L)
  expect_equal(
    utils::read.csv(file.path(root, "CSV", "Exports", "ClarityLog.csv")),
    data.frame(OriginDate = "2026-04-01", Complete = "COMPLETED")
  )
})

# White-box. REQ-IT-005 requires partial downloads to complete and preserve
# missing and negative measurements for downstream QA/QC.
test_that("IT-005b: Clarity archives abnormal readings and completes a partial month", {
  root <- clarity_tracking_root(withr::local_tempdir(), c("D_A", "D_B"), "ORG001")
  payload <- paste0(
    "datasourceId,sourceId,startOfPeriod,endOfPeriod,pm2_5ConcMass1HourMean.value,no2Conc1HourMean.value\n",
    "D_A,NODE-1,2024-02-01T00:00:00Z,2024-02-01T01:00:00Z,,-2.5\n",
    "D_A,NODE-1,2024-02-01T01:00:00Z,2024-02-01T02:00:00Z,8.25,0\n"
  )
  csv_requests <- 0L
  local_clarity_report_csv(function() {
    csv_requests <<- csv_requests + 1L
    payload
  })

  run_download <- function() {
    suppressMessages(save_clarity_to_csv(as.Date("2024-03-02"), root, root, "synthetic", "hour"))
  }
  run_download()

  archive <- load_clarity_data_from_archive(as.Date("2024-02-01"), root_folder = root)
  expect_named(archive$Hourly, "D_A")
  actual <- archive$Hourly$D_A
  actual <- actual[order(actual$startOfPeriod), ]
  expect_identical(actual$startOfPeriod, c("2024-02-01T00:00:00Z", "2024-02-01T01:00:00Z"))
  expect_equal(actual$pm2_5ConcMass1HourMean.value, c(NA_real_, 8.25))
  expect_equal(actual$no2Conc1HourMean.value, c(-2.5, 0))

  error_csv <- file.path(
    root, "CSV", "Clarity", "Clarity.2024-02-01.2024-02-29",
    "20240201-20240229_CN_D_B-Owner_SITE_Hourly.csv"
  )
  expect_match(utils::read.csv(error_csv)[[1L]], "No data found", fixed = TRUE)

  expect_identical(csv_requests, 1L)
  run_download()
  expect_identical(csv_requests, 1L)
  expect_identical(
    utils::read.csv(file.path(root, "CSV", "Exports", "ClarityLog.csv")),
    data.frame(OriginDate = "2024-02-01", Complete = "COMPLETED")
  )
})
