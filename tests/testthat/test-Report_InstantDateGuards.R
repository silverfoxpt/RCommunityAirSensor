test_that("TEST-INR-812: both instant reports reject invalid dates and missing prior archives before side effects", {
  root <- withr::local_tempdir()
  upload <- file.path(root, "upload")
  records <- file.path(root, "records")
  dir.create(records)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  monitors <- data.frame(
    label = c("CN-1", "PA-1"), type = c("Clarity", "PurpleAir"), hardware_id = c("NODE0001", "PA1"),
    api_id = c("DTEST001", "123456"), org_id = "TEST-ORG", site_code = c("CNLAB", "PALAB"),
    site_name = c("Clarity test site", "PurpleAir test site"), sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  clarity_archive <- file.path(upload, "CSV", "Clarity", "Clarity.2026-04-01.2026-04-30")
  purpleair_archive <- file.path(upload, "CSV", "PurpleAir", "PurpleAir.2026-04-01.2026-04-30")
  dir.create(clarity_archive)
  dir.create(purpleair_archive)
  clarity <- data.frame(
    datasourceId = "DTEST001", sourceId = "NODE0001", sourceType = "node", outputFrequency = "hour",
    startOfPeriod = "2026-04-01T00:00:00Z", endOfPeriod = "2026-04-01T01:00:00Z",
    locationLatitude = 28, locationLongitude = -82,
    pm2_5ConcMass1HourMean.raw = 12, pm2_5ConcMass1HourMean.value = 10,
    no2Conc1HourMean.raw = 9, no2Conc1HourMean.value = 8,
    temperatureInternal1HourMean.raw = 25, temperatureInternal1HourMean.value = 24,
    relHumidInternal1HourMean.raw = 45, relHumidInternal1HourMean.value = 44
  )
  purpleair <- data.frame(
    time_stamp = "2026-04-01T00:00:00Z", sensor_index = "123456",
    pm2.5_atm = 12, pm2.5_alt = 10, pm2.5_cf_1 = 8, temperature = 70, humidity = 42
  )
  utils::write.csv(clarity, file.path(clarity_archive, "20260401-20260430_CN_DTEST001-Test_CNLAB_Hourly.csv"),
                   row.names = FALSE)
  utils::write.csv(purpleair, file.path(purpleair_archive, "20260401-20260430_PA_123456-Test_PALAB_Hourly.csv"),
                   row.names = FALSE)
  expect_named(load_clarity_data_from_archive(as.Date("2026-04-01"), upload)$Hourly, "DTEST001")
  expect_named(load_purple_air_data_from_archive(as.Date("2026-04-01"), upload)$Hourly, "123456")

  snapshot <- function() {
    paths <- sort(list.files(root, all.files = TRUE, recursive = TRUE, full.names = TRUE,
                             include.dirs = TRUE, no.. = TRUE))
    list(paths = paths, hashes = tools::md5sum(paths[!dir.exists(paths)]))
  }
  before <- snapshot()
  expect_false(anyNA(before$hashes))

  calls <- character()
  reject_call <- function(operation) {
    force(operation)
    function(...) {
      calls <<- c(calls, operation)
      stop("Unexpected call: ", operation, call. = FALSE)
    }
  }
  local_mocked_bindings(
    clarity_get_organization_status = reject_call("Clarity status"),
    clarity_get_organization_data = reject_call("Clarity history"),
    get_multi_sensors_status = reject_call("PurpleAir status"),
    get_single_sensor_data_custom = reject_call("PurpleAir history"),
    render_report_template = reject_call("report render"),
    .package = "CoAirSensor"
  )

  workflows <- list(Clarity = generate_clarity_instant_report, PurpleAir = generate_purple_air_instant_report)
  credentials <- list(
    Clarity = list(clarity_api_key = "synthetic"),
    PurpleAir = list(api_key = "synthetic", rate_delay_seconds = 0)
  )
  common <- list(upload_root_folder = upload, records_root_folder = records, request_pause_seconds = 0)
  for (provider in names(workflows)) {
    cases <- list(
      malformed = list(date = "not-a-date", error = "current_date must specify one valid date"),
      future = list(date = as.Date("2099-04-02"), error = "current_date cannot select a future date"),
      missing_archive = list(date = as.Date("2026-04-02"),
                             error = paste0("No ", provider, " archive files for 2026-03-01"))
    )
    for (name in names(cases)) {
      case <- cases[[name]]
      context <- paste(provider, name)
      arguments <- c(list(current_date = case$date), common, credentials[[provider]])
      expect_error(do.call(workflows[[provider]], arguments), case$error, fixed = TRUE, info = context)
      expect_identical(calls, character(), info = context)
      expect_identical(snapshot(), before, info = context)
    }
  }

  empty_archive <- file.path(upload, "CSV", "Clarity", "Clarity.2026-03-01.2026-03-31")
  dir.create(empty_archive)
  writeLines("datasourceId,startOfPeriod", file.path(empty_archive, "CL_Hourly_DTEST001-Test.csv"))
  before <- snapshot()
  expect_error(do.call(generate_clarity_instant_report,
                       c(list(current_date = as.Date("2026-04-02")), common, credentials$Clarity)),
               "No usable Clarity archive measurements for 2026-03-01", fixed = TRUE)
  expect_length(calls, 0L)
  expect_identical(snapshot(), before)
})
