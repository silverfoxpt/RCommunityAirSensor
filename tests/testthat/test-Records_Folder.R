# REQ-F04-001: explicit records_folder wins; omission uses RECORDS_ROOT_FOLDER.
# Fixture schemas/identities are specified independently of production setup.
# Real analysis date arithmetic still requires the separate F-17 attachment.
suppressPackageStartupMessages(library(lubridate))

f04_context <- function(root) {
  paths <- list(a = file.path(root, "A"), b = file.path(root, "B"),
                output = file.path(root, "output"), template = file.path(root, "dummy.Rmd"))
  for (name in c("a", "b")) {
    dir.create(paths[[name]])
    tag <- toupper(name)
    monitors <- data.frame(
      Label = c(paste0("CN-", tag), paste0("PA-", tag)),
      Type = c("Clarity", "PurpleAir"), `Hardware ID` = c("NODE", "PLANTOWER"),
      `API ID` = c(paste0("D_", tag), if (name == "a") "555001" else "555002"),
      `Dashboard/API Organization ID` = rep("ORG0001", 2),
      `Location Short Code` = rep(paste0("REF-", tag), 2),
      `Deployed Site Location` = rep(paste(tag, "site"), 2),
      `Data Sharing Setting` = rep("public", 2), Owner = rep("Synthetic owner", 2),
      check.names = FALSE
    )
    references <- data.frame(
      `Datasource ID` = paste0("R_", tag), `Site Name` = paste(tag, "reference"),
      `Short Code` = paste0("REF-", tag), `Collect PM2.5` = TRUE, `Collect NO2` = TRUE,
      check.names = FALSE
    )
    hosts <- data.frame(
      `Long Name of Location` = paste(tag, "site"), `Dashboard/Map Location Name` = tag,
      `Short Code` = paste0("REF-", tag), `Host Contact Person` = "Synthetic Host",
      `Host Title` = "Host", Email = "host@example.test", Cellphone = "000-000-0000",
      check.names = FALSE
    )
    workbook <- openxlsx::createWorkbook()
    for (sheet in c("MonitorStatus", "ReferenceSiteData", "SitesAndHosts")) {
      openxlsx::addWorksheet(workbook, sheet)
    }
    openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2)
    openxlsx::writeData(workbook, "ReferenceSiteData", references, startRow = 2)
    openxlsx::writeData(workbook, "SitesAndHosts", hosts, startRow = 2)
    openxlsx::saveWorkbook(workbook, file.path(paths[[name]], "CAMNMonitorTracking.xlsx"))
  }
  invisible(utils::capture.output(setup_folder_and_file_structure(paths$output)))
  writeLines("Synthetic template; rendering is stubbed.", paths$template)
  paths
}

f04_metadata_stop <- function(workflow, capture) {
  actual_reader <- read_monitor_info_from_monitor_tracking
  mockery::stub(workflow, "read_monitor_info_from_monitor_tracking", function(...) {
    capture$environment_at_read <- Sys.getenv("RECORDS_ROOT_FOLDER")
    capture$selected <- actual_reader(...)
    stop("F04_STOP_BEFORE_API", call. = FALSE)
  })
  workflow
}

f04_write_archives <- function(root) {
  for (platform in c("Clarity", "Clarity-Reference", "PurpleAir")) {
    prefix <- if (platform == "PurpleAir") "PurpleAir" else "Clarity"
    directory <- file.path(root, "CSV", platform, paste0(prefix, ".2026-04-01.2026-04-30"))
    dir.create(directory, recursive = TRUE)
    for (frequency in c("Daily", "Hourly")) {
      if (platform == "PurpleAir") {
        data <- data.frame(time_stamp = "2026-04-01T00:00:00Z", pm2.5_alt = 1, pm2.5_atm = 2)
        filename <- paste0("PA_", frequency, "_555002-test.csv")
      } else {
        data <- data.frame(datasourceId = if (platform == "Clarity") "D_B" else "R_B")
        filename <- paste0("Example_", frequency, ".csv")
      }
      utils::write.csv(data, file.path(directory, filename), row.names = FALSE)
    }
  }
}

test_that("TC-F04-001: monitor readers use explicit records and retain positional filtering", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  for (type in c("Clarity", "PurpleAir", "Qualtrics")) {
    actual <- read_monitor_info_from_monitor_tracking(type, records_folder = context$b)
    expected_ids <- switch(type, Clarity = "D_B", PurpleAir = "555002",
                           Qualtrics = c("D_B", "555002"))
    expect_equal(actual$DeviceID, expected_ids, info = type)
    if (type != "Qualtrics") expect_equal(actual$Subtype, "Co-located", info = type)
  }
  filtered <- read_monitor_info_from_monitor_tracking("PurpleAir", "555002", records_folder = context$b)
  expect_equal(filtered$DeviceID, "555002")
  expect_equal(read_monitor_info_from_monitor_tracking("PurpleAir")$DeviceID, "555001")
  expect_equal(read_monitor_info_from_monitor_tracking("Clarity")$DeviceID, "D_A")
  expect_identical(Sys.getenv("RECORDS_ROOT_FOLDER"), context$a)
})

test_that("TC-F04-002: reference readers and nested shortcodes share explicit records", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  expect_equal(read_reference_info_from_monitor_tracking(records_folder = context$b)$DatasourceID, "R_B")
  expect_equal(get_reference_site_shortcodes(records_folder = context$b), "REF-B")
  expect_equal(read_reference_info_from_monitor_tracking()$DatasourceID, "R_A")
  expect_equal(get_reference_site_shortcodes(), "REF-A")
  expect_identical(Sys.getenv("RECORDS_ROOT_FOLDER"), context$a)
})

test_that("TC-F04-003: Clarity reference splitting honors explicit and default records", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  combined <- tibble::tibble(datasourceId = c("R_A", "R_B"), sourceId = c("R-SOURCE-A", "R-SOURCE-B"))
  expect_named(split_clarity_reference_data_by_datasource(combined, records_folder = context$b), "R_B")
  expect_named(split_clarity_reference_data_by_datasource(combined), "R_A")
})

test_that("TC-F04-004: both download entry points pass the validated records folder", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  for (platform in c("PurpleAir", "Clarity")) {
    capture <- new.env(parent = emptyenv())
    workflow <- if (platform == "PurpleAir") save_purpleAir_to_csv else save_clarity_to_csv
    workflow <- f04_metadata_stop(workflow, capture)
    arguments <- list(current_date = as.Date("2026-05-02"), root_folder = context$output,
                      records_folder = context$b)
    arguments[[if (platform == "PurpleAir") "purpleair_api_key" else "clarity_api_key"]] <- "unused-key"
    expect_error(do.call(workflow, arguments), "F04_STOP_BEFORE_API", fixed = TRUE)
    expect_equal(capture$selected$DeviceID, if (platform == "PurpleAir") "555002" else "D_B")
    expect_equal(capture$selected$Subtype, "Co-located")
    expect_identical(capture$environment_at_read, context$a)
  }
})

test_that("TC-F04-005: monthly analysis loaders propagate records through metadata", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  f04_write_archives(context$output)
  clarity <- load_data_from_month_clarity(as.Date("2026-04-01"), context$output,
                                         records_folder = context$b)
  purple <- load_data_from_month_purpleAir(as.Date("2026-04-01"), context$output,
                                          records_folder = context$b)
  expect_equal(clarity$Info$DeviceID, "D_B")
  expect_equal(clarity$ReferenceInfo$DatasourceID, "R_B")
  expect_equal(clarity$Info$Subtype, "Co-located")
  expect_equal(purple$PurpleAirInfo$DeviceID, "555002")
  expect_equal(purple$PurpleAirInfo$Subtype, "Co-located")
  expect_identical(Sys.getenv("RECORDS_ROOT_FOLDER"), context$a)
})

test_that("TC-F04-006: analysis rendering passes records to both monthly loaders", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  capture <- new.env(parent = emptyenv())
  workflow <- render_monthly_analysis_reports
  mockery::stub(workflow, "load_data_from_month_clarity", function(..., records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")) {
    capture$clarity <- records_folder
    list()
  })
  mockery::stub(workflow, "load_data_from_month_purpleAir", function(..., records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")) {
    capture$purple <- records_folder
    list()
  })
  mockery::stub(workflow, "duplicate_data", function(x) x)
  mockery::stub(workflow, "render_report_template", function(...) "synthetic.pdf")
  workflow(as.Date("2026-04-01"), upload_root_folder = context$output,
           pm25_template_path = context$template, no2_template_path = context$template,
           records_folder = context$b)
  expect_identical(capture$clarity, context$b)
  expect_identical(capture$purple, context$b)
  workflow(as.Date("2026-04-01"), upload_root_folder = context$output,
           pm25_template_path = context$template, no2_template_path = context$template)
  expect_identical(capture$clarity, context$a)
  expect_identical(capture$purple, context$a)
})

test_that("TC-F04-007: report metadata reads explicit records without changing environment", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  for (platform in c("PurpleAir", "Clarity")) {
    capture <- new.env(parent = emptyenv())
    workflow <- if (platform == "PurpleAir") generate_purple_air_instant_report else generate_clarity_instant_report
    workflow <- f04_metadata_stop(workflow, capture)
    arguments <- list(current_date = as.POSIXct("2026-05-02 00:00:00", tz = "UTC"),
                      upload_root_folder = context$output, records_root_folder = context$b,
                      template_path = context$template)
    arguments[[if (platform == "PurpleAir") "api_key" else "clarity_api_key"]] <- "unused-key"
    expect_error(do.call(workflow, arguments), "F04_STOP_BEFORE_API", fixed = TRUE)
    expect_equal(capture$selected$DeviceID, if (platform == "PurpleAir") "555002" else "D_B")
    expect_identical(capture$environment_at_read, context$a)
    expect_identical(Sys.getenv("RECORDS_ROOT_FOLDER"), context$a)
  }
})

test_that("TC-F04-008: Clarity download forwards records into reference splitting", {
  context <- f04_context(withr::local_tempdir())
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = context$a))
  capture <- new.env(parent = emptyenv())
  workflow <- save_clarity_to_csv
  mockery::stub(workflow, "clarity_get_organization_data", function(...) {
    tibble::tibble(
      datasourceId = "R_B", sourceId = "R-SOURCE-B",
      startOfPeriod = "2026-04-01T00:00:00Z", endOfPeriod = "2026-04-02T00:00:00Z"
    )
  })
  mockery::stub(workflow, "split_clarity_reference_data_by_datasource",
                function(data, records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")) {
    capture$records <- records_folder
    stop("F04_STOP_BEFORE_REFERENCE_EXPORT", call. = FALSE)
  })
  expect_error(
    workflow(as.Date("2026-05-02"), root_folder = context$output,
             records_folder = context$b, clarity_api_key = "unused-key"),
    "F04_STOP_BEFORE_REFERENCE_EXPORT", fixed = TRUE
  )
  expect_identical(capture$records, context$b)
})
