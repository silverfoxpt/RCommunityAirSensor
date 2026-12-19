# REQ-F13-003: Convert the instant to the report clock before assigning calendar groups.
test_that("TC-F13-010: the default is fixed UTC-05 and Eastern applies DST before grouping", {
  input <- data.frame(startOfPeriod = c("2026-07-13T04:30:00Z", "2026-01-12T04:30:00Z"),
                      reading = c(70, 15))
  default <- generate_diurnal_boxplot_data(input, "reading", "PM2.5", "Default")
  eastern <- generate_diurnal_boxplot_data(input, "reading", "PM2.5", "Eastern", timezone = "America/New_York")
  expect_identical(as.character(default$data$hourTime), c("23", "23"))
  expect_identical(as.character(eastern$data$hourTime), c("0", "23"))
  expect_identical(default$labels$x, "Time of Day (UTC-05:00)")
  expect_identical(eastern$labels$x, "Time of Day (America/New_York)")
  expect_match(attr(default, "analysis_cutoff_details"), "2026-07-12T23:30:00-05:00", fixed = TRUE)
  expect_match(attr(eastern, "analysis_cutoff_details"), "2026-07-13T00:30:00-04:00", fixed = TRUE)

  july <- as.Date("2026-07-01")
  fixed_week <- generate_weekly_boxplot_data(input[1L, ], "reading", "PM2.5", "Weekly", start_date = july,
                                            timezone = "UTC-5")
  eastern_week <- generate_weekly_boxplot_data(input[1L, ], "reading", "PM2.5", "Weekly", start_date = july,
                                              timezone = "America/New_York")
  expect_identical(as.character(fixed_week$data$dayTime[!is.na(fixed_week$data$y_value)]), "Sun")
  expect_identical(as.character(eastern_week$data$dayTime[!is.na(eastern_week$data$y_value)]), "Mon")
})

test_that("TC-F13-011: both daily plot types use the selected date", {
  obs <- data.frame(startOfPeriod = "2026-07-13T04:30:00Z", datasourceId = "A", sourceId = "A",
                    raw = 12, calibrated = 15)
  date <- as.Date("2026-07-01")
  devices <- list(A = obs, B = transform(obs, datasourceId = "B", sourceId = "B"))
  sites <- data.frame(DeviceID = c("A", "B"), ShortCode = "SITE")
  for (timezone in c("Etc/GMT+5", "America/New_York")) {
    expected <- as.Date(if (timezone == "Etc/GMT+5") "2026-07-12" else "2026-07-13")
    plots <- list(
      generate_scatter_plot_data(obs, "raw", "calibrated", "PM2.5", "Daily", start_date = date, timezone = timezone),
      generate_sitebase_scatter_plot_data(devices, sites, "SITE", "calibrated", "PM2.5", "Site",
                                         start_date = date, timezone = timezone)
    )
    for (plot in plots) {
      expect_identical(unique(plot$data$startOfPeriod[!is.na(plot$data$y_value)]), expected)
    }
  }
})

test_that("TC-F13-012: provider QA distinguishes both occurrences of the fall-back hour", {
  first <- "2026-11-01T05:00:00Z"
  last <- "2026-11-01T07:00:00Z"
  tz <- "America/New_York"
  clarity <- test_sensor_malfunction_result_report_clarity(
    data.frame(stamp = c(first, last), pm2_5 = c(10, 15)), "stamp", "pm2_5",
    first, "2026-11-01T08:00:00Z", timezone = tz
  )
  epochs <- as.numeric(as.POSIXct(c(first, last), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  purple <- test_sensor_malfunction_result_report_purpleAir(
    data.frame(stamp = epochs, pm2.5 = c(10, 15)), "stamp", "pm2.5",
    epochs[1L], epochs[2L], timezone = tz
  )
  for (result in list(clarity, purple)) {
    expect_identical(format(result$missing_timestamps$timestamp, "%H:%M %z"), "01:00 -0500")
    expect_equal(nrow(result$duplicate_timestamps), 0)
  }
  expect_equal(get_last_month_hours(as.Date("2026-04-01"), tz = "America/New_York"), 743)
  expect_equal(get_last_month_hours(as.Date("2026-12-01"), tz = "America/New_York"), 721)
  expect_equal(get_last_month_hours(as.Date("2026-11-01"), tz = "Australia/Lord_Howe"), 743)
})

f13_source_template <- function(filename) {
  path <- system.file("report-templates", filename, package = "CoAirSensor", mustWork = TRUE)
  testthat::skip_if_not(file.exists(path), "Source report template unavailable")
  path
}

test_that("TC-F13-013: analysis forwards the zone to both templates and uses its calendar date", {
  root <- withr::local_tempdir()
  pm25 <- f13_source_template("Analysis_TemplatePM2_5.Rmd")
  no2 <- f13_source_template("Analysis_TemplateNO2.Rmd")
  workflow <- render_monthly_analysis_reports
  months <- list()
  loader <- function(start_date_of_month, ...) {
    months[[length(months) + 1L]] <<- start_date_of_month
    list()
  }
  render_params <- list()
  output_files <- character()
  mockery::stub(workflow, "load_data_from_month_clarity", loader)
  mockery::stub(workflow, "load_data_from_month_purpleAir", loader)
  mockery::stub(workflow, "duplicate_data", identity)
  mockery::stub(workflow, "render_report_template", function(input, params, output_file = input) {
    render_params[[basename(input)]] <<- params
    output_files <<- c(output_files, output_file)
    paste0(output_file, ".pdf")
  })
  boundary <- as.POSIXct("2026-07-01 04:30:00", tz = "UTC")
  workflow(boundary, root, pm25, no2, timezone = "America/New_York")
  expect_identical(months, rep(list(as.Date("2026-07-01")), 2L))
  expect_identical(unname(vapply(render_params, `[[`, character(1L), "timezone")), rep("America/New_York", 2L))
  workflow(boundary, root, pm25, no2)
  expect_identical(tail(months, 2L), rep(list(as.Date("2026-06-01")), 2L))
  expect_identical(unname(vapply(render_params, `[[`, character(1L), "timezone")), rep("Etc/GMT+5", 2L))
  expect_identical(dirname(output_files), file.path(normalizePath(root, winslash = "/"), "CSV", "Analysis-Report",
                                                   rep(c("2026-07", "2026-06"), each = 2L)))
  expect_error(workflow(as.Date("2026-07-01"), root, pm25, no2, timezone = "Unknown/Zone"), "timezone must be")
  expect_length(months, 4L)
})

test_that("TC-F13-014: instant plots use the same zone for observations and axis dates", {
  for (filename in c("Report_ClarityTemplate.Rmd", "Report_PurpleAirTemplate.Rmd")) {
    template <- f13_source_template(filename)
    plot_env <- new.env()
    plot_env$params <- list(debugTurnOn = TRUE)
    code <- knitr::purl(text = readLines(template, encoding = "UTF-8", warn = FALSE), documentation = 0,
                        quiet = TRUE, envir = plot_env)
    assignments <- Filter(function(expr) {
      is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
        as.character(expr[[2L]])[1L] %in% c("get_lineplot_info", "generate_scatter_plot_data")
    }, parse(text = code))
    for (assignment in assignments) eval(assignment, plot_env)
    stamp <- c("2026-07-13T04:30:00Z", "2026-07-14T05:30:00Z")
    input <- data.frame(startOfPeriod = stamp, time_stamp = stamp, temperatureInternal1HourMean.raw = 25, temperature = 70)
    column <- if (grepl("Clarity", filename)) "temperatureInternal1HourMean.raw" else "temperature"
    plot <- plot_env$generate_scatter_plot_data(input, column, "Temperature", "Timezone", timezone = "America/New_York")
    expect_identical(plot$labels$x, "Date (America/New_York)")
    expect_identical(format(plot$data$time_stamp, "%Y-%m-%d %H:%M %z"),
                     c("2026-07-13 00:30 -0400", "2026-07-14 01:30 -0400"))
    expect_identical(plot$scales$get_scales("x")$timezone, "America/New_York")
  }
})

test_that("TC-F13-015: input formats preserve epochs and explicit offsets", {
  stamp <- "2026-07-13T04:30:00Z"
  other_form <- "2026-07-12T23:30:00-05:00"
  epoch <- as.numeric(as.POSIXct("2026-07-13 04:30:00", tz = "UTC"))
  expect_identical(format_report_time(c(stamp, other_form, NA_character_), "America/New_York"),
                   c("2026-07-13T00:30:00-04:00", "2026-07-13T00:30:00-04:00", NA_character_))
  expect_identical(format_report_time(epoch, "UTC-5"), other_form)
})

test_that("TC-F13-016: both instant entry points request the local month and pass the zone to the report", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  chunk_options <- knitr::opts_chunk$get()
  withr::defer(knitr::opts_chunk$restore(chunk_options))
  requested <- new.env()
  fake_id <- "123456"
  timestamps <- c("2026-03-01T05:00:00Z", "2026-04-01T03:00:00Z")
  epoch <- as.numeric(as.POSIXct("2026-04-01 02:45:00", tz = "UTC"))
  purple_data <- data.frame(sensor_index = fake_id, time_stamp = timestamps, pm2.5_atm = c(10, 11),
                            pm2.5_alt = 10, temperature = 66, humidity = 40)
  clarity_data <- data.frame(
    datasourceId = fake_id, startOfPeriod = timestamps, endOfPeriod = timestamps,
    pm2_5ConcMass1HourMean.raw = c(10, 11), pm2_5ConcMass1HourMean.value = c(9, 10),
    no2Conc1HourMean.raw = 6, no2Conc1HourMean.value = c(5, 6),
    temperatureInternal1HourMean.raw = c(23, 24), temperatureInternal1HourMean.value = 23,
    relHumidInternal1HourMean.raw = c(37, 38), relHumidInternal1HourMean.value = 38
  )
  clarity_status <- list(nodes = list(list(
    nodeId = "NODE", lastReadingReceivedAt = "2026-04-01T02:45:00Z", overallStatus = "healthy",
    signalLevel = "4", batteryChargePercent = 80,
    summaryPerCategory1.summary = "OK", summaryPerCategory2.summary = "OK",
    summaryPerCategory3.summary = "OK", summaryPerCategory4.summary = "OK",
    summaryPerCategory5.summary = "OK"
  )))

  for (platform in c("Clarity", "PurpleAir")) {
    is_clarity <- platform == "Clarity"
    workflow <- if (is_clarity) generate_clarity_instant_report else generate_purple_air_instant_report
    template <- f13_source_template(paste0("Report_", platform, "Template.Rmd"))
    mockery::stub(workflow, "check_folder_and_file_structure", function(...) TRUE)
    mockery::stub(workflow, "check_excel_file", function(...) TRUE)
    mockery::stub(workflow, "read_monitor_info_from_monitor_tracking", function(...) {
      tibble::tibble(DeviceID = fake_id, `Hardware ID` = "NODE", OrgID = "ORG", Owner = "Owner", ShortCode = "TEST")
    })
    mockery::stub(workflow, "create_new_folder", function(...) NULL)
    mockery::stub(workflow, "render_report_template", function(input, params, output_file) {
      requested$template <- input
      requested$params <- params
      output_file
    })
    if (is_clarity) {
      mockery::stub(workflow, "clarity_get_organization_status", function(...) clarity_status)
      mockery::stub(workflow, "clarity_get_organization_data", function(org, key, interval, start, end) {
        requested$bounds <- c(start, end)
        clarity_data
      })
      mockery::stub(workflow, "split_clarity_data_by_datasource", function(data, ...) list(list(data)))
      mockery::stub(workflow, "load_clarity_data_from_archive", function(month, root_folder) {
        requested$archive_month <- month
        list(Hourly = setNames(list(clarity_data[c(1L, 1L, 2L), ]), fake_id))
      })
    } else {
      mockery::stub(workflow, "get_multi_sensors_status", function(...) {
        data.frame(sensor_index = fake_id, last_seen = epoch, rssi = -40, pm2.5 = 10, confidence = 80)
      })
      mockery::stub(workflow, "get_single_sensor_data_custom", function(sensor_id, starting, ending, ...) {
        requested$bounds <- c(starting, ending)
        purple_data
      })
      mockery::stub(workflow, "load_purple_air_data_from_archive", function(month, root_folder) {
        requested$archive_month <- month
        list(Hourly = setNames(list(purple_data[c(1L, 1L, 2L), ]), fake_id))
      })
    }
    clock <- as.POSIXct("2026-04-01 04:30:00", tz = "UTC")
    args <- list(current_date = clock, upload_root_folder = root, records_root_folder = root,
                 request_pause_seconds = 0, timezone = "America/New_York")
    args[[if (is_clarity) "clarity_api_key" else "api_key"]] <- "synthetic"
    do.call(workflow, args)

    expect_identical(requested$bounds, c("2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z"), info = platform)
    expect_identical(requested$archive_month, "2026-03-01", info = platform)
    expect_identical(requested$template, template, info = platform)
    expect_identical(requested$params$timezone, "America/New_York", info = platform)
    graphs <- requested$params$myData[[if (is_clarity) "GraphCheck" else "GraphTest"]]
    expect_match(graphs[["PM2.5 Graph"]], "Timestamps missing: 99.73%", fixed = TRUE)

    # TC-F14-005: Only the first archive timestamp covers an hour in March UTC.
    # Its synthetic duplicate and the April row leave 743 of 744 expected hours missing.
    archived <- requested$params$myData[[if (is_clarity) "CompleteCheck" else "CompleteTest"]]
    expect_identical(archived[[if (is_clarity) "Time" else "Timestamp"]], "Miss: 99.87 %", info = platform)
    expect_identical(archived[["PM25 Raw"]], "Miss: 99.87 %", info = platform)

    report_env <- new.env()
    report_env$params <- requested$params
    knitr::opts_chunk$set(fig.path = paste0(withr::local_tempdir(), "/"), error = FALSE)
    report <- knitr::knit(text = readLines(template, encoding = "UTF-8", warn = FALSE),
                          envir = report_env, quiet = TRUE)
    expect_match(report, "2026-03-31T22:45:00-04:00", fixed = TRUE)
    expect_match(report, "2026-03-31T23:00:00-04:00", fixed = TRUE)
    expect_identical(report_env$pm25graph[[1L]]$labels$x, "Date (America/New_York)")
  }
})
