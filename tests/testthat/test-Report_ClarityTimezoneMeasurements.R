test_that("TEST-INR-108: Clarity keeps the report clock and raw QA measurements", {
  upload <- withr::local_tempdir()
  records <- withr::local_tempdir()
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  device_ids <- c("DTEST001", "DTEST002")
  hardware_ids <- c("NODE0001", "NODE0002")
  site_codes <- c("LAB1", "LAB2")
  organization <- "TEST-ORG"
  monitors <- data.frame(
    label = c("CN-1", "CN-2"), type = "Clarity", hardware_id = hardware_ids,
    api_id = device_ids, org_id = organization, site_code = site_codes,
    site_name = c("Test site 1", "Test site 2"), sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  hourly <- data.frame(
    datasourceId = rep(device_ids, each = 2), sourceId = rep(hardware_ids, each = 2),
    sourceType = "node", outputFrequency = "hour",
    startOfPeriod = c("2026-03-08T06:00:00Z", "2026-03-08T07:00:00Z"),
    endOfPeriod = c("2026-03-08T07:00:00Z", "2026-03-08T08:00:00Z"),
    locationLatitude = 28, locationLongitude = -82,
    pm2_5ConcMass1HourMean.raw = 12, pm2_5ConcMass1HourMean.value = 10,
    no2Conc1HourMean.raw = 9, no2Conc1HourMean.value = 8,
    temperatureInternal1HourMean.raw = c(60, 60, 60, 61), temperatureInternal1HourMean.value = 24,
    relHumidInternal1HourMean.raw = c(101, 101, 101, 102), relHumidInternal1HourMean.value = 44
  )
  archive_folder <- file.path(upload, "CSV", "Clarity", "Clarity.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  for (index in seq_along(device_ids)) {
    filename <- paste0("20260301-20260331_CN_", device_ids[index], "-Test_", site_codes[index], "_Hourly.csv")
    utils::write.csv(hourly[hourly$datasourceId == device_ids[index], ],
                     file.path(archive_folder, filename), row.names = FALSE)
  }

  status_requests <- character()
  history_requests <- list()
  captured <- NULL
  local_mocked_bindings(
    clarity_get_organization_status = function(org, key) {
      stopifnot(identical(org, organization), identical(key, "synthetic"))
      status_requests <<- c(status_requests, org)
      lapply(hardware_ids, function(node_id) {
        list(
          nodeId = node_id, lastReadingReceivedAt = "2026-04-01T03:45:00Z",
          overallStatus = "healthy", signalLevel = "4", batteryChargePercent = 80,
          summaryPerCategory1 = list(summary = "OK"), summaryPerCategory2 = list(summary = "OK"),
          summaryPerCategory3 = list(summary = "OK"), summaryPerCategory4 = list(summary = "OK"),
          summaryPerCategory5 = list(summary = "OK")
        )
      })
    },
    clarity_get_organization_data = function(org, key, interval, start, end) {
      stopifnot(identical(org, organization), identical(key, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(org, interval, start, end)
      hourly
    },
    render_report_template = function(template_path, params, output_file) {
      captured <<- list(template = template_path, params = params)
      output_file
    },
    .package = "CoAirSensor"
  )

  template <- system.file("report-templates", "Report_ClarityTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  plot_env <- new.env(parent = environment())
  plot_env$`%>%` <- magrittr::`%>%`
  plot_env$element_text <- ggplot2::element_text
  plot_env$params <- list(debugTurnOn = TRUE)
  script <- knitr::purl(text = readLines(template, encoding = "UTF-8", warn = FALSE),
                       documentation = 0, quiet = TRUE, envir = plot_env)
  expressions <- parse(text = script)
  plot_code <- lapply(c("get_lineplot_info", "generate_scatter_plot_data", "tempGraph"), function(name) {
    assignment <- Filter(function(expr) {
      is.call(expr) && identical(expr[[1L]], quote(`<-`)) && identical(expr[[2L]], as.name(name))
    }, expressions)
    if (length(assignment) != 1L) stop("Expected one template assignment for ", name)
    assignment[[1L]]
  })

  scenarios <- list(
    "America/New_York" = list(
      arguments = list(timezone = "America/New_York"), axis = "Date (America/New_York)",
      local_times = c("01:00 -0500", "03:00 -0400")
    ),
    "Etc/GMT+5" = list(
      arguments = list(), axis = "Date (UTC-05:00)", local_times = c("01:00 -0500", "02:00 -0500")
    )
  )
  # The two readings leave 741/743 hours missing in Eastern time and 742/744 at fixed UTC-05.
  expected_qa <- c("Timestamps missing: 99.73%", "Outliers: 1\nTimestamps missing: 99.73%")
  for (zone in names(scenarios)) {
    scenario <- scenarios[[zone]]
    captured <- NULL
    arguments <- list(current_date = as.Date("2026-04-02"), upload_root_folder = upload,
                      records_root_folder = records, clarity_api_key = "synthetic", request_pause_seconds = 0)
    do.call(generate_clarity_instant_report, c(arguments, scenario$arguments))

    expect_identical(captured$template, template, info = zone)
    expect_identical(captured$params$timezone, zone)
    graph_check <- captured$params$myData$GraphCheck
    expect_identical(sort(graph_check$sensor_index), device_ids, info = zone)
    graph_check <- graph_check[match(device_ids, graph_check$sensor_index), ]
    expect_identical(graph_check$`Temperature Graph`, expected_qa, info = zone)
    expect_identical(graph_check$`Humidity Graph`, expected_qa, info = zone)

    recent <- captured$params$myData$RecentSensorData[device_ids]
    expect_identical(lapply(unname(recent), `[[`, "temperatureInternal1HourMean.raw"),
                     list(c(60, 60), c(60, 61)), info = zone)
    expect_identical(lapply(unname(recent), `[[`, "relHumidInternal1HourMean.raw"),
                     list(c(101, 101), c(101, 102)), info = zone)

    plot_env$params <- captured$params
    for (expr in plot_code) eval(expr, envir = plot_env)
    plot <- plot_env$tempGraph[[device_ids[2L]]]
    expect_identical(plot$labels$x, scenario$axis)
    expect_identical(plot$labels$y, expression("Temperature (" * degree * "C)"))
    expect_identical(plot$scales$get_scales("x")$timezone, zone)
    expect_identical(format(plot$data$time_stamp, "%H:%M %z"), scenario$local_times)
    expect_identical(ggplot2::ggplot_build(plot)$data[[1L]]$y, c(60, 61), info = zone)
  }
  expect_identical(status_requests, rep(organization, 2L))
  expect_identical(history_requests, list(
    c(organization, "hour", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z"),
    c(organization, "hour", "2026-03-01T05:00:00Z", "2026-04-01T05:00:00Z")
  ))
})
