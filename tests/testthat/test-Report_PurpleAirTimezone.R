test_that("TEST-INR-108: PurpleAir uses the report clock for requests, status, and plots", {
  upload <- withr::local_tempdir()
  records <- withr::local_tempdir()
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = ""))
  setup_folder_and_file_structure(upload, create_analysis_report_folder = FALSE)
  workbook_path <- suppressMessages(setup_excel_file(records))
  workbook <- openxlsx::loadWorkbook(workbook_path)
  sensor_id <- "123456"
  site_code <- "LAB"
  monitor <- data.frame(
    label = "PA-1", type = "PurpleAir", hardware_id = "PA1", api_id = sensor_id,
    org_id = "TEST-ORG", site_code = site_code, site_name = "Test site", sharing = "public", owner = "Test"
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitor, startRow = 3L, colNames = FALSE)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = TRUE)

  readings <- data.frame(
    time_stamp = c("2026-03-08T06:00:00Z", "2026-03-08T07:00:00Z"), sensor_index = sensor_id,
    pm2.5_atm = c(12, 19), pm2.5_alt = c(10, 18), pm2.5_cf_1 = 8, temperature = 70, humidity = 42
  )
  archive_folder <- file.path(upload, "CSV", "PurpleAir", "PurpleAir.2026-03-01.2026-03-31")
  dir.create(archive_folder)
  filename <- paste0("20260301-20260331_PA_", sensor_id, "-Test_", site_code, "_Hourly_PM25-atm-alt-T-H.csv")
  utils::write.csv(readings, file.path(archive_folder, filename), row.names = FALSE)

  status_requests <- character()
  history_requests <- list()
  captured <- NULL
  local_mocked_bindings(
    get_multi_sensors_status = function(ids, neededFields, api_key) {
      stopifnot(identical(ids, sensor_id), identical(api_key, "synthetic"))
      status_requests <<- c(status_requests, ids)
      last_seen <- as.numeric(as.POSIXct("2026-04-01 03:45:00", tz = "UTC"))
      data.frame(sensor_index = sensor_id, last_seen = last_seen, rssi = -45, pm2.5 = 19, confidence = 80)
    },
    get_single_sensor_data_custom = function(id, neededFields, starting, ending, gap, api_key) {
      stopifnot(identical(id, sensor_id), identical(api_key, "synthetic"))
      history_requests[[length(history_requests) + 1L]] <<- c(id, gap, starting, ending)
      readings
    },
    render_report_template = function(template_path, params, output_file) {
      captured <<- list(template = template_path, params = params)
      output_file
    },
    .package = "CoAirSensor"
  )

  template <- system.file("report-templates", "Report_PurpleAirTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  lines <- readLines(template, encoding = "UTF-8", warn = FALSE)
  setup_start <- which(startsWith(lines, "```{r"))[[1L]]
  quality_start <- which(startsWith(lines, "# 2. Hourly data quality assessment"))
  appendix_a <- which(startsWith(lines, "# Appendix A"))
  appendix_b <- which(startsWith(lines, "# Appendix B"))
  template_env <- new.env(parent = environment())
  template_env$`%>%` <- magrittr::`%>%`
  template_env$element_text <- ggplot2::element_text
  template_env$params <- list(debugTurnOn = TRUE)
  status_code <- parse(text = knitr::purl(text = lines[setup_start:(quality_start - 1L)],
                                         documentation = 0, quiet = TRUE, envir = template_env))
  plot_code <- parse(text = knitr::purl(text = lines[appendix_a:(appendix_b - 1L)],
                                       documentation = 0, quiet = TRUE, envir = template_env))
  pm25_assignment <- Filter(function(expr) {
    is.call(expr) && identical(expr[[1L]], quote(`<-`)) && identical(expr[[2L]], quote(pm25graph))
  }, plot_code)
  stopifnot(length(pm25_assignment) == 1L)
  defaults <- flextable::get_flextable_defaults()
  withr::defer(do.call(flextable::set_flextable_defaults, defaults))

  scenarios <- list(
    "America/New_York" = list(
      arguments = list(timezone = "America/New_York"), axis = "Date (America/New_York)",
      local_times = c("01:00 -0500", "03:00 -0400"), last_seen = "2026-03-31T23:45:00-04:00"
    ),
    "Etc/GMT+5" = list(
      arguments = list(), axis = "Date (UTC-05:00)", local_times = c("01:00 -0500", "02:00 -0500"),
      last_seen = "2026-03-31T22:45:00-05:00"
    )
  )
  for (zone in names(scenarios)) {
    scenario <- scenarios[[zone]]
    captured <- NULL
    arguments <- list(
      current_date = as.Date("2026-04-02"), upload_root_folder = upload, records_root_folder = records,
      api_key = "synthetic", rate_delay_seconds = 0, request_pause_seconds = 0
    )
    do.call(generate_purple_air_instant_report, c(arguments, scenario$arguments))

    expect_identical(captured$template, template, info = zone)
    expect_identical(captured$params$timezone, zone)
    recent <- captured$params$myData$RecentSensorData[[sensor_id]]
    expect_identical(recent$time_stamp, readings$time_stamp, info = zone)
    expect_identical(recent$pm2.5_atm, c(12, 19), info = zone)

    template_env$params <- captured$params
    status <- eval(status_code, envir = template_env)$body$dataset
    expect_identical(status$ID, sensor_id, info = zone)
    expect_identical(status$Code, site_code, info = zone)
    expect_identical(status$`Last seen`, scenario$last_seen, info = zone)

    eval(pm25_assignment[[1L]], envir = template_env)
    plot <- template_env$pm25graph[[sensor_id]]
    expect_identical(plot$labels$x, scenario$axis)
    expect_identical(plot$scales$get_scales("x")$timezone, zone)
    expect_identical(format(plot$data$time_stamp, "%H:%M %z"), scenario$local_times)
    expect_identical(ggplot2::ggplot_build(plot)$data[[1L]]$y, c(10, 18), info = zone)
  }
  expect_identical(status_requests, rep(sensor_id, 2L))
  expect_identical(history_requests, list(
    c(sensor_id, "60", "2026-03-01T05:00:00Z", "2026-04-01T04:00:00Z"),
    c(sensor_id, "60", "2026-03-01T05:00:00Z", "2026-04-01T05:00:00Z")
  ))
})
