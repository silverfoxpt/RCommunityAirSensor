test_that("TEST-INR-804: Clarity status tables keep room for adjacent columns", {
  template <- system.file("report-templates", "Report_ClarityTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  lines <- readLines(template, warn = FALSE)
  setup_start <- which(startsWith(lines, "```{r"))[[1L]]
  status_end <- which(startsWith(lines, "# 2. Hourly data quality assessment")) - 1L
  expect_length(status_end, 1L)

  defaults <- flextable::get_flextable_defaults()
  withr::defer(do.call(flextable::set_flextable_defaults, defaults))
  status <- tibble::tibble(
    DeviceID = c("DWIHP2270", "DPBUF7716"), ShortCode = c("YCG", NA_character_),
    lastReadingReceivedAt = "2026-12-16T13:00:00Z", `Device Online` = "Yes",
    overallStatus = "healthy", signalLevel = "4", batteryChargePercent = 75,
    Power = "OK", Communication = "OK", `Internal Sensors` = "ALARMS",
    `Accessory Modules` = "OK", Activity = "OK"
  )
  status_tables <- function(data) {
    template_env <- new.env(parent = environment())
    template_env$`%>%` <- magrittr::`%>%`
    template_env$params <- list(myData = list(StatusCheck = data), debugTurnOn = TRUE,
                                timezone = "Etc/GMT+5")
    code <- knitr::purl(text = lines[setup_start:status_end], documentation = 0,
                       quiet = TRUE, envir = template_env)
    results <- lapply(parse(text = code), function(expr) withVisible(eval(expr, template_env)))
    tables <- Filter(function(result) result$visible && inherits(result$value, "flextable"), results)
    lapply(tables, `[[`, "value")
  }

  ordinary_tables <- status_tables(status)
  status$DeviceID[2L] <- "A6GWT63H, DeviceID not fetchable"
  fallback_tables <- status_tables(status)
  expect_length(ordinary_tables, 2L)
  expect_length(fallback_tables, 2L)
  for (i in seq_along(fallback_tables)) {
    table <- fallback_tables[[i]]
    expect_identical(table$body$dataset[["Device ID"]],
                     c("DWIHP2270", "A6GWT63H,\nDeviceID\nnot fetchable"))
    widths <- dim(table)$widths
    ordinary_widths <- dim(ordinary_tables[[i]])$widths
    expect_lte(widths[["Device ID"]], 1.15 * ordinary_widths[["Device ID"]])
    other_columns <- setdiff(names(widths), "Device ID")
    expect_gte(min(widths[other_columns] / ordinary_widths[other_columns]), 0.9)
  }
})
