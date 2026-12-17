test_that("TEST-INR-805: Clarity archive completeness leaves room for site codes", {
  template <- system.file("report-templates", "Report_ClarityTemplate.Rmd",
                          package = "CoAirSensor", mustWork = TRUE)
  lines <- readLines(template, warn = FALSE)
  setup_start <- which(startsWith(lines, "```{r"))[[1L]]
  status_start <- which(startsWith(lines, "# 1. Current sensors"))
  completeness_start <- which(startsWith(lines, "## 3.1 Archived data assessment"))
  appendix_start <- which(startsWith(lines, "# Appendix A"))
  section <- lines[c(setup_start:(status_start - 1L), completeness_start:(appendix_start - 1L))]

  defaults <- flextable::get_flextable_defaults()
  withr::defer(do.call(flextable::set_flextable_defaults, defaults))
  data <- tibble::tibble(
    sensor_index = c("DRQPE4506", "DPBUF7716", "DJKLH2034", "DWIDE1000"),
    ShortCode = c("MNM", "JWP", "THC", "WMWM"),
    Time = c("Full", "Full", "Miss: 0.42 %", "Null"),
    `PM25 Raw` = c("Full", "Miss: 0.83 %", "Miss: 21.67 %", "Null"),
    `PM25 Value` = `PM25 Raw`, `NO2 Raw` = `PM25 Raw`, `NO2 Value` = `PM25 Raw`,
    `Temp Raw` = `PM25 Raw`, `Temp Value` = `PM25 Raw`,
    `Humid. Raw` = `PM25 Raw`, `Humid. Value` = `PM25 Raw`
  )
  template_env <- new.env(parent = environment())
  template_env$`%>%` <- magrittr::`%>%`
  template_env$params <- list(myData = list(CompleteCheck = data), debugTurnOn = TRUE)
  code <- knitr::purl(text = section, documentation = 0, quiet = TRUE, envir = template_env)
  table <- eval(parse(text = code), template_env)

  expect_identical(table$body$dataset$Code, data$ShortCode)
  expect_identical(table$body$dataset$Time, data$Time)
  expect_identical(unname(table$body$styles$cells$background.color$data[, "Time"]),
                   c("#80EF80", "#80EF80", "#FFEE8C", "#FAA0A0"))

  widths <- dim(table)$widths
  code_position <- match("Code", names(widths))
  expect_gte(widths[["Code"]], flextable::dim_pretty(table)$widths[[code_position]])
  # LaTeX rounds column widths to hundredths of an inch and adds tabcolsep on both sides.
  table_width <- sum(round(widths, 2)) + length(widths) * 2 * table$properties$opts_pdf$tabcolsep / 72.27
  expect_lte(table_width, 8.5 - 3 / 2.54)
})
