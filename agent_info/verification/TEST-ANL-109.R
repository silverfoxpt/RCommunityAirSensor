# Rscript --vanilla TEST-ANL-109.R <source-directory> <scratch-parent>
# Requires a local Pandoc and pdfLaTeX installation, pdftools, and testthat.

write_tracking_workbook <- function(directory, monitor_sites, reference_site) {
  stopifnot(dir.create(directory))
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "MonitorStatus")
  openxlsx::addWorksheet(workbook, "ReferenceSiteData")
  monitors <- data.frame(
    Label = c("CN-1", "CN-2", "PA-1"), Type = c("Clarity", "Clarity", "PurpleAir"),
    `Hardware ID` = c("NODE1", "NODE2", "PA1"), `API ID` = c("DTEST001", "DTEST002", "123456"),
    `Dashboard/API Organization ID` = "TESTORG", `Location Short Code` = monitor_sites,
    `Deployed Site Location` = c("Monitor lab", "Decoy Park", "Monitor lab"),
    `Data Sharing Setting` = "public", Owner = "Synthetic owner", check.names = FALSE
  )
  reference <- data.frame(
    `Datasource ID` = "RTEST001", `Site Name` = "Reference Station", `Short Code` = reference_site,
    `Collect PM2.5` = TRUE, `Collect NO2` = TRUE, check.names = FALSE
  )
  openxlsx::writeData(workbook, "MonitorStatus", monitors, startRow = 2L)
  openxlsx::writeData(workbook, "ReferenceSiteData", reference, startRow = 2L)
  path <- file.path(directory, "CAMNMonitorTracking.xlsx")
  openxlsx::saveWorkbook(workbook, path)
  path
}

write_analysis_archives <- function(upload, month, last_day, reading_sets, measurement_offset = 0L) {
  dates <- as.Date(paste0(month, "-02")) + 0:2
  month_label <- paste0(month, "-01.", month, "-", last_day)
  readouts <- c("Clarity", "Clarity", "Clarity-Reference", "PurpleAir")
  ids <- c("DTEST001", "DTEST002", "RTEST001", "123456")
  folders <- file.path(upload, "CSV", readouts,
                       paste(ifelse(readouts == "PurpleAir", "PurpleAir", "Clarity"), month_label, sep = "."))
  for (folder in unique(folders)) stopifnot(dir.create(folder, recursive = TRUE))

  paths <- character()
  for (frequency in c("Daily", "Hourly")) {
    daily <- frequency == "Daily"
    interval <- if (daily) "24HourMean" else "1HourMean"
    start <- paste0(dates, if (daily) "T00:00:00Z" else "T12:00:00Z")
    end <- if (daily) paste0(dates + 1L, "T00:00:00Z") else paste0(dates, "T13:00:00Z")
    for (i in seq_along(ids)) {
      values <- reading_sets[[frequency]][[i]] + measurement_offset
      id <- ids[[i]]
      if (readouts[[i]] == "PurpleAir") {
        path <- file.path(folders[[i]], paste0("PA_", frequency, "_", id, "-MNR.csv"))
        rows <- data.frame(time_stamp = start, sensor_index = id, temperature = 70, humidity = 45,
                           pm2.5_atm = values[1L, ], pm2.5_alt = values[2L, ], pm2.5_cf_1 = values[1L, ] + 1)
      } else {
        path <- file.path(folders[[i]], paste0("CN_", id, "_", frequency, ".csv"))
        rows <- data.frame(
          datasourceId = id, sourceId = if (i == 3L) id else paste0("NODE", i),
          sourceType = if (i == 3L) "reference" else "node", outputFrequency = if (daily) "day" else "hour",
          startOfPeriod = start, endOfPeriod = end, locationLatitude = 28, locationLongitude = -82
        )
        names_by_pollutant <- paste0(rep(c("pm2_5ConcMass", "no2Conc"), each = 2L), interval, c(".raw", ".value"))
        rows[names_by_pollutant] <- as.data.frame(t(values))
      }
      utils::write.csv(rows, path, row.names = FALSE)
      paths <- c(paths, path)
    }
  }
  paths
}

analysis_template_section <- function(lines, start, end, environment) {
  first <- grep(start, lines)
  last <- grep(end, lines)
  stopifnot(length(first) == 1L, length(last) == 1L, last > first)
  parse(text = knitr::purl(text = lines[seq.int(first, last - 1L)], documentation = 0, quiet = TRUE,
                          envir = environment))
}

verify_template <- function(path, reports, pm25, raw_summary, calibrated_summary) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  report <- new.env(parent = asNamespace("CoAirSensor"))
  report$params <- list(myData = reports$data, start_date = as.Date("2026-04-01"), timezone = "UTC", debugTurnOn = TRUE)

  statistics <- analysis_template_section(lines, "^## 1[.]1", "^## 1[.]3", report)
  calls <- Filter(function(expr) is.call(expr) && identical(expr[[1L]], quote(generate_descriptive_stats_table)), statistics)
  testthat::expect_length(calls, 2L)
  for (i in seq_along(calls)) {
    expected <- list(raw_summary, calibrated_summary)[[i]]
    table <- eval(calls[[i]], envir = report)$body$dataset
    observed <- as.data.frame(table[order(table$Datasource), names(expected)])
    row.names(observed) <- NULL
    testthat::expect_equal(observed, expected)
  }

  # Inspect the plots built by the original chunks. The real renderer also prints these plots to the PDFs.
  for (section in list(c("^## 1[.]3", "^# 2[.]"), c("^# 2[.]", "^# 3[.]"), c("^## 3[.]1", "^## 3[.]2"))) {
    code <- analysis_template_section(lines, section[[1L]], section[[2L]], report)
    for (expr in code) {
      if (!is.call(expr) || !identical(expr[[1L]], quote(PrintGraphsTwoColumns))) eval(expr, envir = report)
    }
    if (section[[1L]] == "^# 2[.]") {
      site_plot <- report$trends_graph[[match("MNR", report$uniqueSites)]]$data
      site_values <- split(site_plot$y_value[!is.na(site_plot$y_value)], site_plot$datasourceId[!is.na(site_plot$y_value)])
      expected_site <- if (pm25) {
        list(`123456` = c(9, 19, 29), DTEST001 = c(1, 11, 21), RTEST001 = c(37, 41, 87))
      } else {
        list(DTEST001 = c(8, 9, 10), RTEST001 = c(23, 24, 25))
      }
      testthat::expect_equal(site_values, expected_site)
    }
  }
  paired <- report$plot$data
  reference <- paired[paired$datasourceId == "RTEST001", , drop = FALSE]
  paired_field <- if (pm25) "pm2_5ConcMass24HourMean.value" else "no2Conc1HourMean.value"
  daily_field <- if (pm25) paired_field else "no2Conc24HourMean.value"
  testthat::expect_identical(unique(as.character(reference$variable)), paired_field)
  testthat::expect_equal(reference$y_value, if (pm25) c(37, 41, 87) else c(27, 31, 35))
  reference_plots <- Filter(function(plot) any(plot$data$datasourceId == "RTEST001", na.rm = TRUE), report$trends_graph)
  testthat::expect_length(reference_plots, 1L)
  reference_plot <- reference_plots[[1L]]$data
  shown <- reference_plot[!is.na(reference_plot$y_value), , drop = FALSE]
  testthat::expect_identical(unique(as.character(shown$variable)), daily_field)
  testthat::expect_equal(shown$y_value, if (pm25) c(37, 41, 87) else c(23, 24, 25))
}

verify_pm25_links <- function(template, scratch) {
  lines <- readLines(template, encoding = "UTF-8", warn = FALSE)
  heading <- grep("^## +1[.]2 Statistics of calibrated daily PM2[.]5", lines)
  first_chunk <- which(seq_along(lines) > heading & startsWith(lines, "```"))[[1L]]
  markdown <- file.path(scratch, "pm25-provenance.md")
  parsed <- file.path(scratch, "pm25-provenance.json")
  writeLines(lines[seq.int(heading + 1L, first_chunk - 1L)], markdown, useBytes = TRUE)
  rmarkdown::pandoc_convert(markdown, from = "markdown", to = "json", output = parsed)
  paragraph <- jsonlite::fromJSON(parsed, simplifyVector = FALSE)$blocks[[1L]]
  testthat::expect_identical(paragraph$t, "Para")
  words <- Filter(function(inline) identical(inline$t, "Str"), paragraph$c)
  fields <- Filter(function(inline) identical(inline$t, "Code"), paragraph$c)
  testthat::expect_true("ALT-CF3" %in% vapply(words, function(word) word$c, character(1L)))
  testthat::expect_identical(vapply(fields, function(field) field$c[[2L]], character(1L)), "pm2.5_alt")
  links <- Filter(function(inline) identical(inline$t, "Link"), paragraph$c)
  testthat::expect_identical(vapply(links, function(link) link$c[[3L]][[1L]], character(1L)), c(
    "https://community.purpleair.com/t/what-is-the-difference-between-cf-1-atm-and-alt/6442",
    "https://doi.org/10.1016/j.atmosenv.2021.118432"
  ))
}

verify_analysis_reports <- function(source, scratch_parent) {
  source <- normalizePath(source, winslash = "/", mustWork = TRUE)
  scratch <- tempfile("analysis-report-", tmpdir = normalizePath(scratch_parent, winslash = "/", mustWork = TRUE))
  stopifnot(dir.create(scratch))
  withr::local_dir(scratch)
  withr::local_envvar(c(REPORT_TEMPLATE_FOLDER = NA_character_, UPLOAD_ROOT_FOLDER = NA_character_,
                        CLARITYAPI = NA_character_, PURPLEAPI = NA_character_, SMTP_API = NA_character_))
  withr::local_options(list(tinytex.install_packages = FALSE, tinytex.tlmgr.path = unname(Sys.which("tlmgr"))))
  pkgload::load_all(source, quiet = TRUE, export_all = FALSE, helpers = FALSE)
  stopifnot(rmarkdown::pandoc_available(), nzchar(Sys.which("pdflatex")))

  upload <- file.path(scratch, "upload")
  records <- file.path(scratch, "records")
  default_records <- file.path(scratch, "default-records")
  workbook <- write_tracking_workbook(records, c("MNR", "PARK", "MNR"), "MNR")
  default_workbook <- write_tracking_workbook(default_records, rep("WRONG", 3L), "WRONG")
  withr::local_envvar(c(RECORDS_ROOT_FOLDER = default_records))
  readings <- list(
    Daily = list(rbind(c(0, 10, 20), c(1, 11, 21), c(7, 8, 9), c(8, 9, 10)),
                 rbind(c(45, 46, 47), c(46, 47, 48), c(15, 16, 17), c(16, 17, 18)),
                 rbind(c(91, 901, 92), c(37, 41, 87), c(92, 903, 93), c(23, 24, 25)),
                 rbind(c(12, 22, 32), c(9, 19, 29))),
    Hourly = list(rbind(c(4, 5, 6), c(5, 6, 7), c(5, 50, 501), c(6, 51, 55)),
                  rbind(c(46, 47, 48), c(47, 48, 49), c(16, 17, 18), c(17, 18, 19)),
                  rbind(c(93, 904, 94), c(28, 29, 30), c(94, 902, 95), c(27, 31, 35)),
                  rbind(c(13, 23, 33), c(11, 21, 31)))
  )
  april <- write_analysis_archives(upload, "2026-04", "30", readings)
  march <- write_analysis_archives(upload, "2026-03", "31", readings, measurement_offset = 700L)
  filenames <- c("Analysis_TemplatePM2_5", "Analysis_TemplateNO2")
  templates <- system.file("report-templates", paste0(filenames, ".Rmd"), package = "CoAirSensor", mustWork = TRUE)
  inputs <- c(workbook, default_workbook, april, march, templates)
  before <- tools::md5sum(inputs)
  cat("Scratch directory:", scratch, "\n")
  cat("R:", R.version.string, "Pandoc:", as.character(rmarkdown::pandoc_version()),
      "pdftools:", as.character(utils::packageVersion("pdftools")), "\n")

  reports <- CoAirSensor::render_monthly_analysis_reports(as.Date("2026-04-16"), upload_root_folder = upload,
                                                         records_folder = records, timezone = "UTC")
  testthat::expect_false(anyNA(before))
  testthat::expect_identical(tools::md5sum(inputs), before)
  ids <- c("123456", "DTEST001", "DTEST002", "RTEST001")
  expected_sites <- data.frame(DeviceID = ids, ShortCode = c("MNR", "MNR", "PARK", "MNR"))
  testthat::expect_equal(as.data.frame(dplyr::arrange(reports$data$CombinedInfo[names(expected_sites)], DeviceID)),
                         expected_sites)
  for (frequency in c("CombinedDay", "CombinedHour")) {
    actual <- reports$data[[frequency]]
    testthat::expect_identical(sort(names(actual)), ids)
    start <- paste0(as.Date("2026-04-02") + 0:2, if (frequency == "CombinedDay") "T00:00:00Z" else "T12:00:00Z")
    for (id in ids) {
      testthat::expect_identical(actual[[id]]$startOfPeriod, start)
      testthat::expect_identical(as.character(actual[[id]]$datasourceId), rep(id, 3L))
    }
  }
  testthat::expect_equal(reports$data$CombinedDayNoRef$DTEST001$pm2_5ConcMass24HourMean.raw, c(0, 10, 20))
  testthat::expect_equal(reports$data$CombinedHour[["123456"]]$pm2_5ConcMass1HourMean.raw, c(13, 23, 33))
  testthat::expect_identical(sort(names(reports$data$CombinedHourNoPPA)), ids[-1L])

  verify_template(templates[[1L]], reports, pm25 = TRUE,
    raw_summary = data.frame(Datasource = ids[-4L], Site = c("MNR", "MNR", "PARK"), Count = 3L, Median = c(22, 10, 46)),
    calibrated_summary = data.frame(Datasource = ids, Site = c("MNR", "MNR", "PARK", "MNR"), Count = 3L,
                                    Median = c(19, 11, 47, 41)))
  verify_template(templates[[2L]], reports, pm25 = FALSE,
    raw_summary = data.frame(Datasource = ids[2:3], Site = c("MNR", "PARK"), Count = c(2L, 3L), Median = c(27.5, 17)),
    calibrated_summary = data.frame(Datasource = ids[2:4], Site = c("MNR", "PARK", "MNR"), Count = 3L,
                                    Median = c(51, 18, 31)))
  verify_pm25_links(templates[[1L]], scratch)

  outputs <- c(reports$pm25_output, reports$no2_output)
  output_dir <- file.path(upload, "CSV", "Analysis-Report", "2026-04")
  expected_paths <- file.path(normalizePath(output_dir, winslash = "/", mustWork = TRUE), paste0(filenames, ".pdf"))
  testthat::expect_identical(normalizePath(outputs, winslash = "/", mustWork = TRUE),
                             expected_paths)
  required_text <- list(c("ALT-CF3", "pm2.5_alt", "Statistics of raw daily", "Readings above 60",
                          "EPA 24-hour reference (35", "Shown for reference only."),
                        c("Statistics of raw hourly", "Statistics of calibrated hourly", "Readings above 500"))
  for (i in seq_along(outputs)) {
    pdf <- outputs[[i]]
    testthat::expect_identical(rawToChar(readBin(pdf, "raw", n = 5L)), "%PDF-")
    pages <- pdftools::pdf_text(pdf)
    text <- gsub("[[:space:]]+", " ", paste(pages, collapse = " "))
    text <- gsub("\u2212", "-", text, fixed = TRUE)
    for (fragment in c(required_text[[i]], "Raw & Calibrated Concentrations", "Reference monitors contribute only")) {
      testthat::expect_match(text, fragment, fixed = TRUE)
    }
    testthat::expect_no_match(text, "Ignoring unknown labels", fixed = TRUE)
    testthat::expect_no_match(text, "<U+00B5>", fixed = TRUE)
    testthat::expect_no_match(text, "RTEST001, Raw, 90[1-4]")
    if (i == 2L) {
      testthat::expect_match(text, "2026-04-04T12:00:00Z.{0,30}DTEST001, Raw, 501 ppb")
    }
    cat("PDF pages:", length(pages), "\nPDF:", pdf, "\n")
  }
  cat("TEST-ANL-109 passed. Input hashes matched for", length(inputs), "files.\n")
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Supply the package source directory and an existing scratch directory.")
verify_analysis_reports(args[[1L]], args[[2L]])
