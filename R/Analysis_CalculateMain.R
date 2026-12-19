#' Load monthly Clarity CSV exports
#'
#' Loads the Clarity and Clarity reference monthly CSV exports for a target month.
#' The function reads the daily and hourly files, keys them by datasource ID, and
#' returns the data structures used by the analysis reports.
#'
#' @details
#' **Run:**
#' 1. Validates the upload root folder input.
#' 2. Calculates the monthly folder name from the supplied date.
#' 3. Reads daily and hourly Clarity CSV files.
#' 4. Reads daily and hourly Clarity reference CSV files.
#' 5. Loads monitor metadata for the Clarity sensors and reference sites.
#'
#' **Data processing details:**
#' - Daily and hourly files are identified by their filenames in the monthly CSV export folders.
#' - Files are kept only when they include a `datasourceId` column.
#' - The returned lists are named by the first `datasourceId` value in each file.
#' - Reference data are loaded from the `Clarity-Reference` export folder.
#'
#' **File structure:**
#' \preformatted{
#' upload_root_folder/
#' └── CSV/
#'     ├── Clarity/
#'     │   └── Clarity.YYYY-MM-DD.YYYY-MM-DD/
#'     │       ├── *Daily*.csv
#'     │       └── *Hourly*.csv
#'     └── Clarity-Reference/
#'         └── Clarity.YYYY-MM-DD.YYYY-MM-DD/
#'             ├── *Daily*.csv
#'             └── *Hourly*.csv
#' }
#'
#' @param start_date_of_month Date or date-like value used to select the target month.
#'   Defaults to today in `timezone`.
#' @param upload_root_folder Character string specifying the root upload folder.
#'   Defaults to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.
#' @param records_folder Folder containing CAMNMonitorTracking.xlsx. Defaults to
#'   `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#' @param timezone IANA timezone used to select the month. Defaults to UTC-05:00.
#'
#' @return A named list containing `Day`, `Hour`, `DayReference`, `HourReference`,
#'   `Info`, `ReferenceInfo`, and `Date`.
#'
#' @section Error handling:
#' The function stops with a clear message if `upload_root_folder` is missing or if the
#' monthly Clarity export folders cannot be read.
#'
#' @examples
#' \dontrun{
#' load_data_from_month_clarity(as.Date("2025-01-01"))
#' }
#'
#' @seealso
#' \code{\link{load_data_from_month_purpleAir}}
#'
#' @export
#' @concept role:process
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
load_data_from_month_clarity <- function(start_date_of_month = Sys.time(),
                                         upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
                                         records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
                                         timezone = "Etc/GMT+5") {
  timezone <- normalize_report_timezone(timezone)
  date <- checked_workflow_date(start_date_of_month, "start_date_of_month", timezone)
  start_date <- lubridate::floor_date(date, "month")
  if (is.null(upload_root_folder) || !is.character(upload_root_folder) || length(upload_root_folder) != 1L || !nzchar(upload_root_folder)) {
    stop("upload_root_folder must be provided or set via UPLOAD_ROOT_FOLDER")
  }

  end_date <- (start_date + lubridate::period(month = 1)) - 1L

  clarity_folder <- file.path(
    upload_root_folder,
    "CSV",
    "Clarity",
    paste("Clarity", start_date, end_date, sep = ".")
  )
  clarity_reference_folder <- file.path(
    upload_root_folder,
    "CSV",
    "Clarity-Reference",
    paste("Clarity", start_date, end_date, sep = ".")
  )

  if (!dir.exists(clarity_folder)) {
    stop("Clarity export folder not found: ", clarity_folder)
  }
  if (!dir.exists(clarity_reference_folder)) {
    stop("Clarity reference export folder not found: ", clarity_reference_folder)
  }

  file_names <- list.files(path = clarity_folder, pattern = "\\.csv$", full.names = TRUE)
  reference_file_names <- list.files(path = clarity_reference_folder, pattern = "\\.csv$", full.names = TRUE)
  files <- tibble::tibble(Filename = file_names, Frequency = archive_file_frequency(file_names))
  reference_files <- tibble::tibble(Filename = reference_file_names,
                                    Frequency = archive_file_frequency(reference_file_names))
  if (all(is.na(c(files$Frequency, reference_files$Frequency)))) {
    stop("No Clarity daily or hourly archive files found in ", clarity_folder,
         " or ", clarity_reference_folder, call. = FALSE)
  }

  daily_files <- dplyr::filter(files, Frequency == "Daily")
  daily_data <- purrr::map(
    dplyr::pull(daily_files, Filename),
    function(x) {
      df <- utils::read.csv(x)
      if ("datasourceId" %in% names(df)) {
        tibble::as_tibble(df)
      } else {
        NULL
      }
    }
  )
  daily_data <- purrr::compact(daily_data)
  daily_sensor_ids <- purrr::map_chr(
    daily_data,
    function(x) {
      if (nrow(x) == 0L) {
        ""
      } else {
        as.character(dplyr::pull(dplyr::slice(x, 1L), datasourceId))
      }
    }
  )
  names(daily_data) <- daily_sensor_ids

  hourly_files <- dplyr::filter(files, Frequency == "Hourly")
  hourly_data <- purrr::map(
    dplyr::pull(hourly_files, Filename),
    function(x) {
      df <- utils::read.csv(x)
      if ("datasourceId" %in% names(df)) {
        tibble::as_tibble(df)
      } else {
        NULL
      }
    }
  )
  hourly_data <- purrr::compact(hourly_data)
  hourly_sensor_ids <- purrr::map_chr(
    hourly_data,
    function(x) {
      if (nrow(x) == 0L) {
        ""
      } else {
        as.character(dplyr::pull(dplyr::slice(x, 1L), datasourceId))
      }
    }
  )
  names(hourly_data) <- hourly_sensor_ids

  reference_daily_files <- dplyr::filter(reference_files, Frequency == "Daily")
  daily_reference_data <- purrr::map(
    dplyr::pull(reference_daily_files, Filename),
    function(x) {
      df <- utils::read.csv(x)
      if ("datasourceId" %in% names(df)) {
        tibble::as_tibble(df)
      } else {
        NULL
      }
    }
  )
  daily_reference_data <- purrr::compact(daily_reference_data)
  names(daily_reference_data) <- purrr::map_chr(
    daily_reference_data,
    function(x) {
      if (nrow(x) == 0L) {
        ""
      } else {
        as.character(dplyr::pull(dplyr::slice(x, 1L), datasourceId))
      }
    }
  )

  reference_hourly_files <- dplyr::filter(reference_files, Frequency == "Hourly")
  hourly_reference_data <- purrr::map(
    dplyr::pull(reference_hourly_files, Filename),
    function(x) {
      df <- utils::read.csv(x)
      if ("datasourceId" %in% names(df)) {
        tibble::as_tibble(df)
      } else {
        NULL
      }
    }
  )
  hourly_reference_data <- purrr::compact(hourly_reference_data)
  names(hourly_reference_data) <- purrr::map_chr(
    hourly_reference_data,
    function(x) {
      if (nrow(x) == 0L) {
        ""
      } else {
        as.character(dplyr::pull(dplyr::slice(x, 1L), datasourceId))
      }
    }
  )

  sites_info <- read_monitor_info_from_monitor_tracking(
    "Clarity", listAvailableSensor = daily_sensor_ids, records_folder = records_folder
  )
  reference_info <- read_reference_info_from_monitor_tracking(records_folder = records_folder)

  list(
    Day = daily_data,
    Hour = hourly_data,
    DayReference = daily_reference_data,
    HourReference = hourly_reference_data,
    Info = sites_info,
    ReferenceInfo = reference_info,
    Date = start_date
  )
}

#' Load monthly PurpleAir CSV exports
#'
#' Loads the PurpleAir monthly CSV exports for a target month. The function reads
#' the CSVs using the frequency and datasource ID in each filename, and returns
#' the data structures used by the analysis reports.
#'
#' @details
#' **Run:**
#' 1. Validates the upload root folder input.
#' 2. Calculates the monthly folder name from the supplied date.
#' 3. Reads daily and hourly PurpleAir CSV files.
#' 4. Adds PM2.5 columns for the report templates.
#' 5. Loads monitor metadata for the PurpleAir sensors.
#'
#' **Data processing details:**
#' - Datasource IDs are parsed from the four- to six-digit sensor indexes in filenames.
#' - Files are kept only when a `time_stamp` column exists.
#' - The returned lists are named by the parsed datasource ID.
#' - Daily rows retain `pm2.5_atm` and `pm2.5_alt` and copy them to
#'   `pm2_5ConcMass24HourMean.raw` and `pm2_5ConcMass24HourMean.value`, respectively.
#' - Hourly rows retain the same source columns and copy them to
#'   `pm2_5ConcMass1HourMean.raw` and `pm2_5ConcMass1HourMean.value`, respectively.
#' - The metadata table is filtered to the loaded device IDs before returning.
#'
#' **File structure:**
#' \preformatted{
#' upload_root_folder/
#' └── CSV/
#'     └── PurpleAir/
#'         └── PurpleAir.YYYY-MM-DD.YYYY-MM-DD/
#'             ├── *Daily*.csv
#'             └── *Hourly*.csv
#' }
#'
#' @param start_date_of_month Date or date-like value used to select the target month.
#'   Defaults to today in `timezone`.
#' @param upload_root_folder Character string specifying the root upload folder.
#'   Defaults to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.
#' @param records_folder Folder containing CAMNMonitorTracking.xlsx. Defaults to
#'   `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#' @param timezone IANA timezone used to select the month. Defaults to UTC-05:00.
#'
#' @return A named list containing `PurpleAirDay`, `PurpleAirHour`, and `PurpleAirInfo`.
#'
#' @section Error handling:
#' The function stops with a clear message if `upload_root_folder` is missing or if the
#' monthly PurpleAir export folder cannot be read.
#'
#' @examples
#' \dontrun{
#' load_data_from_month_purpleAir(as.Date("2025-01-01"))
#' }
#'
#' @seealso
#' \code{\link{load_data_from_month_clarity}}
#'
#' @export
#' @concept role:process
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
load_data_from_month_purpleAir <- function(start_date_of_month = Sys.time(),
                                           upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
                                           records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
                                           timezone = "Etc/GMT+5") {
  timezone <- normalize_report_timezone(timezone)
  date <- checked_workflow_date(start_date_of_month, "start_date_of_month", timezone)
  start_date <- lubridate::floor_date(date, "month")
  if (is.null(upload_root_folder) || !is.character(upload_root_folder) || length(upload_root_folder) != 1L || !nzchar(upload_root_folder)) {
    stop("upload_root_folder must be provided or set via UPLOAD_ROOT_FOLDER")
  }

  end_date <- (start_date + lubridate::period(month = 1)) - 1L

  purple_air_folder <- file.path(
    upload_root_folder,
    "CSV",
    "PurpleAir",
    paste("PurpleAir", start_date, end_date, sep = ".")
  )

  if (!dir.exists(purple_air_folder)) {
    stop("PurpleAir export folder not found: ", purple_air_folder)
  }

  files <- purpleair_archive_files(purple_air_folder) %>%
    dplyr::mutate(Frequency = archive_file_frequency(Filename))
  if (all(is.na(files$Frequency))) {
    stop("No PurpleAir daily or hourly archive files found: ", purple_air_folder, call. = FALSE)
  }
  daily_files <- dplyr::filter(files, Frequency == "Daily")
  daily_data <- purrr::map(
    read_purpleair_archive_data(daily_files),
    function(x) {
      dplyr::mutate(
        x,
        pm2_5ConcMass24HourMean.value = pm2.5_alt,
        pm2_5ConcMass24HourMean.raw = pm2.5_atm
      )
    }
  )

  hourly_files <- dplyr::filter(files, Frequency == "Hourly")
  hourly_data <- purrr::map(
    read_purpleair_archive_data(hourly_files),
    function(x) {
      dplyr::mutate(
        x,
        pm2_5ConcMass1HourMean.value = pm2.5_alt,
        pm2_5ConcMass1HourMean.raw = pm2.5_atm
      )
    }
  )

  sites_info <- read_monitor_info_from_monitor_tracking(
    "PurpleAir", listAvailableSensor = daily_files$DeviceID, records_folder = records_folder
  ) %>%
    dplyr::filter(DeviceID %in% names(hourly_data)) %>%
    dplyr::filter(DeviceID %in% names(daily_data))

  list(
    PurpleAirDay = daily_data,
    PurpleAirHour = hourly_data,
    PurpleAirInfo = sites_info
  )
}

#' Render monthly analysis reports
#'
#' Loads the monthly Clarity and PurpleAir data, combines them into the report
#' structure, and renders the PM2.5 and NO2 analysis templates.
#'
#' @details
#' **Run:**
#' 1. Validates the upload root folder and template paths.
#' 2. Loads the monthly Clarity, Clarity reference, and PurpleAir CSV exports.
#' 3. Combines the loaded data with `duplicate_data()`.
#' 4. Renders both reports into `CSV/Analysis-Report/YYYY-MM` under the upload root.
#'
#' **Data processing details:**
#' - Monthly data are read from the Clarity and PurpleAir export folders.
#' - The combined list is passed to the report templates as `myData`.
#' - The `debug_turn_on` flag is forwarded to both report templates.
#'
#' The output month is selected in `timezone`. The renderer creates the output
#' folder when needed. It uses the filenames `Analysis_TemplatePM2_5` and
#' `Analysis_TemplateNO2` with the extension selected by each template's output
#' format. Both bundled templates produce PDFs.
#'
#' **File structure:**
#' \preformatted{
#' upload_root_folder/
#' `-- CSV/
#'     |-- Analysis-Report/
#'     |   `-- YYYY-MM/
#'     |-- Clarity/
#'     |   `-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
#'     |-- Clarity-Reference/
#'     |   `-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
#'     `-- PurpleAir/
#'         `-- PurpleAir.YYYY-MM-DD.YYYY-MM-DD/
#' }
#'
#' @param start_date_of_month Date or date-like value used to select the target month.
#'   Defaults to today in `timezone`.
#' @param upload_root_folder Character string specifying the root upload folder.
#'   Defaults to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.
#' @param pm25_template_path Path to the PM2.5 R Markdown template. Defaults to
#'   the matching file in `REPORT_TEMPLATE_FOLDER` if configured and present,
#'   or the bundled PM2.5 template otherwise.
#' @param no2_template_path Path to the NO2 R Markdown template. Uses the same
#'   folder and bundled fallback as `pm25_template_path`.
#' @param debug_turn_on Logical value passed to the report templates.
#' @param records_folder Folder containing CAMNMonitorTracking.xlsx. Defaults to
#'   `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#' @param timezone IANA timezone for report dates, grouping and timestamp labels.
#'   Defaults to fixed UTC-05:00 (`"Etc/GMT+5"`). Use `"America/New_York"` for Eastern time with daylight saving.
#'
#' @return An invisible list with the combined analysis `data` and the output paths
#'   `pm25_output` and `no2_output`.
#'
#' @section Error handling:
#' The function stops with clear messages if the upload root is missing, the report
#' templates cannot be found, the monthly data folders cannot be read, or the output
#' folder cannot be created.
#'
#' @examples
#' \dontrun{
#' render_monthly_analysis_reports(as.Date("2025-01-01"))
#' }
#'
#' @seealso
#' \code{\link{load_data_from_month_clarity}},
#' \code{\link{load_data_from_month_purpleAir}},
#' \code{\link{duplicate_data}}
#'
#' @export
#' @concept role:report
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
render_monthly_analysis_reports <- function(start_date_of_month = Sys.time(),
                                           upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
                                           pm25_template_path = default_report_template("Analysis_TemplatePM2_5.Rmd"),
                                           no2_template_path = default_report_template("Analysis_TemplateNO2.Rmd"),
                                           debug_turn_on = TRUE,
                                           records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
                                           timezone = "Etc/GMT+5") {
  timezone <- normalize_report_timezone(timezone)
  date <- checked_workflow_date(start_date_of_month, "start_date_of_month", timezone)
  current_date <- lubridate::floor_date(date, "month")
  if (is.null(upload_root_folder) || !is.character(upload_root_folder) || length(upload_root_folder) != 1L || !nzchar(upload_root_folder)) {
    stop("upload_root_folder must be provided or set via UPLOAD_ROOT_FOLDER")
  }
  if (!file.exists(pm25_template_path)) {
    stop("PM2.5 template not found: ", pm25_template_path)
  }
  if (!file.exists(no2_template_path)) {
    stop("NO2 template not found: ", no2_template_path)
  }

  clarity_data <- load_data_from_month_clarity(
    start_date_of_month = current_date,
    upload_root_folder = upload_root_folder,
    records_folder = records_folder,
    timezone = timezone
  )
  purple_air_data <- load_data_from_month_purpleAir(
    start_date_of_month = current_date,
    upload_root_folder = upload_root_folder,
    records_folder = records_folder,
    timezone = timezone
  )

  combined_data <- duplicate_data(c(clarity_data, purple_air_data))
  month <- format(current_date, "%Y-%m")
  report_directory <- create_analysis_report_directory(upload_root_folder, month)

  pm25_output <- render_report_template(
    pm25_template_path,
    params = report_template_params(pm25_template_path, list(
      title = paste0("PM2.5 Data Analysis for CAMN sensors - Month of ", month),
      myData = combined_data,
      debugTurnOn = debug_turn_on,
      start_date = current_date
    ), timezone),
    output_file = file.path(report_directory, "Analysis_TemplatePM2_5")
  )

  no2_output <- render_report_template(
    no2_template_path,
    params = report_template_params(no2_template_path, list(
      title = paste0("NO2 Data Analysis for CAMN sensors - Month of ", month),
      myData = combined_data,
      debugTurnOn = debug_turn_on,
      start_date = current_date
    ), timezone),
    output_file = file.path(report_directory, "Analysis_TemplateNO2")
  )

  invisible(list(
    data = combined_data,
    pm25_output = pm25_output,
    no2_output = no2_output
  ))
}
