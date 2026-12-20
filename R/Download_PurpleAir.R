#' Download PurpleAir data and save to CSV files
#'
#' Downloads PurpleAir sensor data for the previous month, saves daily and hourly
#' CSV exports for each sensor, and records a log entry to avoid duplicate runs.
#'
#' @details
#' **Run:**
#' 1. **Validation**: Checks required parameters and folder structure
#' 2. **Log check**: Verifies if data for the target month has already been processed
#' 3. **Time calculation**: Determines the previous month's date range for data extraction
#' 4. **Retrieve monitor info**: Retrieves sensor information from monitor tracking
#' 5. **API requests**: Downloads data for each sensor using the PurpleAir API
#' 6. Uses `automatic_download` to decide whether to save an incomplete download
#' 7. **File operations**: Creates folder structure and saves CSV files (daily and hourly)
#' 8. **Logging**: Records completion status to prevent duplicate processing
#'
#' **Data processing details:**
#' - Uses `previous_month_bounds()` to compute timestamps for the previous month
#' - Splits and saves sensor data by device ID
#'
#' **File structure:**
#' \preformatted{
#' root_folder/
#' +-- CSV/
#'     +-- PurpleAir/
#'         +-- PurpleAir.YYYY-MM-DD.YYYY-MM-DD/
#'             +-- [sensor files]
#' +-- CSV/Exports/PurpleAirLog.csv
#' }
#'
#' @param current_date Date, date string, or timestamp used to select the
#'   preceding UTC calendar month. Defaults to today in UTC.
#' @param root_folder Character string specifying the root folder path for file operations. Defaults to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.
#' @param records_folder Character string specifying the folder path where the monitor tracking Excel file is located. Defaults to `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#' @param purpleair_api_key Character string containing the PurpleAir API key. Defaults to `Sys.getenv("PURPLEAPI")`.
#' @param is_testing Logical. When `TRUE`, remove the rate-limiter delay.
#'   Requests use the configured provider endpoint unless intercepted by tests.
#' @param automatic_download Mode for incomplete downloads. `"AUTO_ACCEPT"`
#'   saves the available data and marks the month complete, `"AUTO_REJECT"`
#'   leaves the archive and log untouched, and `"MANUAL"` prompts for Y/N in an
#'   interactive R session. Non-interactive `"MANUAL"` runs follow `"AUTO_REJECT"`.
#'   Defaults to `AUTOMATIC_DOWNLOAD`, or `"MANUAL"` when that variable is unset.
#'   Values are case-sensitive and invalid values raise an error before downloading.
#'
#' @return NULL (invisible). Called for side effects: creates CSV files and appends to a log.
#'
#' @section Error handling:
#' Stops with clear messages if required inputs are missing or file operations fail.
#' Individual API request errors are reported while the remaining requests continue.
#' If any request fails, lists the failed sensor IDs and frequencies. Accepting
#' the incomplete download saves successful downloads and records `COMPLETED` in
#' `PurpleAirLog.csv`, even if no requests succeeded. Declining leaves the
#' archives and log untouched so the month can be retried. Complete downloads
#' are saved without confirmation. Later runs skip completed months.
#'
#' @examples
#' \dontrun{
#' save_purpleAir_to_csv(Sys.Date(), root_folder = "~/project_uploads")
#' }
#'
#' @seealso
#' \code{\link{previous_month_bounds}},
#' \code{\link{read_monitor_info_from_monitor_tracking}},
#' \code{\link{get_single_sensor_data_custom}},
#' \code{\link{save_aq_to_csv}}
#'
#' @export
#' @concept role:download
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @concept addCheckSetupFolder:true
save_purpleAir_to_csv <- function(current_date = as.Date(.workflow_now(), tz = "UTC"),
                                  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
                                  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
                                  purpleair_api_key = Sys.getenv("PURPLEAPI"),
                                  is_testing = FALSE,
                                  automatic_download = Sys.getenv("AUTOMATIC_DOWNLOAD", unset = "MANUAL")) {
  validate_automatic_download(automatic_download)
  current_date <- checked_workflow_date(current_date, timezone = "UTC")
  # Validate required parameters
  if (is.null(root_folder) || root_folder == "") {
    stop("root_folder parameter is required. Set UPLOAD_ROOT_FOLDER environment variable or provide explicit path.")
  }

  calc_time_day_only <- previous_month_bounds(current_date, date_only = TRUE)
  start_of_last_month <- calc_time_day_only$start
  start_of_current_month <- calc_time_day_only$end
  log_path <- file.path(root_folder, "CSV", "Exports", "PurpleAirLog.csv")
  if (file.exists(log_path)) {
    logfile <- utils::read.csv(log_path)
    if (start_of_last_month %in% logfile$OriginDate[logfile$Complete %in% "COMPLETED"]) {
      return(invisible(NULL))
    }
  }

  if (is.null(purpleair_api_key) || purpleair_api_key == "") {
    stop("purpleair_api_key parameter is required. Set PURPLEAPI environment variable or provide explicit key.")
  }

  # Check folder structure and Excel file
  if (!check_folder_and_file_structure(root_folder, debug = TRUE)) {
    stop("Required folder structure not found. Please run setup_folder_and_file_structure() first.")
  }
  if (!check_excel_file(records_folder, testing = FALSE)) {
    stop("Required Excel file (CAMNMonitorTracking.xlsx) not found or has incorrect structure. Please run setup_excel_file() first.")
  }

  calc_time <- previous_month_bounds(current_date, nextMonth = TRUE)
  start_timestamp <- calc_time$start
  end_timestamp <- calc_time$end

  # API key and monitor tracking info
  api_key <- purpleair_api_key

  sitesInfo <- read_monitor_info_from_monitor_tracking("PurpleAir", records_folder = records_folder)

  sensor_ids <- sitesInfo[["DeviceID"]]
  sensor_owners <- sitesInfo[["Owner"]]
  sensor_shortcode <- sitesInfo[["ShortCode"]]

  # Fetch both frequencies before deciding whether to save an incomplete month.
  rate <- if (is_testing) purrr::rate_delay(0) else purrr::rate_delay(2)
  slow_get <- purrr::slowly(get_single_sensor_data_custom, rate = rate, quiet = TRUE)
  fetch_history <- purrr::possibly(slow_get, otherwise = NULL, quiet = FALSE)
  downloads <- purrr::map(c(Daily = "1440", Hourly = "60"), function(gap) {
    purrr::map(
      sensor_ids, fetch_history,
      neededFields = "temperature,humidity,pm2.5_alt,pm2.5_atm,pm2.5_cf_1",
      starting = start_timestamp, ending = end_timestamp, gap = gap, api_key = api_key
    )
  })

  failed <- lapply(downloads, function(data) vapply(data, is.null, logical(1)))
  failed_requests <- c(
    sprintf("%s (daily)", sensor_ids[failed$Daily]),
    sprintf("%s (hourly)", sensor_ids[failed$Hourly])
  )
  if (length(failed_requests) > 0L) {
    total_requests <- length(sensor_ids) * length(downloads)
    message(
      "PurpleAir download for ", start_of_last_month,
      " is incomplete. Failed requests: ", paste(failed_requests, collapse = ", "), ". ",
      total_requests - length(failed_requests), " of ", total_requests, " requests succeeded."
    )
    if (!accept_partial_download(
      automatic_download,
      interactive() && ask_yes_no("Save available PurpleAir data and mark the month complete?")
    )) {
      message("No CSVs or completion entry were written. Rerun to retry.")
      return(invisible(NULL))
    }
  }

  newFolderName <- paste("PurpleAir.", as.character(start_of_last_month), ".", as.character(start_of_current_month), sep = "")
  folderPath <- file.path("CSV", "PurpleAir", newFolderName)
  create_new_folder(folderPath, root_path = root_folder)

  # Export successful histories after an incomplete month is accepted.
  for (average in names(downloads)) {
    available <- !failed[[average]]
    purrr::pwalk(
      list(
        sensor_ids[available], downloads[[average]][available],
        sensor_owners[available], sensor_shortcode[available]
      ),
      save_aq_to_csv,
      average = average,
      foldername = file.path(root_folder, folderPath),
      current_date = current_date
    )
  }

  # append to log to mark completion
  utils::write.table(
    data.frame(OriginDate = c(start_of_last_month), Complete = c("COMPLETED")),
    file = log_path,
    sep = ",",
    col.names = FALSE,
    row.names = FALSE,
    append = TRUE
  )

  invisible(NULL)
}
