# ---
# CLARITY API HELPER FUNCTIONS
# Helper functions for downloading, processing, and saving Clarity air quality data
# ---

# CSV export functionalities ----

#' Validate identifying fields in a Clarity download
#'
#' Checks that the export has at least one row and a nonblank `datasourceId`
#' for every row. Measurement quality is checked separately by reporting workflows.
#'
#' @param data Data frame containing the Clarity export.
#' @param description Label identifying the export in error messages.
#' @return Invisibly returns `NULL` on success. Invalid exports raise an error.
#' @keywords internal
validate_clarity_data <- function(data, description) {
  if (is.null(data) || nrow(data) == 0L) {
    stop("No ", description, " data to save. Check that the download contains rows with a datasourceId.",
         call. = FALSE)
  }

  ids <- data[["datasourceId"]]
  if (is.null(ids) || anyNA(ids) || any(!nzchar(trimws(ids)))) {
    stop(description, " data must have a datasourceId for every row.", call. = FALSE)
  }
}

#' Save Clarity sensor data to CSV file
#'
#' Exports Clarity air quality sensor data to a standardized CSV file format.
#' Handles null data by creating error files and uses standardized naming convention.
#'
#' @param sensorId Character string of the sensor/device ID
#' @param tb Data frame containing the sensor data to save
#' @param owner Character string identifying the sensor owner
#' @param shortcode Character string with the site short code
#' @param average Character string specifying aggregation period ("Daily", "Hourly")
#' @param foldername Character string path to output directory
#' @param current_date Date object used to determine file naming dates
#'
#' @return NULL.
#'
#' @details
#' File naming convention: YYYYMMDD-YYYYMMDD_CN_sensorId-owner_shortcode_average.csv
#' Where CN stands for Clarity and dates represent the data period.
#'
#' @examples
#' \dontrun{
#' save_clarity_aq_to_csv(
#'   sensorId = "CLARITY123",
#'   tb = sensor_data,
#'   owner = "Smith",
#'   shortcode = "SITE01",
#'   average = "Daily",
#'   foldername = "/path/to/output",
#'   current_date = Sys.Date()
#' )
#' }
#'
#' @keywords internal
save_clarity_aq_to_csv <- function(sensorId, tb, owner, shortcode, average, foldername, current_date) {
  bounds <- previous_month_bounds(current_date, iso8601 = FALSE)
  month_start <- format(bounds$start, "%Y%m%d", tz = "UTC")
  month_end <- format(bounds$end, "%Y%m%d", tz = "UTC")

  filename <-
    paste(
      month_start, "-", month_end, "_",
      "CN", "_", sensorId, "-", owner, "_", shortcode, "_",
      average, ".csv",
      sep = ""
    )

  # Handle NULL data by creating error file
  if (is.null(tb)) {
    errorMessage <- data.frame(Error = "Empty data! Please recheck sensor configuration.")
    utils::write.csv(errorMessage, file = file.path(foldername, filename), row.names = FALSE)
    return(invisible(NULL))
  }
  utils::write.csv(tb, file = file.path(foldername, filename), row.names = FALSE)
}

#' Save Clarity reference station data to CSV file
#'
#' Exports Clarity reference station data to a standardized CSV file format.
#' Uses 2-digit year format and extracts datasource ID from the data.
#'
#' @param tb Data frame containing reference station data with datasourceId column
#' @param average Character string specifying aggregation period ("Daily", "Hourly")
#' @param foldername Character string path to output directory
#' @param current_date Date object used to determine file naming dates
#'
#' @return NULL (function called for side effects)
#'
#' @details
#' File naming convention: YYMMDD-YYMMDD_datasourceId_average.csv
#' Where datasourceId is extracted from the first row of the data.
#'
#' @section Error handling:
#' Empty reference data or a row without a `datasourceId` raises an error
#' before any CSV is written.
#'
#' @examples
#' \dontrun{
#' save_clarity_aq_reference_to_csv(
#'   tb = reference_data,
#'   average = "Hourly",
#'   foldername = "/path/to/reference",
#'   current_date = Sys.Date()
#' )
#' }
#'
#' @keywords internal
save_clarity_aq_reference_to_csv <- function(tb, average, foldername, current_date) {
  validate_clarity_data(tb, "Clarity reference")

  bounds <- previous_month_bounds(current_date, iso8601 = FALSE)
  month_start <- format(bounds$start, "%y%m%d", tz = "UTC")
  month_end <- format(bounds$end, "%y%m%d", tz = "UTC")

  filename <-
    paste(
      month_start, "-", month_end, "_", tb[["datasourceId"]][[1L]], "_",
      average, ".csv",
      sep = ""
    )

  utils::write.csv(tb, file = file.path(foldername, filename), row.names = FALSE)
}

# API Clarity request - single ----

#' Create Clarity API report request for single device
#'
#' Submits a POST request to the Clarity API v2 to generate a data report
#' for a specific device within an organization.
#'
#' @param deviceID Character string of the device ID to request data for
#' @param organization Character string of the organization ID
#' @param clarityKey Character string containing the Clarity API key
#' @param averageTime Character string specifying aggregation ("day", "hour")
#' @param startT Character string with ISO start timestamp
#' @param endT Character string with ISO end timestamp
#'
#' @return List containing the API response with reportId
#'
#' @keywords internal
clarity_post_single_device_report <- function(deviceID, organization, clarityKey, averageTime, startT, endT) {
  body <- list(
    org = organization,
    outputFrequency = averageTime,
    report = "datasource-measurements",
    startTime = startT,
    endTime = endT,
    datasourceIds = list(deviceID)
  )

  req <- httr2::request("https://clarity-data-api.clarity.io/v2/report-requests")
  req <- req %>%
    httr2::req_headers("x-api-key" = clarityKey) %>%   #set headers for API_KEY
    httr2::req_method("POST") %>%                            #set HTTP method
    httr2::req_body_json(body)

  response <- httr2::req_perform(req)
  resp_body <- httr2::resp_body_json(response)  #get response's body

  return(resp_body)
}

#' Get Clarity data for single device
#'
#' Retrieves air quality data for a specific Clarity device by creating a report
#' request and polling until completion, then downloading the CSV data.
#'
#' @param deviceID Character string of the device ID
#' @param orgID Character string of the organization ID
#' @param clarityKey Character string containing the Clarity API key
#' @param averageTime Character string specifying aggregation ("day", "hour")
#' @param startT Character string with ISO start timestamp
#' @param endT Character string with ISO end timestamp
#'
#' @return Data frame with sensor measurements. Report or download failures, empty data,
#'   and rows without a `datasourceId` raise an error.
#' @details The first URL is downloaded. The console points to the
#'   [Clarity polling guide](https://api-docs.clarity.io/v2/measurements/report-request-poll.html)
#'   and warns if the report contains additional URLs.
#'
#' @examples
#' \dontrun{
#' data <- clarity_get_single_device_data(
#'   deviceID = "CLARITY123",
#'   orgID = "ORG456",
#'   clarityKey = "api_key",
#'   averageTime = "hour",
#'   startT = "2025-01-01T00:00:00Z",
#'   endT = "2025-01-31T23:59:59Z"
#' )
#' }
#'
#' @export
clarity_get_single_device_data <- function(deviceID, orgID, clarityKey, averageTime, startT, endT) {
  fetchReport <- clarity_post_single_device_report(deviceID, orgID,
                                             clarityKey, averageTime,
                                             startT, endT)
  print("Fetched report")

  clarity_download_report_csv(
    fetchReport$reportId, clarityKey,
    function(url, reportId) clarity_fetch_csv_from_url(url)
  )
}

# Data processing functions ----

#' Fetch Clarity data from URL
#'
#' Downloads CSV data from a Clarity API-provided URL.
#'
#' @param clarityURL Character string URL to the CSV data file
#'
#' @return Data frame with the downloaded data
#'
#' @keywords internal
clarity_fetch_csv_from_url <- function(clarityURL) {
  data <- readr::read_csv(clarityURL, name_repair = "unique_quiet")
  return(data)
}

#' Fetch Clarity data from URL through httr2 request for fixture capture
#'
#' Downloads CSV data from a Clarity API-provided URL.
#'
#' @param clarityURL Character string URL to the CSV data file
#' @param clarityReportId Report ID accepted for compatibility with the historical
#'   report download callback. The request uses `clarityURL`.
#'
#' @return Data frame with the downloaded data
#'
#' @keywords internal

clarity_fetch_csv_from_url_through_httr2 <- function(clarityURL, clarityReportId = NULL) {
  resp <- httr2::request(clarityURL) %>%
    httr2::req_perform()

  csv_text <- httr2::resp_body_string(resp)

  readr::read_csv(
    I(csv_text),
    show_col_types = FALSE,
    name_repair = "unique_quiet"
  )
}

#' Poll Clarity API for report completion
#'
#' Polls the Clarity API report endpoint until the report is ready or timeout.
#' Checks at most 50 times, with 10 seconds between checks.
#'
#' @param reportId Character string of the report ID to check
#' @param clarityKey Character string containing the Clarity API key
#'
#' @return List containing the status and download URLs of a successful report.
#'   Failed reports, invalid responses and poll exhaustion raise an error.
#'
#' @keywords internal
clarity_poll_report_status <- function(reportId, clarityKey) {
  max_attempts <- 50L
  for (attempt in seq_len(max_attempts)) {
    req <- glue::glue("https://clarity-data-api.clarity.io/v2/report-requests/{reportId}") %>%
      httr2::request() %>%
      httr2::req_headers("x-api-key" = clarityKey) %>%
      httr2::req_method("GET")

    resp_body <- tryCatch(
      httr2::resp_body_json(httr2::req_perform(req)),
      error = function(err) {
        stop("Could not check Clarity report ", reportId, ". ", conditionMessage(err), call. = FALSE)
      }
    )
    status <- if (is.list(resp_body)) resp_body[["reportStatus"]]
    if (identical(status, "succeeded")) {
      return(resp_body)
    }
    if (identical(status, "failed")) {
      detail <- resp_body[["message"]]
      if (!is.character(detail) || !isTRUE(nzchar(detail, keepNA = TRUE))) {
        detail <- "Clarity did not provide a reason."
      }
      stop("Clarity report ", reportId, " failed. ", detail, call. = FALSE)
    }
    if (!identical(status, "in-progress")) {
      stop("Clarity report ", reportId, " returned an invalid status.", call. = FALSE)
    }
    if (attempt < max_attempts) {
      Sys.sleep(10)
    }
  }
  stop("Clarity report ", reportId, " timed out after ", max_attempts, " status checks.", call. = FALSE)
}

#' Download the CSV for a completed Clarity report
#'
#' Polls a historical report, passes its first download URL to the supplied
#' fetch callback, and validates the returned data. Warns if the report contains
#' additional URLs.
#'
#' @param reportId Nonempty Clarity historical report ID.
#' @param clarityKey Clarity API key used for polling.
#' @param fetch_csv_func Function taking the download URL and report ID, in that
#'   order, and returning a data frame.
#' @return A nonempty data frame with a usable `datasourceId` on every row.
#'   Polling, download, and validation failures raise errors.
#' @keywords internal
clarity_download_report_csv <- function(reportId, clarityKey, fetch_csv_func) {
  if (!is.character(reportId) || !isTRUE(nzchar(reportId, keepNA = TRUE))) {
    stop("Clarity did not return a historical report ID.", call. = FALSE)
  }

  report <- clarity_poll_report_status(reportId, clarityKey)
  print("Got report")
  urls <- report[["urls"]]
  url <- if (length(urls) > 0L) urls[[1L]]
  if (!is.character(url) || !isTRUE(nzchar(url, keepNA = TRUE))) {
    stop("Clarity report ", reportId, " has no usable download URL.", call. = FALSE)
  }

  polling_guide <- "https://api-docs.clarity.io/v2/measurements/report-request-poll.html"
  message("Clarity currently documents one download URL per report. ",
          "Refer to the Clarity polling guide if this changes. ", polling_guide)
  if (length(urls) > 1L) {
    warning("Clarity report ", reportId, " returned ", length(urls), " download URLs. ",
            "Downloading the first URL. ", polling_guide, call. = FALSE)
  }

  data <- tryCatch(
    fetch_csv_func(url, reportId),
    error = function(err) {
      stop("Could not download the CSV for Clarity report ", reportId, ". ",
           conditionMessage(err), call. = FALSE)
    }
  )
  validate_clarity_data(data, paste("Clarity report", reportId))
  print("Got CSV file")
  data
}

#' Split Clarity data by datasource IDs
#'
#' Separates a combined Clarity dataset into individual data frames
#' for each specified datasource ID (sensor).
#'
#' @param data Data frame containing combined Clarity sensor data
#' @param datasourceIds Character vector of datasource IDs to split by
#'
#' @return List of data frames, one per datasource ID. Empty data returns error frame.
#'
#' @details
#' If no data is found for a datasource ID, returns a data frame with error message.
#' This helps identify missing sensors during processing.
#'
#' @examples
#' \dontrun{
#' sensor_list <- split_clarity_data_by_datasource(
#'   data = combined_data,
#'   datasourceIds = c("SENSOR001", "SENSOR002")
#' )
#' }
#'
#' @export
split_clarity_data_by_datasource <- function(data, datasourceIds) {
  result <- purrr::map(
    .x = datasourceIds,
    .f = function(x) {
      filteredData <- data %>% dplyr::filter(datasourceId == x)

      if (nrow(filteredData) == 0) {
        filteredData <- data.frame("Error: No data found!")  # Empty error frame
      }

      return(filteredData)
    }
  )

  return(result)
}

#' Split Clarity reference station data by datasource
#'
#' Filters and separates reference station data from combined Clarity dataset.
#' Only includes reference stations that start with "R" and are in the tracking file.
#'
#' @param data Data frame containing combined Clarity data with sensor and reference stations
#' @param records_folder Folder containing CAMNMonitorTracking.xlsx. Defaults to
#'   `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#'
#' @return Named list of data frames, split by reference station datasource ID.
#'   The list is empty when no tracked reference station has rows.
#'
#' @details
#' - Filters for sourceId starting with "R" (reference stations)
#' - Cross-references with monitor tracking file for valid reference stations
#'
#' @examples
#' \dontrun{
#' ref_stations <- split_clarity_reference_data_by_datasource(combined_data)
#' }
#'
#' @export
split_clarity_reference_data_by_datasource <- function(data,
                                                      records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")) {
  referenceSiteInfo <- read_reference_info_from_monitor_tracking(records_folder = records_folder)
  filteredData <- data %>%
    dplyr::filter(grepl("^R", sourceId)) %>% # Only take reference sites
    dplyr::filter(datasourceId %in% (referenceSiteInfo %>% dplyr::pull("DatasourceID")))

  return(split(filteredData, filteredData$datasourceId))
}

# API Clarity request - Organization ----

#' Create Clarity API report request for all organization devices
#'
#' Submits a POST request to get data for all devices within an organization.
#' Uses allDatasources=TRUE to retrieve data from all sensors in the org.
#'
#' @param organization Character string of the organization ID
#' @param clarityKey Character string containing the Clarity API key
#' @param averageTime Character string specifying aggregation ("day", "hour")
#' @param startT Character string with ISO start timestamp
#' @param endT Character string with ISO end timestamp
#'
#' @return List containing the API response with reportId
#'
#' @keywords internal
clarity_post_organization_report <- function(organization, clarityKey, averageTime, startT, endT) {
  body <- list(
    org = organization,
    outputFrequency = averageTime,
    report = "datasource-measurements",
    allDatasources = TRUE,
    startTime = startT,
    endTime = endT
  )

  req <- httr2::request("https://clarity-data-api.clarity.io/v2/report-requests")
  req <- req %>%
    httr2::req_headers("x-api-key" = clarityKey) %>%   #set headers for API_KEY
    httr2::req_method("POST") %>%                            #set HTTP method
    httr2::req_body_json(body)

  response <- httr2::req_perform(req)
  resp_body <- httr2::resp_body_json(response)  #get response's body

  return(resp_body)
}

#' Get Clarity data for all devices in organization
#'
#' Retrieves air quality data for all devices within a Clarity organization.
#' Creates report request, polls for completion, then downloads the data.
#'
#' @param orgID Character string of the organization ID
#' @param clarityKey Character string containing the Clarity API key
#' @param averageTime Character string specifying aggregation ("day", "hour")
#' @param startT Character string with ISO start timestamp
#' @param endT Character string with ISO end timestamp
#'
#' @return Data frame with organization sensor data. Report or download failures, empty data,
#'   and rows without a `datasourceId` raise an error.
#'
#' @details
#' This is the primary function used by save_clarity_to_csv() to download
#' data for entire organizations rather than individual sensors, which reduce API calls.
#' The first URL is downloaded. The console points to the
#' [Clarity polling guide](https://api-docs.clarity.io/v2/measurements/report-request-poll.html)
#' and warns if the report contains additional URLs.
#'
#' @param fetch_csv_func Function used to fetch and parse the CSV payload.
#'
#' @examples
#' \dontrun{
#' org_data <- clarity_get_organization_data(
#'   orgID = "ORG123",
#'   clarityKey = "api_key",
#'   averageTime = "day",
#'   startT = "2025-01-01T00:00:00Z",
#'   endT = "2025-01-31T23:59:59Z"
#' )
#' }
#'
#' @export
clarity_get_organization_data <- function(orgID, clarityKey, averageTime, startT, endT,
                                          fetch_csv_func = clarity_fetch_csv_from_url_through_httr2) {
  fetchReport <- clarity_post_organization_report(orgID,
                                                     clarityKey, averageTime,
                                                     startT, endT)
  print("Fetched report")

  clarity_download_report_csv(fetchReport$reportId, clarityKey, fetch_csv_func)
}

# Status monitoring ----

#' Get Clarity device status summary for organization
#'
#' Retrieves the current operational status of all devices within a Clarity organization.
#' Used for monitoring sensor health and connectivity.
#'
#' @param organization Character string of the organization ID
#' @param clarityKey Character string containing the Clarity API key
#'
#' @return List containing device status information from the API
#'
#' @details
#' Returns status information including device connectivity, last data timestamp,
#' and operational health metrics for all sensors in the organization.
#'
#' @examples
#' \dontrun{
#' status <- clarity_get_organization_status(
#'   organization = "ORG123",
#'   clarityKey = "api_key"
#' )
#' }
#'
#' @export
clarity_get_organization_status <- function(organization, clarityKey) {
  req <- httr2::request("https://clarity-data-api.clarity.io/v2/devices/nodes/status-summary")
  req <- req %>%
    httr2::req_headers("x-api-key" = clarityKey) %>%
    httr2::req_method("GET") %>%
    httr2::req_url_query(
      org = organization
    )

  response <- httr2::req_perform(req)
  resp_body <- httr2::resp_body_json(response)  #get response's body

  return(resp_body)
}

# Development notes: Finish testing: 30 Sep 2025
# Updates
# - Change functions naming convention
# - Add roxygen documentatation
# - Clean up code
# - Removed deprecated functions (Clarity v1)
# - Removed outdated comments
# - Update error messages
