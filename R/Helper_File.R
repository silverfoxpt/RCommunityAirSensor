# Example for package development
# create_new_folder("data/csv")
# create_new_folder("output", "/path/to/project")

#' Create New Folder Directory
#'
#' Creates a new folder directory with optional root path specification.
#' Uses recursive creation to build nested directory structures.
#'
#' @param folderPath Character string specifying the folder path to create
#' @param root_path Character string specifying root directory (default: current working directory)
#'
#' @return Invisibly returns the result of [dir.create()] when creating a
#'   directory, or `NULL` when the path already exists.
#'
#' @details
#' If root_path is NULL, uses current working directory as base.
#' Creates nested directories recursively if they don't exist.
#'
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @keywords internal
create_new_folder <- function(folderPath, root_path = NULL) {
  if (is.null(root_path)) {
    root_path <- getwd()
  }
  data_dir <- file.path(root_path, folderPath)

  if (!file.exists(data_dir)) {
    dir.create(data_dir, recursive = TRUE)
  }
}

#' Read a worksheet from a monitor tracking workbook
#'
#' Uses row 2 as the header, starts at column A, and reads through the last
#' populated row. Blank and duplicate header names are repaired.
#'
#' @param path Path to the tracking XLSX file.
#' @param sheet Worksheet name or index.
#' @param last_column One-based index of the last column to read.
#' @return A tibble containing the selected worksheet range.
#' @keywords internal
read_tracking_sheet <- function(path, sheet, last_column) {
  worksheet_row_limit <- 1048576L
  readxl::read_xlsx(
    path = path,
    sheet = sheet,
    range = readxl::cell_limits(c(2L, 1L), c(NA_integer_, last_column)),
    guess_max = worksheet_row_limit,
    .name_repair = "unique_quiet"
  )
}

#' Read monitor metadata from the tracking workbook
#'
#' The `MonitorStatus` sheet of `CAMNMonitorTracking.xlsx` identifies the
#' monitors eligible for each provider or survey workflow. The function
#' uses row 2 as the header before applying the selection rules.
#'
#' @param type One of `"Clarity"`, `"PurpleAir"`, or `"Qualtrics"`.
#' @param listAvailableSensor Optional character vector of API IDs. Only
#'   matching `DeviceID` rows are retained. The default `NULL` keeps all
#'   eligible rows.
#' @param records_folder Folder containing CAMNMonitorTracking.xlsx. Defaults to
#'   `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#'
#' @return A tibble with one row per eligible workbook row in workbook order.
#'   It includes `DeviceID` (API ID), `OrgID`, `ShortCode`, `SiteName`, the
#'   sharing setting, and owner. Clarity and PurpleAir results also include
#'   `Type` and `Subtype`. A workbook with no matching rows yields a
#'   zero-row tibble.
#'
#' @details
#' Clarity selects labels beginning with `CN`, API IDs beginning with `D`,
#' and organization IDs of at least six characters. PurpleAir selects
#' labels beginning with `PA`, valid four- to six-digit sensor indices, and
#' a sharing setting containing lowercase `public`. Qualtrics selects
#' nonempty rows with a short code of at least three characters and the
#' same sharing rule.
#'
#' A Clarity or PurpleAir monitor with a short code in the reference-site
#' sheet is classified as co-located. For the remaining monitors from those
#' providers, the function checks for `park` in the site name, ignoring case,
#' to assign park or non-park status.
#'
#' @examples
#' example_records <- system.file("extdata", package = "CoAirSensor", mustWork = TRUE)
#' monitors <- read_monitor_info_from_monitor_tracking("Clarity", records_folder = example_records)
#' nrow(monitors)
#' @seealso [setup_excel_file()], [read_reference_info_from_monitor_tracking()]
#'
#' @export
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
read_monitor_info_from_monitor_tracking <- function(type, listAvailableSensor = NULL,
                                                    records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")) {
  # Read monitor tracking data from Excel file and standardize column names
  readMonitorTracking <-
    read_tracking_sheet(
      path = file.path(records_folder, "CAMNMonitorTracking.xlsx"),
      sheet = "MonitorStatus",
      last_column = 11L
    ) %>%
    dplyr::as_tibble() %>%
    dplyr::rename("DeviceID" = "API ID") %>%
    dplyr::rename("OrgID" = "Dashboard/API Organization ID") %>%
    dplyr::rename("ShortCode" = "Location Short Code") %>%
    dplyr::rename("SiteName" = "Deployed Site Location")

  # Filter and process data based on sensor type
  if (type == "Clarity") {
    # Get reference site short codes for co-located identification
    reference_shortcodes <- get_reference_site_shortcodes(records_folder = records_folder)

    # Filter for Clarity sensors: CN prefix, device ID starts with D, valid org ID
    sitesInfo <- readMonitorTracking %>%
      dplyr::filter(substr(Label, 1, 2) == "CN") %>%
      dplyr::filter(substr(DeviceID, 1, 1) == "D") %>%
      dplyr::filter(OrgID != "", !is.na(OrgID), nchar(OrgID) >= 6) %>%
      dplyr::rename_with(~ ifelse(stringr::str_detect(., "ID Number"), "NodeID", .)) %>%
      dplyr::mutate(Type = "Clarity") %>%
      # Classify sites by location type for analysis (using dynamic reference codes)
      dplyr::mutate(Subtype = dplyr::case_when(
        ShortCode %in% reference_shortcodes ~ "Co-located",
        grepl("park", SiteName, ignore.case = TRUE) ~ "Park",
        TRUE ~ "Non-park"
      ))
  } else if (type == "PurpleAir") {
    # Get reference site short codes for co-located identification
    reference_shortcodes <- get_reference_site_shortcodes(records_folder = records_folder)

    sitesInfo <- readMonitorTracking %>%
      dplyr::filter(substr(Label, 1, 2) == "PA") %>%
      dplyr::mutate(DeviceID = normalize_purpleair_sensor_ids(DeviceID)) %>%
      dplyr::filter(!is.na(DeviceID), grepl("public", `Data Sharing Setting`)) %>%
      dplyr::mutate(Type = "PurpleAir") %>%
      # Classify sites by location type for analysis (using dynamic reference codes)
      dplyr::mutate(Subtype = dplyr::case_when(
        ShortCode %in% reference_shortcodes ~ "Co-located",
        grepl("park", SiteName, ignore.case = TRUE) ~ "Park",
        TRUE ~ "Non-park"
      ))
  } else if (type == "Qualtrics") {
    # Filter for Qualtrics surveys: non-empty rows, valid short codes, public sharing
    numCol <- ncol(readMonitorTracking)
    sitesInfo <- readMonitorTracking %>%
      dplyr::filter(rowSums(is.na(.) | . == "") < numCol) %>%
      dplyr::filter(nchar(ShortCode) >= 3) %>%
      dplyr::filter(grepl("public", `Data Sharing Setting`))
  }

  # Apply additional sensor filtering if provided
  if (!is.null(listAvailableSensor)) {
    sitesInfo <- sitesInfo %>% dplyr::filter(DeviceID %in% listAvailableSensor)
  }
  return(sitesInfo)
}

# Example for package development
# ref_codes <- get_reference_site_shortcodes()

#' Get Reference Site Short Codes
#'
#' Extracts short codes from reference sites for identifying co-located sensors.
#' Used to dynamically determine which sensors are co-located with reference stations.
#'
#' @param records_folder Folder containing CAMNMonitorTracking.xlsx. Defaults to
#'   `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#'
#' @return Character vector of short codes from all reference sites
#'
#' @details
#' Reads reference site data and extracts short codes to identify co-located sensors.
#' This eliminates hardcoded values and ensures accuracy when reference sites change.
#'
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @keywords internal
get_reference_site_shortcodes <- function(records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")) {
  # Read reference site data to get current short codes
  reference_data <- read_reference_info_from_monitor_tracking(records_folder = records_folder)

  # Extract unique short codes and remove any empty/NA values
  shortcodes <- reference_data %>%
    dplyr::pull(ShortCode) %>%
    unique() %>%
    .[!is.na(.) & . != ""]

  return(shortcodes)
}

#' Read Reference Site Information from Tracking File
#'
#' Extracts reference station information from CAMNMonitorTracking.xlsx.
#' Processes ReferenceSiteData sheet for air quality reference stations.
#'
#' @param records_folder Folder containing CAMNMonitorTracking.xlsx. Defaults to
#'   `Sys.getenv("RECORDS_ROOT_FOLDER")`.
#'
#' @return Tibble containing reference site information with standardized columns
#'
#' @details
#' Reads from ReferenceSiteData sheet and standardizes column names.
#' Filters out rows with missing datasource IDs and adds type classification.
#'
#' @examples
#' \dontrun{
#' reference_sites <- read_reference_info_from_monitor_tracking()
#' }
#'
#' @export
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
read_reference_info_from_monitor_tracking <- function(records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")) {
  # Read reference site data from Excel and standardize column names
  readReferenceTracking <-
    read_tracking_sheet(
      path = file.path(records_folder, "CAMNMonitorTracking.xlsx"),
      sheet = "ReferenceSiteData",
      last_column = 5L
    ) %>%
    dplyr::as_tibble() %>%
    # Standardize column names to match sensor data format
    dplyr::rename("DatasourceID" = "Datasource ID") %>%
    dplyr::mutate(DeviceID = DatasourceID) %>%
    dplyr::rename("ShortCode" = "Short Code") %>%
    dplyr::rename("SiteName" = "Site Name") %>%
    dplyr::rename("CollectPM25" = "Collect PM2.5") %>%
    dplyr::rename("CollectNO2" = "Collect NO2") %>%
    # Remove rows with missing datasource IDs
    dplyr::filter(!is.na(DatasourceID)) %>%
    # Add type classification for consistency
    dplyr::mutate(Type = "Reference") %>%
    dplyr::mutate(Subtype = "Reference")

  return(readReferenceTracking)
}

# Example for package development
# archive_file_frequency(c(
#   "CSV/Clarity/20260401-20260430_CN_NY036_Daily.csv",
#   "PA_Hourly_12345.csv",
#   "unknown.csv"
# ))

#' Identify the sampling frequency of archive files
#'
#' Reads the frequency from the filename in current and legacy Clarity and
#' PurpleAir archive formats. For other names, a single distinct `Daily` or
#' `Hourly` token is enough. Directory names are ignored, and matching is
#' case-sensitive.
#'
#' @param path Character vector of archive filenames or paths.
#' @return A character vector in the same order as `path`. Values are
#'   `"Daily"`, `"Hourly"`, or `NA_character_` when the filename is missing
#'   or has no recognizable frequency.
#' @keywords internal
archive_file_frequency <- function(path) {
  filenames <- basename(path)
  # Older exports place the frequency before the ID. Current PurpleAir exports
  # can add a suffix after the frequency, while Clarity exports end with it.
  legacy_prefix <- "^(?:(?:[0-9]{8}-[0-9]{8}_)?(?:PA|PurpleAir)|CN|CL|Clarity)_(Daily|Hourly)_"
  purpleair_field <- "^[0-9]{8}-[0-9]{8}_(?:PA|PurpleAir)_[0-9]{4,6}-[^_]*_[^_]*_(Daily|Hourly)(?=[_.-])"
  export_suffix <- "_(Daily|Hourly)(?:_PM25-atm-alt-T-H)?\\.csv$"
  frequency <- dplyr::coalesce(
    stringr::str_match(filenames, legacy_prefix)[, 2L],
    stringr::str_match(filenames, purpleair_field)[, 2L],
    stringr::str_match(filenames, export_suffix)[, 2L]
  )

  # Other archive names can supply a single unambiguous frequency token.
  unmatched <- is.na(frequency)
  tokens <- stringr::str_extract_all(filenames[unmatched], "(?<![[:alnum:]])(?:Daily|Hourly)(?![[:alnum:]])")
  frequency[unmatched] <- vapply(tokens, function(matches) {
    matches <- unique(matches)
    if (length(matches) == 1L) matches else NA_character_
  }, character(1))
  frequency
}

#' Identify and read PurpleAir archive files
#'
#' These helpers recognize four- to six-digit PurpleAir sensor IDs. Numeric
#' integer IDs are written as digits. For archive filenames, the ID is read
#' from the standard PurpleAir filename or extracted from the legacy filename.
#'
#' @param ids Vector of sensor IDs, typically character or numeric.
#' @param path One or more archive filenames or paths.
#' @param folder Directory to scan for `.csv` files.
#' @param files Table with `Filename` and `DeviceID` as returned by
#'   `purpleair_archive_files()`.
#' @return `normalize_purpleair_sensor_ids()` and `purpleair_id_from_filename()`
#'   return character vectors with `NA` for invalid IDs.
#'   `purpleair_archive_files()` returns a tibble of paths and valid IDs.
#'   `read_purpleair_archive_data()` returns a list named by sensor ID. CSVs with
#'   `time_stamp` are read into tibbles with `startOfPeriod` and `datasourceId`
#'   added. CSVs without that column are skipped.
#' @seealso [load_purple_air_data_from_archive()]
#' @keywords internal
normalize_purpleair_sensor_ids <- function(ids) {
  if (is.numeric(ids)) {
    # Workbook cells can be numeric, including indexes R would print in scientific notation.
    whole <- is.finite(ids) & ids == trunc(ids)
    ids <- ifelse(whole, sprintf("%.0f", ids), NA_character_)
  }
  ids <- as.character(ids)
  ids[!grepl("\\A[0-9]{4,6}\\z", ids, perl = TRUE)] <- NA_character_
  ids
}

#' @rdname normalize_purpleair_sensor_ids
purpleair_id_from_filename <- function(path) {
  filenames <- basename(as.character(path))
  # Read the ID token in the standard filename before looking elsewhere in legacy names.
  prefix <- "^(?:[0-9]{8}-[0-9]{8}_)?(?:PA|PurpleAir)_(?:(?:Daily|Hourly)_)?"
  ids <- stringr::str_match(filenames, paste0(prefix, "([^_-]*)-"))[, 2L]
  legacy <- is.na(ids)
  ids[legacy] <- stringr::str_extract(filenames[legacy], "(?<=_)[0-9]+(?=-)")
  normalize_purpleair_sensor_ids(ids)
}

#' @rdname normalize_purpleair_sensor_ids
purpleair_archive_files <- function(folder) {
  filenames <- list.files(folder, pattern = "\\.csv$", full.names = TRUE)
  tibble::tibble(Filename = filenames, DeviceID = purpleair_id_from_filename(filenames)) %>%
    dplyr::filter(!is.na(DeviceID))
}

#' @rdname normalize_purpleair_sensor_ids
read_purpleair_archive_data <- function(files) {
  paths <- purrr::set_names(files$Filename, files$DeviceID)
  data <- purrr::map(paths, function(path) {
    readings <- utils::read.csv(path)
    if (!"time_stamp" %in% names(readings)) return(NULL)
    tibble::as_tibble(readings)
  }) %>% purrr::compact()
  purrr::imap(data, ~ dplyr::mutate(.x, startOfPeriod = time_stamp, datasourceId = .y))
}

# Example for package development
# data <- load_purple_air_data_from_archive(as.Date("2025-01-01"))
# daily_data <- data$Daily
# hourly_data <- data$Hourly

#' Load PurpleAir Data from Archive
#'
#' Loads previously saved PurpleAir sensor data from CSV archive files.
#' Processes both daily and hourly data for the specified month.
#'
#' @param startDateOfMonth Date used to select the target month. Defaults to today.
#' @param root_folder Character. Root of the CSV archives, defaulting to `UPLOAD_ROOT_FOLDER`.
#'
#' @return List containing Daily and Hourly data frames with corresponding file labels
#'
#' @details
#' Loads daily and hourly CSVs with a four- to six-digit sensor index in the
#' filename and a `time_stamp` column. The filename also determines the frequency.
#' The returned lists are named by sensor index.
#'
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @keywords internal
load_purple_air_data_from_archive <- function(startDateOfMonth = Sys.Date(),
                                              root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")) {
  # Calculate date range for the specified month
  sensorType <- "PurpleAir"
  startDate <- lubridate::floor_date(checked_workflow_date(startDateOfMonth, "startDateOfMonth"), "month")
  endDate <- (startDate + lubridate::period(month = 1)) - 1L

  # Build folder path for archived CSV files
  folderName <- file.path(
    root_folder,
    "CSV", as.character(sensorType),
    paste(sensorType, startDate, endDate, sep = ".")
  )

  files <- purpleair_archive_files(folderName) %>%
    dplyr::mutate(Frequency = archive_file_frequency(Filename))
  dailyFiles <- dplyr::filter(files, Frequency == "Daily")
  hourlyFiles <- dplyr::filter(files, Frequency == "Hourly")

  list(
    Daily = read_purpleair_archive_data(dailyFiles),
    DailyLabel = dplyr::select(dailyFiles, Filename),
    Hourly = read_purpleair_archive_data(hourlyFiles),
    HourlyLabel = dplyr::select(hourlyFiles, Filename)
  )
}

# Example for package development
# data <- load_clarity_data_from_archive(as.Date("2025-01-01"))
# daily_data <- data$Daily
# hourly_data <- data$Hourly

#' Load Clarity Data from Archive
#'
#' Loads previously saved Clarity sensor data from CSV archive files.
#' Processes both daily and hourly data for the specified month.
#'
#' @param startDateOfMonth Date used to select the target month. Defaults to today.
#' @param root_folder Character. Root of the CSV archives, defaulting to `UPLOAD_ROOT_FOLDER`.
#'
#' @return List containing Daily and Hourly data frames with corresponding file labels
#'
#' @details
#' Searches for CSV files in the Clarity archive folder and loads data
#' that contains valid `datasourceId` columns. The filename determines the frequency.
#' Header-only files with a recognized
#' Clarity sensor filename retain their headers under the ID in the filename.
#' File labels include archives without usable readings.
#'
#' @concept role:helper
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @keywords internal
load_clarity_data_from_archive <- function(startDateOfMonth = Sys.Date(),
                                           root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")) {
  # Calculate date range for the specified month
  sensorType <- "Clarity"
  startDate <- lubridate::floor_date(checked_workflow_date(startDateOfMonth, "startDateOfMonth"), "month")
  endDate <- (startDate + lubridate::period(month = 1)) - 1L

  # Build folder path for archived CSV files
  folderName <- file.path(
    root_folder,
    "CSV", as.character(sensorType),
    paste(sensorType, startDate, endDate, sep = ".")
  )

  # Get list of CSV files in the archive folder
  fileNames <- list.files(path = folderName, pattern = "\\.csv$", full.names = TRUE)
  files <- tibble::tibble(Filename = fileNames, Frequency = archive_file_frequency(fileNames))

  dailyFiles <- dplyr::filter(files, Frequency == "Daily")
  hourlyFiles <- dplyr::filter(files, Frequency == "Hourly")

  read_archives <- function(paths) {
    tables <- lapply(paths, utils::read.csv)
    ids <- purrr::map2_chr(tables, paths, function(table, path) {
      if (nrow(table) == 0L) {
        # Recover the ID from current and legacy sensor filenames for header checks.
        prefix <- "^(?:[0-9]{8}-[0-9]{8}_CN_|CL_(?:Daily|Hourly)_)"
        return(stringr::str_match(basename(path), paste0(prefix, "([^_-]+)-"))[1L, 2L])
      }
      if (!"datasourceId" %in% names(table)) return(NA_character_)
      as.character(table$datasourceId[[1L]])
    })
    identified <- !is.na(ids) & nzchar(ids)
    tables <- stats::setNames(lapply(tables[identified], tibble::as_tibble), ids[identified])
    empty <- vapply(tables, nrow, integer(1)) == 0L
    tables[!empty | !names(tables) %in% names(tables)[!empty]]
  }

  return(list(
    Daily = read_archives(dailyFiles$Filename),
    DailyLabel = dplyr::select(dailyFiles, Filename),
    Hourly = read_archives(hourlyFiles$Filename),
    HourlyLabel = dplyr::select(hourlyFiles, Filename)
  ))
}

# Need update from above function for Qualtrics! Refactor it!
# Finish testing: 03 November 2024

# Update - 11/Sep/2025
# - Temp. fix read_monitor_info_from_monitor_tracking() - columns range from A -> K instead of J.
# - Need to update through parameter.

# Update: 23 Oct 2025
# - Added comprehensive roxygen2 documentation
# - Added namespace prefixes for all non-base functions
# - Cleaned up rouge comments and code structure
# - Added concept tags for consistency
# - Added helpful inline comments to explain code chunks
# - Created get_reference_site_shortcodes() function for dynamic co-located site identification
# - Replaced hardcoded reference short codes with dynamic lookup from Excel file
