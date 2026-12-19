#' Create monthly QA survey in Qualtrics from a QSF template
#'
#' Creates a new monthly Quality Assurance survey in Qualtrics using a stored
#' QSF template, activates and publishes the survey, and records its completed
#' creation in the monthly log. This is a high-level workflow intended to be called by
#' scheduled package tasks; it does not perform interactive package-level
#' dependency loading.
#'
#' @details
#' **Run:**
#' 1. **Validation**: Checks required API and template identifiers are provided
#' 2. **Log check**: Verifies whether a survey for the target month already
#'    exists in the monthly log to avoid duplicate creation
#'    and requires at least one successful `UpdateMonthlyTemplate` entry in
#'    that calendar month before a new import.
#' 3. **Survey import**: Imports the QSF template and saves the new survey ID
#'    in a per-month pending file under `CSV/Exports`. A retry reuses that ID.
#' 4. **Activation and publication**: Activates the survey and confirms publication
#' 5. **Logging**: Records `CreateSurvey` after publication and removes the pending file
#'
#' **Notes:** This function assumes helper functions such as
#' `get_monthly_log()`, `check_exist_in_log()`, `get_survey_qsf()`,
#' `create_survey_qsf()`, `write_to_monthly_log()`, `set_qualtrics_survey_active()`,
#' and `publish_survey()` are available in the package.
#'
#' @param qualtrics_api_key Character. Qualtrics API key. Defaults to
#'   `Sys.getenv("QUALTRICS_API_KEY")`.
#' @param template_id Character. Qualtrics QSF template id. Defaults to
#'   `Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID")`.
#' @param directory_id Character. Compatibility argument. Configure the
#'   directory in `qualtrics_send_monthly_survey()`.
#' @param library_id Character. Compatibility argument. Configure the
#'   message library in `qualtrics_send_monthly_survey()`.
#' @param message_id Character. Compatibility argument. Configure the
#'   message in `qualtrics_send_monthly_survey()`.
#' @param current_date Date. Reference date to derive the target month. Defaults
#'   to `Sys.Date()`.
#' @param upload_root_folder Root folder for the monthly and template-update logs.
#'   Defaults to `UPLOAD_ROOT_FOLDER`.
#'
#' @return Invisibly returns the survey ID (character) after publication.
#' Returns NULL invisibly if the target month already has a `CreateSurvey` entry.
#'
#' @section Error handling:
#' The function stops with a clear error message if required parameters such as
#' `qualtrics_api_key` or `template_id` are missing or empty, or if a new import
#' lacks a successful template update for the target month. It also assumes
#' that the helper functions mentioned above handle their own API errors and
#' raise informative errors on failure.
#'
#' @examples
#' \dontrun{
#' # Configure QUALTRICS_API_KEY and QUALTRICS_MONTHLY_TEMPLATE_ID first.
#' qualtrics_create_monthly_survey()
#' }
#'
#' @seealso
#' \code{\link{get_survey_qsf}}, \code{\link{create_survey_qsf}}, \code{\link{publish_survey}}
#'
#' @export
#' @concept role:qualtrics_monthly
#' @concept removedDependencies:true
#' @concept removedRawFunctionCalls:true
#' @concept removedSensitiveInfo:true
#' @concept cleanupParameters:true
#' @concept cleanupComments:true
#' @concept cleanupDependenciesNamespace:true
#' @concept addRoxygenComments:true
#' @concept addCheckSetupFolder:true
qualtrics_create_monthly_survey <- function(
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  template_id = Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID"),
  directory_id = Sys.getenv("QUALTRICS_DIRECTORY_ID"),
  library_id = Sys.getenv("QUALTRICS_LIBRARY_ID"),
  message_id = Sys.getenv("QUALTRICS_MESSAGE_ID"),
  current_date = Sys.Date(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
) {
  # Validate required parameters
  if (is.null(qualtrics_api_key) || identical(qualtrics_api_key, "") || is.na(qualtrics_api_key)) {
    stop("`qualtrics_api_key` is required and was not provided. Set QUALTRICS_API_KEY or pass the value to the function.")
  }
  if (is.null(template_id) || identical(template_id, "") || is.na(template_id)) {
    stop("`template_id` is required and was not provided. Set QUALTRICS_MONTHLY_TEMPLATE_ID or pass the value to the function.")
  }

  # Derive start of the current month
  start_of_current_month <- lubridate::floor_date(as.Date(current_date), unit = "month")

  # Check existing monthly log to avoid duplicate creation
  logfile <- get_monthly_log(root_folder = upload_root_folder)
  if (check_exist_in_log(logfile, start_of_current_month, "CreateSurvey")) {
    return(invisible(NULL))
  }

  exports <- file.path(upload_root_folder, "CSV", "Exports")
  pending_survey_path <- file.path(
    exports,
    paste0("QualtricsMonthlySurveyPending_", start_of_current_month, ".txt")
  )
  if (file.exists(pending_survey_path)) {
    newSurveyId <- readLines(pending_survey_path, warn = FALSE)
    if (length(newSurveyId) != 1L || !nzchar(trimws(newSurveyId))) {
      stop("Missing or invalid pending survey ID in ", pending_survey_path, ".", call. = FALSE)
    }
  } else {
    update_log_path <- file.path(exports, "QualtricsUpdateLog.csv")
    target_month <- format(start_of_current_month, "%Y-%m")
    if (!file.exists(update_log_path)) {
      stop("Cannot create the monthly survey for ", target_month, ". Template update log missing at ",
        update_log_path, ". Set up the upload folder and run the monthly template update.",
        call. = FALSE
      )
    }
    update_log <- get_update_log(root_folder = upload_root_folder)
    update_dates <- update_log[["OriginDate"]][update_log[["Action"]] %in% "UpdateMonthlyTemplate"]
    update_months <- lubridate::floor_date(as.Date(as.character(update_dates), format = "%Y-%m-%d"), unit = "month")
    if (!start_of_current_month %in% update_months) {
      stop("Cannot create the monthly survey for ", target_month, ". No successful UpdateMonthlyTemplate entry in ",
        update_log_path, " for that month. Run the monthly template update and retry.",
        call. = FALSE
      )
    }

    qsf_name <- paste0("Monthly Community Sensor Data Quality Assurance survey - Month of ", start_of_current_month)
    qsfData <- get_survey_qsf(qualtrics_api_key, template_id, qsf_name)
    newSurveyId <- create_survey_qsf(qualtrics_api_key, qsfData)
    writeLines(newSurveyId, pending_survey_path)
  }

  set_qualtrics_survey_active(qualtrics_api_key, newSurveyId)
  publication <- publish_survey(qualtrics_api_key, newSurveyId)
  metadata <- publication[["result"]][["metadata"]]
  if (!isTRUE(metadata[["published"]]) || !identical(metadata[["surveyID"]], newSurveyId)) {
    stop("Qualtrics did not confirm publication of monthly survey ", newSurveyId, ".", call. = FALSE)
  }

  write_to_monthly_log(start_of_current_month, "CreateSurvey", newSurveyId, root_folder = upload_root_folder)
  file.remove(pending_survey_path)

  invisible(newSurveyId)
}

# Finish testing: 17 Mar 2025
