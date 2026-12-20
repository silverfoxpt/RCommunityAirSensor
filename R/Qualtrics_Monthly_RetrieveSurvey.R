#' Retrieve monthly Qualtrics survey responses
#'
#' Monthly report generation uses a saved response table and a question
#' description file. The function fetches the Qualtrics export and saves
#' its question descriptions alongside the latest submission per recipient
#' email.
#'
#' @details
#' Retrieval requires a `SendSurvey` entry for the selected month. The
#' function selects submissions by `RecordedDate`, writes both CSVs to
#' `CSV/Qualtrics/Monthly/` under the upload root, and records their names in
#' the monthly log. A successful fetch replaces existing CSVs for that month.
#'
#' During package setup, [setup_helper()] saves `QUALTRICS_API_KEY` and
#' `QUALTRICS_BASE_URL`. Restart R after setup to load the saved settings.
#' Retrieval uses and preserves both settings.
#'
#' **Data processing details:**
#' - If multiple `RecipientEmail*` columns are present, extra columns are removed
#'   and the first `RecipientEmail` column is used.
#'
#' @param upload_root_folder Character. Root folder where CSV files will be saved.
#'   Defaults to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.
#' @param surveyId Character or NULL. If provided, this survey id will be used
#'   instead of looking it up from the monthly log. The selected month still
#'   requires a `SendSurvey` log entry.
#' @param current_date Date. Date used to determine the target month. Defaults
#'   to `Sys.Date()`.
#'
#' @return Invisibly returns a list with character paths `main` (responses)
#'   and `question_desc` (the question map), or `NULL` if the survey has
#'   yet to be sent.
#'
#' @section Error handling:
#' The function stops with a clear message if `upload_root_folder` or the
#' session's `QUALTRICS_API_KEY` is missing or empty. If the export returns no response
#' rows, it raises an error before writing either CSV or recording retrieval.
#'
#' @examples
#' \dontrun{
#' # After the analyst submits a response for the selected month.
#' files <- qualtrics_retrieve_monthly_response(current_date = as.Date("2026-06-01"))
#' files$main
#' }
#'
#' @seealso [qualtrics_send_monthly_survey()], [qualtrics_generate_monthly_report()]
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
qualtrics_retrieve_monthly_response <- function(
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  surveyId = NULL,
  current_date = Sys.Date()
) {
  current_date <- checked_workflow_date(current_date)
  # Basic validation
  if (is.null(upload_root_folder) || identical(upload_root_folder, "")) {
    stop("`upload_root_folder` must be provided or set via UPLOAD_ROOT_FOLDER env var")
  }
  if (!nzchar(Sys.getenv("QUALTRICS_API_KEY"))) {
    stop("Set QUALTRICS_API_KEY in the R session before retrieving monthly responses.", call. = FALSE)
  }

  start_of_current_month <- lubridate::floor_date(current_date, unit = "month")

  # Check logs and workflow state using package helpers
  logfile <- get_monthly_log(upload_root_folder)

  # If the survey hasn't been sent, nothing to retrieve
  if (check_not_exist_in_log(logfile, start_of_current_month, "SendSurvey")) {
    return(invisible(NULL))
  }

  # Get survey id from log when not provided
  if (is.null(surveyId)) {
    surveyId <- get_first_save_data_from_monthly_log(logfile, start_of_current_month, "CreateSurvey")
  }
  if (length(surveyId) != 1L || is.na(surveyId) || !nzchar(surveyId)) {
    stop("No survey ID found for the month starting ", start_of_current_month, call. = FALSE)
  }

  # Fetch survey responses
  mySurveyResponse <- qualtRics::fetch_survey(surveyID = surveyId, verbose = FALSE)
  if (NROW(mySurveyResponse) == 0L) {
    stop("Qualtrics returned no responses for monthly survey ", surveyId,
      " (month starting ", start_of_current_month, "). Check the export and retry.",
      call. = FALSE
    )
  }
  surveyQuestionDescription <- qualtRics::extract_colmap(mySurveyResponse)

  # Merge multiple RecipientEmail* columns if present
  recipientEmailColNames <- grep("^RecipientEmail", names(mySurveyResponse), value = TRUE)
  if (length(recipientEmailColNames) > 1) {
    mySurveyResponse <- mySurveyResponse %>%
      dplyr::select(-recipientEmailColNames[2:length(recipientEmailColNames)]) %>%
      dplyr::rename(RecipientEmail = !!rlang::sym(recipientEmailColNames[1]))
  }

  # Keep only the latest response for each RecipientEmail
  mySurveyResponse <- mySurveyResponse %>%
    dplyr::arrange(RecipientEmail, dplyr::desc(RecordedDate)) %>%
    dplyr::distinct(RecipientEmail, .keep_all = TRUE)

  # Prepare output paths
  mainFilename <- paste0("Qualtrics_Monthly_Response_monthOf_", start_of_current_month, ".csv")
  mainPath <- file.path(upload_root_folder, "CSV", "Qualtrics", "Monthly", mainFilename)
  dir.create(dirname(mainPath), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(mySurveyResponse, file = mainPath, row.names = FALSE)

  subFilename <- paste0("QuestionDescription_monthOf_", start_of_current_month, ".csv")
  subPath <- file.path(upload_root_folder, "CSV", "Qualtrics", "Monthly", subFilename)
  utils::write.csv(surveyQuestionDescription, file = subPath, row.names = FALSE)

  # Record actions in monthly log
  write_to_monthly_log(start_of_current_month, "RetrieveResponse", mainFilename, root_folder = upload_root_folder)
  write_to_monthly_log(start_of_current_month, "RetrieveQuestionDesc", subFilename, root_folder = upload_root_folder)

  invisible(list(main = mainPath, question_desc = subPath))
}
