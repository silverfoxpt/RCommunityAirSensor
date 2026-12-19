 #' Create Weekly Qualtrics Survey from Template
 #'
 #' Creates a new Qualtrics survey from a stored QSF template for the current week.
 #'
 #' @details
 #' **Run:**
 #' 1. Validate required parameters and API key
 #' 2. Determine the start date of the current week
 #' 3. Check the weekly log to avoid duplicate survey creation
 #' 4. Import the QSF template and save the survey ID, or resume a pending import
 #' 5. Activate the survey and confirm publication
 #' 6. Record creation in the weekly log and clear the pending ID
 #'
 #' @param current_date Date used to determine the start of the week. Defaults to `Sys.Date()`.
 #'   Future dates are rejected before making requests or writing files.
 #' @param qualtrics_api_key Character API key for Qualtrics. Defaults to Sys.getenv("QUALTRICS_API_KEY").
 #' @param template_id Character ID of the QSF template. Defaults to Sys.getenv("QUALTRICS_WEEKLY_TEMPLATE_ID").
 #' @param directory_id Character directory id for Qualtrics library. Defaults to Sys.getenv("QUALTRICS_DIRECTORY_ID").
 #' @param library_id Character library id for Qualtrics. Defaults to Sys.getenv("QUALTRICS_LIBRARY_ID").
 #' @param message_id Character message id used for mailing (optional). Defaults to Sys.getenv("QUALTRICS_MESSAGE_ID").
 #' @param upload_root_folder Root folder for the weekly log. Defaults to `UPLOAD_ROOT_FOLDER`.
 #'
 #' @return Invisibly returns the new survey_id (character) if created, or NULL if no action was taken.
 #'
 #' @section Error handling:
 #' The function stops with a clear message when required parameters or API key are missing. If the survey already exists for the target week,
 #' the function returns invisibly with NULL to avoid duplicate creation.
 #' If activation or publication fails, the imported survey ID is saved for a retry.
 #' The `CreateSurvey` entry is written after Qualtrics confirms publication of that ID.
 #'
 #' @examples
 #' \dontrun{
 #' qualtrics_create_weekly_survey()
 #' qualtrics_create_weekly_survey(current_date = as.Date("2025-01-20"))
 #' }
 #'
 #' @seealso
 #' \code{get_weekly_log}, \code{get_survey_qsf}, \code{create_survey_qsf}, \code{write_to_weekly_log}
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
 qualtrics_create_weekly_survey <- function(
   current_date = Sys.Date(),
   qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
   template_id = Sys.getenv("QUALTRICS_WEEKLY_TEMPLATE_ID"),
   directory_id = Sys.getenv("QUALTRICS_DIRECTORY_ID"),
   library_id = Sys.getenv("QUALTRICS_LIBRARY_ID"),
   message_id = Sys.getenv("QUALTRICS_MESSAGE_ID"),
   upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
 ) {
   current_date <- checked_workflow_date(current_date)
   # Validate required inputs
   if (is.null(qualtrics_api_key) || identical(qualtrics_api_key, "")) {
     stop("qualtrics_api_key is required. Set QUALTRICS_API_KEY or pass qualtrics_api_key.")
   }
   if (is.null(template_id) || identical(template_id, "")) {
     stop("template_id is required. Set QUALTRICS_WEEKLY_TEMPLATE_ID or pass template_id.")
   }

   # compute start of current week (uses lubridate)
   start_of_current_week <- lubridate::floor_date(current_date, unit = "week")

   # Retrieve weekly log and check for existing entry
   logfile <- get_weekly_log(root_folder = upload_root_folder)
   if (check_exist_in_log(logfile, start_of_current_week, "CreateSurvey")) {
     return(invisible(NULL))
   }

   pending_survey_path <- file.path(
     upload_root_folder, "CSV", "Exports",
     paste0("QualtricsWeeklySurveyPending_", start_of_current_week, ".txt")
   )
   if (file.exists(pending_survey_path)) {
     newSurveyId <- readLines(pending_survey_path, warn = FALSE)
     if (length(newSurveyId) != 1L || !nzchar(trimws(newSurveyId))) {
       stop("Missing or invalid pending survey ID in ", pending_survey_path, ".", call. = FALSE)
     }
   } else {
     qsf_name <- paste0("Weekly Community Sensor Health Check survey - Week of ", start_of_current_week)
     qsfData <- get_survey_qsf(qualtrics_api_key, template_id, qsf_name)
     newSurveyId <- create_survey_qsf(qualtrics_api_key, qsfData)
     writeLines(newSurveyId, pending_survey_path)
   }

   set_qualtrics_survey_active(qualtrics_api_key, newSurveyId)
   publication <- publish_survey(qualtrics_api_key, newSurveyId)
   metadata <- publication[["result"]][["metadata"]]
   if (!isTRUE(metadata[["published"]]) || !identical(metadata[["surveyID"]], newSurveyId)) {
     stop("Qualtrics did not confirm publication of weekly survey ", newSurveyId, ".", call. = FALSE)
   }

   write_to_weekly_log(start_of_current_week, "CreateSurvey", newSurveyId, root_folder = upload_root_folder)
   file.remove(pending_survey_path)

   invisible(newSurveyId)
 }
