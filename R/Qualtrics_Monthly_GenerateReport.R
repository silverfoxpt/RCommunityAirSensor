#' Concentrate monthly Qualtrics responses into structured lists
#'
#' Collects and merges monthly Qualtrics question descriptions, responses,
#' personnel and monitor information into a single named list for downstream
#' reporting. It reads saved inputs from the upload folder.
#'
#' @param upload_root_folder Character. Root folder for uploads/exports. Defaults
#'   to the environment variable `UPLOAD_ROOT_FOLDER` if set.
#' @param current_date Date used to select the reporting month. Defaults to today.
#' @return A named list with elements: `PersonnelInfo`, `Responsed`,
#'   `Unresponsed`, `QuestionDesc`, `RawResponses`, `Monitors`,
#'   `QuestionOtherInfo`, `UnresolvedMonitor`, `UnresolvedNotes`, and
#'   `UnresolvedUpdates` (explicit follow-up decisions keyed by issue), or `NULL`
#'   when the current month has no saved response or the report was already sent.
#' @details
#' Uses the latest response and question-description filenames in the monthly
#' log and the workbook snapshot for the selected month. The analyst roster
#' and unresolved-monitor list come from the current import CSVs.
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
qualtrics_concentrate_monthly_data_from_responses <- function(
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  current_date = Sys.Date()
) {
  current_date <- checked_workflow_date(current_date)
  start_of_current_month <- lubridate::floor_date(current_date, unit = "month")
  historical <- start_of_current_month < lubridate::floor_date(Sys.Date(), unit = "month")
  files <- get_qualtrics_report_files(get_monthly_log(upload_root_folder), start_of_current_month,
                                      historical, "Monthly", upload_root_folder)
  if (is.null(files)) {
    return(NULL)
  }
  dataFileName <- files[["RetrieveResponse"]]
  descriptionFileName <- files[["RetrieveQuestionDesc"]]

  monitors <- get_monitor_sites(date = current_date, root_folder = upload_root_folder)
  unresponsedPersonel <- get_unresponsed_analyst_list(dataFileName, root_folder = upload_root_folder)
  responsedPersonel <- get_responsed_analyst_list(dataFileName, root_folder = upload_root_folder)

  # add info to personnelInfo
  personnelInfo <- get_monthly_analysts(upload_root_folder) %>%
    dplyr::mutate(Submitted = dplyr::if_else(Email %in% responsedPersonel$Email, "Yes", "No"))

  # read question descriptions and responses via helper functions
  questionDesc <- get_monthly_question_descriptions(descriptionFileName, root_folder = upload_root_folder)
  responses <- get_monthly_responses_list(dataFileName, root_folder = upload_root_folder)

  get_answer_based_on_deviceID_and_main_questionTag <- function(deviceID, questionMainTag) {
    filteredSingleQuestionTag <- questionDesc %>%
      dplyr::filter(DeviceID == deviceID & grepl(questionMainTag, qname)) %>%
      dplyr::pull(qname)

    if (rlang::is_empty(filteredSingleQuestionTag) || length(filteredSingleQuestionTag) <= 0) {
      return(NA_character_)
    }

    answerBaseOnTag <- responses %>%
      dplyr::pull(!!filteredSingleQuestionTag)
    return(answerBaseOnTag)
  }

  questionInfo <- get_monthly_question_info(root_folder = upload_root_folder)
  questionTags <- questionInfo$QuestionTag

  monitors <- monitors %>%
    dplyr::rowwise() %>%
    purrr::reduce(questionTags, function(df, question_tag) {
      df %>%
        dplyr::mutate(!!question_tag := get_answer_based_on_deviceID_and_main_questionTag(DeviceID, question_tag))
    }, .init = .) %>%
    dplyr::ungroup()

  newDesc <- get_monthly_question_descriptions(descriptionFileName, splitLikeUnresponsed = TRUE,
                                             root_folder = upload_root_folder)

  get_answer_for_unresolved_monitor <- function(myId, myReason, myDate, qTag) {
    filteredSingleQuestionTag <- newDesc %>%
      dplyr::filter(grepl(qTag, qname)) %>%
      dplyr::filter(DeviceID == myId & Reason == myReason & ErrorDate == myDate) %>%
      dplyr::pull(qname)

    if (length(filteredSingleQuestionTag) != 1L || !filteredSingleQuestionTag %in% names(responses)) {
      return(NA_character_)
    }

    answerBaseOnTag <- responses %>% dplyr::pull(!!filteredSingleQuestionTag)
    return(answerBaseOnTag)
  }

  follow_up <- get_unresolved_monitor_log(root_folder = upload_root_folder) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(resolution_answer = get_answer_for_unresolved_monitor(DeviceID, Reason, OriginDate, "Unresolve_")) %>%
    dplyr::ungroup()

  unresolved_updates <- follow_up %>%
    dplyr::filter(resolution_answer %in% c("Yes", "No")) %>%
    dplyr::distinct(OriginDate, DeviceID, Reason, Resolved = resolution_answer)

  unresolved <- follow_up %>%
    dplyr::filter(Resolved == "No" | resolution_answer %in% c("Yes", "No")) %>%
    dplyr::mutate(Resolved = dplyr::if_else(resolution_answer %in% c("Yes", "No"), resolution_answer, Resolved)) %>%
    dplyr::select(-resolution_answer)

  unresolvedNotes <- unresolved %>%
    dplyr::rowwise() %>%
    dplyr::mutate(Notes = get_answer_for_unresolved_monitor(DeviceID, Reason, OriginDate, "UnresolveNotes_")) %>%
    dplyr::ungroup()

  return(list(
    PersonnelInfo = personnelInfo,
    Responsed = responsedPersonel,
    Unresponsed = unresponsedPersonel,
    QuestionDesc = questionDesc,
    RawResponses = responses,
    Monitors = monitors,
    QuestionOtherInfo = questionInfo,
    UnresolvedMonitor = unresolved,
    UnresolvedNotes = unresolvedNotes,
    UnresolvedUpdates = unresolved_updates
  ))
}

#' Qualtrics monthly — generate and send PDF report
#'
#' Generates a monthly Qualtrics Data QA PDF from saved responses. Optionally
#' emails the report to the Maintainer and Admin roles in the personnel roster.
#'
#' @details
#' The PDF is written to `CSV/Qualtrics/Monthly/Reports/DataQAReport - YYYY-MM-01.pdf`
#' under the upload folder. A current-month run also updates
#' `CSV/Imports/UnresolvedMonitor.csv`. A historical run reads the tracker for
#' report context. A `SendReport` entry is written only after SMTP2GO confirms
#' acceptance.
#'
#' **File structure:**
#' \preformatted{
#' [upload_root_folder]/CSV/Qualtrics/Monthly/Reports/
#' }
#'
#' @param upload_root_folder Character. Root folder used for saving the PDF and imports.
#'   Defaults to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.
#' @param rmd_template Path to the R Markdown template. Defaults to the matching
#'   file in `REPORT_TEMPLATE_FOLDER` if configured and present, or the bundled
#'   monthly Qualtrics template otherwise.
#' @param smtp_api Character. API key for SMTP provider. Defaults to
#'   `Sys.getenv("SMTP_API")`.
#' @param smtp_sender Character. Sender email address. Defaults to
#'   `Sys.getenv("SMTP_SENDER")` or a redacted placeholder if unset.
#' @param send_email Logical. Whether to send the email. Defaults to
#'   `FALSE`.
#' @param current_date Date used to select the reporting month. Defaults to today.
#'   Earlier months require saved response and question files and a monitor
#'   snapshot for the selected month.
#' @return Invisibly returns `NULL`. The function writes the report and, when
#'   requested, sends it and records delivery acceptance.
#' @section Error handling:
#' The function stops with clear messages if required data is missing, if the
#' RMarkdown render fails, or if email sending fails (helper email functions
#' are expected to signal errors).
#' @examples
#' \dontrun{
#' qualtrics_generate_monthly_report()
#' }
#' @seealso
#' \code{\link{qualtrics_concentrate_monthly_data_from_responses}}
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
qualtrics_generate_monthly_report <- function(
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  rmd_template = default_report_template("Qualtrics_Monthly_SurveyReportTemplate.Rmd"),
  smtp_api = Sys.getenv("SMTP_API"),
  smtp_sender = Sys.getenv("SMTP_SENDER"),
  send_email = FALSE,
  current_date = Sys.Date()
) {
  current_date <- checked_workflow_date(current_date)
  start_of_current_month <- lubridate::floor_date(current_date, unit = "month")

  # normalize sender fallback
  if (is.null(smtp_sender) || smtp_sender == "") smtp_sender <- "<REDACTED_EMAIL>"

  # collect consolidated data
  data <- qualtrics_concentrate_monthly_data_from_responses(upload_root_folder = upload_root_folder,
                                                           current_date = current_date)
  if (is.null(data)) {
    return(invisible(NULL))
  }

  # render PDF report
  pdfFilePath <- file.path(upload_root_folder, "CSV", "Qualtrics", "Monthly", "Reports",
                           paste0("DataQAReport - ", start_of_current_month, ".pdf"))
  dir.create(dirname(pdfFilePath), recursive = TRUE, showWarnings = FALSE)
  render_report_template(
    rmd_template,
    params = list(
      title = "Qualtrics Monthly Air Sensor Data Check Report",
      subtitle = paste0("Month of ", lubridate::month(start_of_current_month), " - ", lubridate::year(start_of_current_month),
                        " / Recorded on ", data$RawResponses %>% dplyr::pull(EndDate)),
      myData = data
    ),
    output_file = pdfFilePath
  )

  if (start_of_current_month == lubridate::floor_date(Sys.Date(), unit = "month")) {
    original_tracker <- get_unresolved_monitor_log(root_folder = upload_root_folder)
    tracker <- dplyr::rows_update(
      original_tracker, data$UnresolvedUpdates, by = c("OriginDate", "DeviceID", "Reason"), unmatched = "ignore"
    )
    updated_tracker <- concentrate_unresolved_monitor_qualtrics(data, tracker, current_date = current_date)
    if (!identical(updated_tracker, original_tracker)) {
      tracker_path <- file.path(upload_root_folder, "CSV", "Imports", "UnresolvedMonitor.csv")
      staged_tracker <- tempfile(".unresolved-monitor-", tmpdir = dirname(tracker_path))
      on.exit(unlink(staged_tracker), add = TRUE)
      utils::write.csv(updated_tracker, staged_tracker, row.names = FALSE)
      if (!identical(get_unresolved_monitor_log(root_folder = upload_root_folder), original_tracker)) {
        stop("The unresolved monitor tracker changed during this run. Rerun the report to apply updates.",
             call. = FALSE)
      }
      if (!file.rename(staged_tracker, tracker_path)) {
        stop("Could not replace the unresolved monitor tracker: ", tracker_path, call. = FALSE)
      }
    }
  }

  # Send email to Maintainer and Admin
  if (send_email) {
    personnelInfo <- get_main_personnel_list(role = c("Maintainer", "Admin"), root_folder = upload_root_folder)
    submission <- send_email_smtp2go_attachment(
      api_key = smtp_api,
      sender = smtp_sender,
      recipient = personnelInfo %>% dplyr::pull("Email"),
      subject = paste0("RWeather - Data Quality Assurance Report - ", start_of_current_month),
      text_body = "Please review the report for this month Data Quality Assurance process.\nSent by automation system.",
      attachment_path = c(pdfFilePath)
    )
    require_smtp2go_acceptance(submission)
    write_to_monthly_log(
      start_of_current_month,
      "SendReport",
      basename(pdfFilePath),
      root_folder = upload_root_folder
    )
  }

  return(invisible(NULL))
}
