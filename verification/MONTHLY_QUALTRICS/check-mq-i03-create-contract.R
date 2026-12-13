# Historical probe for the pre-fix request at f5980bc.
# Run with Rscript --vanilla and an isolated copy of that package revision.
source_path <- commandArgs(trailingOnly = TRUE)
stopifnot(length(source_path) == 1L, dir.exists(source_path))
Sys.unsetenv(c("QUALTRICS_API_KEY", "QUALTRICS_MONTHLY_TEMPLATE_ID", "UPLOAD_ROOT_FOLDER", "RECORDS_ROOT_FOLDER"))
pkgload::load_all(source_path, quiet = TRUE)

check_create_contract <- function() {
  scratch <- withr::local_tempdir("monthly-create-contract-")
  selected_root <- file.path(scratch, "selected")
  decoy_root <- file.path(scratch, "decoy")
  withr::local_envvar(c(UPLOAD_ROOT_FOLDER = decoy_root))
  monthly_log <- file.path(c(selected_root, decoy_root), "CSV", "Exports", "QualtricsMonthlyLog.csv")
  for (directory in dirname(monthly_log)) dir.create(directory, recursive = TRUE)
  writeLines(c("OriginDate,Action,SaveData", "2026-04-01,CreateSurvey,SV_MQApril202600"),
             monthly_log[[1L]])
  writeLines(c("OriginDate,Action,SaveData", "2026-05-01,CreateSurvey,SV_MQDecoy202600"),
             monthly_log[[2L]])
  original_logs <- tools::md5sum(monthly_log)

  template_id <- "SV_MQTemplate2026"
  template_owner <- "UR_MQTemplate2026"
  qsf <- list(
    SurveyEntry = list(
      SurveyID = template_id, SurveyName = "QA template", SurveyDescription = NULL,
      SurveyOwnerID = template_owner, SurveyBrandID = "example", DivisionID = NULL,
      SurveyLanguage = "EN", SurveyActiveResponseSet = "RS_MQTemplate2026",
      SurveyStatus = "Inactive", SurveyStartDate = NULL, SurveyExpirationDate = NULL,
      SurveyCreationDate = "2026-04-01T00:00:00Z", CreatorID = template_owner,
      LastModified = "2026-04-01T00:00:00Z", LastAccessed = NULL, LastActivated = NULL, Deleted = NULL
    ),
    SurveyElements = list(list(
      SurveyID = template_id, Element = "SQ", PrimaryAttribute = "QID1",
      Payload = list(QuestionID = "QID1", QuestionText = "Confirm monitor status")
    ))
  )

  api <- "https://usf.az1.qualtrics.com/API/v3/survey-definitions"
  get_template <- paste("GET", paste0(api, "/", template_id, "?format=qsf"))
  create_survey <- paste("POST", api)
  required_fields <- c("SurveyName", "Language", "ProjectCategory")
  dummy_token <- "monthly-mock-token"
  calls <- character()
  submitted <- NULL
  httr2::local_mocked_responses(function(req) {
    url <- as.character(req$url)
    call <- paste(req$method, url)
    stopifnot(identical(req$headers[["X-API-TOKEN"]], dummy_token))
    calls <<- c(calls, call)
    if (identical(call, get_template)) {
      status <- 200L
      reply <- list(result = qsf, meta = list(httpStatus = "200 - OK",
                   requestId = "00000000-0000-4000-8000-000000000001"))
    } else if (identical(call, create_survey)) {
      wire <- capture.output(httr2::req_dry_run(req, pretty_json = FALSE))
      stopifnot(any(grepl("^Content-Type: application/json", wire, ignore.case = TRUE)))
      submitted <<- jsonlite::fromJSON(grep("^\\{", wire, value = TRUE), simplifyVector = FALSE)
      missing_fields <- setdiff(required_fields, names(submitted))
      stopifnot(length(missing_fields) > 0L)
      status <- 400L
      reply <- list(meta = list(httpStatus = "400 - Bad Request",
                   requestId = "00000000-0000-4000-8000-000000000002",
                   error = list(errorCode = "SYNTHETIC_CREATE_SCHEMA",
                                errorMessage = paste("Missing fields:", paste(missing_fields, collapse = ", ")))))
    } else {
      stop("Unexpected request in the offline MQ-I03 probe: ", call)
    }
    httr2::response(status_code = status, url = url, headers = list("Content-Type" = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(reply, auto_unbox = TRUE))))
  })

  error <- tryCatch(
    qualtrics_create_monthly_survey(
      qualtrics_api_key = dummy_token, template_id = template_id,
      current_date = as.Date("2026-05-18"), upload_root_folder = selected_root
    ),
    httr2_http_400 = identity
  )

  stopifnot(
    inherits(error, "httr2_http_400"),
    identical(calls, c(get_template, create_survey)),
    identical(names(submitted), c("SurveyEntry", "SurveyElements")),
    identical(setdiff(required_fields, names(submitted)), required_fields),
    identical(submitted$SurveyEntry$SurveyName,
              "Monthly Community Sensor Data Quality Assurance survey - Month of 2026-05-01"),
    identical(submitted$SurveyElements, qsf$SurveyElements),
    identical(tools::md5sum(monthly_log), original_logs)
  )

  cat("Replay calls:\n", paste(calls, collapse = "\n"), "\n", sep = "")
  cat("Submitted top-level fields:", paste(names(submitted), collapse = ", "), "\n")
  cat("Missing documented create fields:", paste(required_fields, collapse = ", "), "\n")
  cat("Nested survey name:", submitted$SurveyEntry$SurveyName, "\n")
  cat("Real httr2 condition from simulated rejection:", conditionMessage(error), "\n")
  cat("Both monthly logs retained their original hashes. Activation and publication were not requested.\n")
}

check_create_contract()
