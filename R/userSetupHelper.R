#' Read a trimmed value during interactive setup
#'
#' Repeats the prompt for a required value until the user enters nonblank text.
#'
#' @param prompt Text shown to the user.
#' @param allow_empty Logical. If TRUE, returns an empty string for blank input.
#' @param variable_name Character label kept for compatibility with callers.
#' @return One character string with surrounding whitespace removed.
#' @keywords internal
validate_input <- function(prompt, allow_empty = FALSE, variable_name = "") {
  repeat {
    cat(prompt)
    input <- readline()
    input <- trimws(input)

    if (!allow_empty && (is.null(input) || input == "")) {
      cat("Error: This field cannot be empty. Please try again.\n\n")
      next
    }

    if (allow_empty && (is.null(input) || input == "")) {
      return("")
    }

    return(input)
  }
}

#' Read a yes or no answer during interactive setup
#'
#' Accepts `y`, `yes`, `n`, or `no`, ignoring case and surrounding
#' whitespace. Other answers prompt again.
#'
#' @param prompt Text shown before the yes or no prompt.
#' @return `TRUE` for yes or `FALSE` for no.
#' @keywords internal
ask_yes_no <- function(prompt) {
  repeat {
    cat(paste0(prompt, " (y/n): "))
    response <- tolower(trimws(readline()))

    if (response %in% c("y", "yes")) {
      return(TRUE)
    } else if (response %in% c("n", "no")) {
      return(FALSE)
    } else {
      cat("Please enter 'y' for yes or 'n' for no.\n")
    }
  }
}

#' Save settings selected during interactive setup
#'
#' Preserves other lines in the environment file. Ask before replacing a
#' different value, and apply defaults only for keys absent from both the file
#' and the supplied values. A change to the file detected during setup raises
#' an error before replacement.
#'
#' @param env_file Path to the environment file.
#' @param values Named character vector of settings selected during setup,
#'   with values formatted for an R environment file.
#' @param defaults Named character vector of fallback settings.
#' @return Character vector of the keys accepted during this run.
#' @keywords internal
save_setup_environment <- function(env_file, values, defaults) {
  env_file <- normalizePath(env_file, mustWork = FALSE)
  has_original <- file.exists(env_file)
  original <- if (has_original) readLines(env_file, warn = FALSE) else character()
  updated <- original

  assignments <- grepl("^[[:blank:]]*[[:alnum:]_]+[[:blank:]]*=", original)
  keys <- rep("", length(original))
  keys[assignments] <- trimws(sub("=.*$", "", original[assignments]))
  normalize_key <- if (.Platform$OS.type == "windows") toupper else identity
  keys <- normalize_key(keys)
  defaults <- defaults[!normalize_key(names(defaults)) %in% c(keys, normalize_key(names(values)))]
  values <- c(values, defaults)

  accepted <- character()
  for (name in names(values)) {
    matches <- which(keys == normalize_key(name))
    line <- paste0(name, "=", values[[name]])
    if (length(matches) == 0L) {
      updated <- c(updated, line)
    } else {
      # R uses the last assignment when a name appears more than once.
      index <- matches[[length(matches)]]
      old_value <- trimws(sub("^[^=]*=", "", original[[index]]))
      if (!identical(old_value, values[[name]])) {
        if (!ask_yes_no(paste("Replace the existing", name, "setting with the new value?"))) next
        updated[[index]] <- line
      }
    }
    accepted <- c(accepted, name)
  }

  changed <- !identical(updated, original)
  if (changed) {
    staged <- tempfile(".setup-environment-", tmpdir = dirname(env_file))
    on.exit(unlink(staged), add = TRUE)
    mode <- if (has_original) file.info(env_file)$mode else "0600"
    if (!file.create(staged) || !Sys.chmod(staged, mode, use_umask = FALSE)) {
      stop("Could not prepare a temporary environment file.", call. = FALSE)
    }
    writeLines(updated, staged)
  }
  if (
    file.exists(env_file) != has_original ||
      (has_original && !identical(readLines(env_file, warn = FALSE), original))
  ) {
    stop("The environment file changed during setup. Restart setup to review the latest settings.",
      call. = FALSE
    )
  }
  if (changed && !file.rename(staged, env_file)) {
    stop("Could not replace the environment file.", call. = FALSE)
  }
  accepted
}

#' Configure a CoAirSensor project
#'
#' The setup helper collects project paths and service credentials in
#' interactive R. It saves the selected settings and offers to prepare the
#' project folders and tracking workbook.
#'
#' @details On a rerun, setup adds missing settings and asks before replacing
#'   an existing value. It preserves skipped settings and existing defaults.
#'   The folder and workbook prompts use the paths accepted during that run.
#'
#'   `RECORDS_ROOT_FOLDER` holds `CAMNMonitorTracking.xlsx`.
#'   `UPLOAD_ROOT_FOLDER` holds downloads, logs, survey files, and reports.
#'   Restart R to load the new settings, then populate the workbook before
#'   running a download or report.
#'
#'   After accepting `UPLOAD_ROOT_FOLDER`, setup asks whether to create
#'   `CSV/Analysis-Report` under it. Monthly analysis reports use a `YYYY-MM`
#'   subfolder and create their destination when needed.
#'
#'   Report templates are bundled with the package. To customize them, put your
#'   `.Rmd` files in a folder using the bundled filenames and select that folder
#'   during setup. Setup saves the folder as `REPORT_TEMPLATE_FOLDER`. Reports
#'   use the bundled file when the selected folder has no matching file. Choose
#'   the folder option and enter a blank path to return to the bundled defaults.
#'
#'   For SMTP, create a key with email sending enabled under **Sending > API Keys**
#'   in SMTP2GO and verify your sender domain or email under
#'   **Sending > Verified Senders**. Enter the key and sender address when prompted.
#'   See the SMTP2GO guides for
#'   [API keys](https://support.smtp2go.com/hc/en-gb/articles/20733554340249-API-Keys)
#'   and [verified senders](https://support.smtp2go.com/hc/en-gb/articles/9150216032537-Verified-Senders-Sender-Domain-vs-Single-Sender-Emails).
#'
#' @param testing Logical. If `TRUE`, saves settings to `.RTestEnviron` in
#'   the working directory for development. The default saves settings to
#'   `.Renviron` in the home directory.
#' @return NULL (invisible). Function is called for its side effects.
#' @seealso [setup_folder_and_file_structure()], [setup_excel_file()]
#' @export
#' @examples
#' \dontrun{
#' setup_helper()
#' setup_helper(testing = TRUE)  # For development only
#' }
setup_helper <- function(testing = FALSE) {
  cat("================================================================================\n")
  cat("           RCommunityAirSensor Package Setup Helper\n")
  cat("================================================================================\n\n")

  # Warning for testing mode
  if (testing) {
    cat("WARNING: TESTING MODE ENABLED \n")
    cat("This process will save all environment variables to .RTestEnviron instead\n")
    cat("of the normal .Renviron file. This should be used for package development ONLY!\n\n")
  }

  cat("Welcome to the setup process for the RCommunityAirSensor package.\n")
  cat("You can restart setup to review or add settings.\n")
  cat("Setup asks for confirmation before replacing an existing setting.\n\n")

  if (!ask_yes_no("Do you want to continue with the setup?")) {
    cat("Setup cancelled. You can restart this process anytime.\n")
    return(invisible(NULL))
  }

  cat("\n================================================================================\n")
  cat("                          Environment Variables Setup\n")
  cat("================================================================================\n\n")

  # Storage for environment variables
  env_vars <- character()
  defaults <- character()

  # === Standalone Environment Variables ===
  cat("--- API Keys and Service Configuration ---\n\n")

  # Purple Air API
  if (ask_yes_no("Are you using Purple Air sensors?")) {
    purple_api <- validate_input("Enter your Purple Air API key: ", allow_empty = FALSE)
    env_vars <- c(env_vars, PURPLEAPI = purple_api)
  }

  # Clarity API
  if (ask_yes_no("Are you using Clarity sensors?")) {
    clarity_api <- validate_input("Enter your Clarity API key: ", allow_empty = FALSE)
    env_vars <- c(env_vars, CLARITYAPI = clarity_api)
  }

  # Qualtrics Configuration
  if (ask_yes_no("Do you want to use Qualtrics for QA processing?")) {
    cat("\nQualtrics Configuration:\n")

    # Base URL
    cat("Default Qualtrics Base URL is 'usf.az1.qualtrics.com'\n")
    if (ask_yes_no("Do you want to use a different base URL?")) {
      base_url <- validate_input("Enter your Qualtrics base URL: ", allow_empty = FALSE)
      env_vars <- c(env_vars, QUALTRICS_BASE_URL = base_url)
    } else {
      defaults <- c(defaults, QUALTRICS_BASE_URL = "usf.az1.qualtrics.com")
    }

    # Required Qualtrics variables
    qualtrics_api <- validate_input("Enter your Qualtrics API key: ", allow_empty = FALSE)
    library_id <- validate_input("Enter your Qualtrics Library ID: ", allow_empty = FALSE)
    message_id <- validate_input("Enter your Qualtrics Message ID: ", allow_empty = FALSE)
    reminder_message_id <- validate_input("Enter your Qualtrics Reminder Message ID: ", allow_empty = FALSE)
    mailing_list_id <- validate_input("Enter your Qualtrics Mailing List ID: ", allow_empty = FALSE)
    directory_id <- validate_input("Enter your Qualtrics Directory ID: ", allow_empty = FALSE)

    env_vars <- c(env_vars,
      QUALTRICS_API_KEY = qualtrics_api,
      QUALTRICS_LIBRARY_ID = library_id,
      QUALTRICS_MESSAGE_ID = message_id,
      QUALTRICS_REMINDER_MESSAGE_ID = reminder_message_id,
      QUALTRICS_MAILINGLIST_ID = mailing_list_id,
      QUALTRICS_DIRECTORY_ID = directory_id
    )

    # Optional Qualtrics templates
    if (ask_yes_no("Do you want to use the Qualtrics Weekly QA Template?")) {
      weekly_template <- validate_input("Enter your Qualtrics Weekly Template ID: ", allow_empty = FALSE)
      env_vars <- c(env_vars, QUALTRICS_WEEKLY_TEMPLATE_ID = weekly_template)
    }

    if (ask_yes_no("Do you want to use the Qualtrics Monthly QA Template?")) {
      monthly_template <- validate_input("Enter your Qualtrics Monthly Template ID: ", allow_empty = FALSE)
      env_vars <- c(env_vars, QUALTRICS_MONTHLY_TEMPLATE_ID = monthly_template)
    }

    # Add default Qualtrics Template Question IDs
    cat("\nUsing default Qualtrics template question IDs for missing settings.\n")
    defaults <- c(
      defaults,
      WEEKLY_QUALTRICS_TEMPLATE_PA_Q1_ID = "QID20",
      WEEKLY_QUALTRICS_TEMPLATE_PA_Q2_ID = "QID31",
      WEEKLY_QUALTRICS_TEMPLATE_PA_Q3_ID = "QID24",
      WEEKLY_QUALTRICS_TEMPLATE_CL_Q1_ID = "QID6",
      WEEKLY_QUALTRICS_TEMPLATE_CL_Q2_ID = "QID10",
      WEEKLY_QUALTRICS_TEMPLATE_CL_Q3_ID = "QID11"
    )
  }

  # SMTP API
  if (ask_yes_no("Are you using SMTP for sending emails?")) {
    cat("Before emailing reports, create an SMTP2GO key with email sending enabled in Sending > API Keys.\n")
    cat("In Sending > Verified Senders, verify your sender domain or individual sender email address.\n")
    smtp_api <- validate_input("Enter your SMTP API key: ", allow_empty = FALSE)
    smtp_sender <- validate_input("Enter your SMTP sender email address: ", allow_empty = FALSE)
    env_vars <- c(env_vars, SMTP_API = smtp_api, SMTP_SENDER = smtp_sender)
  }

  # === File Creation Environment Variables ===
  cat("\n--- Folder Structure Configuration ---\n")
  cat("WARNING: The following environment variables will dictate where:\n")
  cat("   - The tracking Excel sheet for monitors will be created\n")
  cat("   - Root location for logs and download files will be stored\n\n")

  upload_root <- validate_input("Enter the UPLOAD_ROOT_FOLDER path: ", allow_empty = FALSE)
  records_root <- validate_input("Enter the RECORDS_ROOT_FOLDER path: ", allow_empty = FALSE)

  env_vars <- c(env_vars,
    UPLOAD_ROOT_FOLDER = upload_root,
    RECORDS_ROOT_FOLDER = records_root
  )

  if (ask_yes_no("Do you want to set or reset the report template folder?")) {
    repeat {
      template_folder <- validate_input(
        "Enter the report template folder (blank for bundled templates): ",
        allow_empty = TRUE
      )
      if (!nzchar(template_folder)) {
        env_vars <- c(env_vars, REPORT_TEMPLATE_FOLDER = "''")
        break
      }
      template_folder <- path.expand(template_folder)
      if (dir.exists(template_folder)) {
        absolute_folder <- normalizePath(template_folder, winslash = "/")
        # Quote the path for .Renviron, including apostrophes and literal ${...}.
        literal_folder <- gsub("'", "'\"'\"'", absolute_folder, fixed = TRUE)
        literal_folder <- gsub("${", "$''{", literal_folder, fixed = TRUE)
        env_vars <- c(env_vars, REPORT_TEMPLATE_FOLDER = paste0("'", literal_folder, "'"))
        break
      }
      cat("Report template folder not found. Enter an existing folder or leave it blank.\n")
    }
  }

  # === Save Environment Variables ===
  cat("\n================================================================================\n")
  cat("                        Saving Environment Variables\n")
  cat("================================================================================\n\n")

  # Determine the file to save to
  if (testing) {
    env_file <- ".RTestEnviron" # Saves to working directory for testing
  } else {
    env_file <- file.path(Sys.getenv("HOME"), ".Renviron") # Home directory for production
  }

  accepted <- tryCatch(
    save_setup_environment(env_file, env_vars, defaults),
    error = function(e) {
      cat("Error saving environment variables:", conditionMessage(e), "\n")
      NULL
    }
  )
  if (is.null(accepted)) return(invisible(NULL))
  cat("Environment configuration saved to:", env_file, "\n")

  # === Create Folder Structures ===
  cat("\n================================================================================\n")
  cat("                        Creating Folder Structures\n")
  cat("================================================================================\n\n")

  # Create folder structure for UPLOAD_ROOT_FOLDER
  if ("UPLOAD_ROOT_FOLDER" %in% accepted) {
    create_analysis_folder <- ask_yes_no("Create UPLOAD_ROOT_FOLDER/CSV/Analysis-Report now?")
    cat("Creating folder structure in UPLOAD_ROOT_FOLDER...\n")
    tryCatch(
      {
        setup_folder_and_file_structure(upload_root, create_analysis_report_folder = create_analysis_folder)
        cat("[OK] Folder structure created successfully in:", upload_root, "\n")
      },
      error = function(e) {
        cat("[ERROR] Error creating folder structure:", e$message, "\n")
      }
    )
  } else {
    cat("Kept the existing UPLOAD_ROOT_FOLDER setting.\n")
  }

  # Create Excel file in RECORDS_ROOT_FOLDER
  if ("RECORDS_ROOT_FOLDER" %in% accepted) {
    cat("\nCreating Excel tracking file in RECORDS_ROOT_FOLDER...\n")
    tryCatch(
      {
        setup_excel_file(records_root)
        cat("[OK] Excel tracking file created successfully in:", records_root, "\n")
      },
      error = function(e) {
        cat("[ERROR] Error creating Excel file:", e$message, "\n")
      }
    )
  } else {
    cat("Kept the existing RECORDS_ROOT_FOLDER setting.\n")
  }

  # === Setup Complete ===
  cat("\n================================================================================\n")
  cat("                            Setup Complete!\n")
  cat("================================================================================\n\n")

  cat("IMPORTANT: Please restart R to load the environment variables properly.\n")
  cat("   You can do this by restarting your R session or RStudio.\n\n")

  cat("You can now start using the RCommunityAirSensor package!\n")

  invisible(NULL)
}

# Update: 12-Oct-2025
# - Added
