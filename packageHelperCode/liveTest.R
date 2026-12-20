# Start R with --vanilla and run from the package root.
if (!file.exists("DESCRIPTION") || read.dcf("DESCRIPTION", fields = "Package")[[1L]] != "CoAirSensor") {
  stop("Run liveTest.R from the CoAirSensor package root.", call. = FALSE)
}

package_root <- getwd()
sandbox_lib <- tempfile("CoAirSensor-lib-")
installer_lib <- tempfile("CoAirSensor-installer-")
dir.create(sandbox_lib)
dir.create(installer_lib)

Sys.setenv(R_LIBS = "", R_LIBS_USER = sandbox_lib, R_LIBS_SITE = "NULL")
.libPaths(sandbox_lib, include.site = FALSE)
options(repos = c(CRAN = "https://cloud.r-project.org"))
install.packages("pak", lib = installer_lib)
if (!requireNamespace("pak", lib.loc = installer_lib, quietly = TRUE)) {
  stop("Could not install or load pak. See the installation messages above.", call. = FALSE)
}

# Call this again after editing CoAirSensor to rebuild and reload it.
install_live_test_package <- function() {
  if (isNamespaceLoaded("CoAirSensor")) {
    unloadNamespace("CoAirSensor")
  }

  .libPaths(c(installer_lib, sandbox_lib), include.site = FALSE)
  tryCatch(
    pak::local_install_deps(root = package_root, lib = sandbox_lib, upgrade = FALSE, ask = FALSE),
    finally = .libPaths(sandbox_lib, include.site = FALSE)
  )

  # Install directly from the checkout so pak only handles dependencies.
  r <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R")
  status <- system2(r, c("CMD", "INSTALL", "-l", shQuote(sandbox_lib), shQuote(package_root)))
  if (status != 0L) stop("Could not install CoAirSensor from the package root.", call. = FALSE)

  invisible(loadNamespace("CoAirSensor", lib.loc = sandbox_lib))
}

install_live_test_package()

if (!file.exists(".RTestEnviron")) {
  message("CoAirSensor is ready. See the README for PDF tools and live-test configuration.")
} else {
  readRenviron(".RTestEnviron")
  required <- c("CLARITYAPI", "PURPLEAPI", "UPLOAD_ROOT_FOLDER", "RECORDS_ROOT_FOLDER")
  missing <- required[!nzchar(Sys.getenv(required))]
  if (length(missing)) {
    stop("Set these variables in .RTestEnviron: ", paste(missing, collapse = ", "), call. = FALSE)
  }

  if (!rmarkdown::pandoc_available("2.8")) {
    stop("Install Pandoc 2.8 or later and make it available to R. See the README.", call. = FALSE)
  }

  stopifnot(
    CoAirSensor::check_folder_and_file_structure(Sys.getenv("UPLOAD_ROOT_FOLDER"), debug = TRUE),
    CoAirSensor::check_excel_file(Sys.getenv("RECORDS_ROOT_FOLDER"), debug = TRUE)
  )

  CoAirSensor::save_clarity_to_csv()
  CoAirSensor::save_purpleAir_to_csv()

  CoAirSensor::generate_clarity_instant_report()
  CoAirSensor::generate_purple_air_instant_report()

  previous_month <- CoAirSensor::previous_month_bounds(as.Date(Sys.time(), tz = "UTC"), date_only = TRUE)
  CoAirSensor::render_monthly_analysis_reports(start_date_of_month = previous_month$start)

  # Test monthly runs
  CoAirSensor::qualtrics_update_monthly_template_survey()
  CoAirSensor::qualtrics_create_monthly_survey()
  CoAirSensor::qualtrics_send_monthly_survey()

  # Run after filling out survey
  CoAirSensor::qualtrics_retrieve_monthly_response()
  CoAirSensor::qualtrics_generate_monthly_report()

  CoAirSensor::qualtrics_generate_monthly_report(send_email = TRUE)

  # Test weekly runs
  CoAirSensor::qualtrics_update_weekly_template_survey()
  CoAirSensor::qualtrics_create_weekly_survey()
  CoAirSensor::qualtrics_send_weekly_survey()

  # Run after filling out survey
  CoAirSensor::qualtrics_retrieve_weekly_response()
  CoAirSensor::qualtrics_generate_weekly_report()

  CoAirSensor::qualtrics_generate_weekly_report(send_email = TRUE)
}
