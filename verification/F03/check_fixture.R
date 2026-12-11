# Execute the recorded PurpleAir fixture without real private configuration.
# Usage: Rscript --vanilla verification/F03/check_fixture.R <copy> '^Download_PurpleAir$'
run_fixture <- function() {
  arguments <- commandArgs(trailingOnly = TRUE)
  stopifnot(length(arguments) == 2L)
  source_copy <- normalizePath(arguments[[1]], mustWork = TRUE)
  stopifnot(startsWith(basename(source_copy), "CoAirSensor-F03-"))
  config <- file.path(source_copy, "inst", "extdata", ".RExtEnvTest")
  stopifnot(!file.exists(config))
  writeLines("MODE: synthetic_fixture_only", config)
  on.exit(unlink(config), add = TRUE)

  # Existing writer uses unqualified months(); F-17 remains a separate finding.
  suppressPackageStartupMessages(library(lubridate))
  source("verification/F01/run_tests.R", local = TRUE)
}
run_fixture()
