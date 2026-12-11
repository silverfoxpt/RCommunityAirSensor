# Run both recorded download workflows with synthetic config only in the copy.
# Usage: Rscript --vanilla verification/F04/check_fixtures.R <copy> '^Download_(Clarity|PurpleAir)$'
run_fixtures <- function() {
  arguments <- commandArgs(trailingOnly = TRUE)
  stopifnot(length(arguments) == 2L)
  source_copy <- normalizePath(arguments[[1]], mustWork = TRUE)
  stopifnot(startsWith(basename(source_copy), "CoAirSensor-F04-"))
  config <- file.path(source_copy, "inst", "extdata", ".RExtEnvTest")
  stopifnot(!file.exists(config))
  writeLines("MODE: synthetic_fixture_only", config)
  on.exit(unlink(config), add = TRUE)
  # F-17 remains separate: existing archive writers use unqualified months().
  suppressPackageStartupMessages(library(lubridate))
  source("verification/F01/run_tests.R", local = TRUE)
}
run_fixtures()
