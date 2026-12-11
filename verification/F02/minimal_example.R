# Created before the F-02 fix; reruns the current consolidation implementation.
# Original and after-fix outputs are preserved separately in this directory.
# Usage: Rscript --vanilla verification/F02/minimal_example.R
# Run from the repository root. Only the pure consolidation function is loaded.
source_expressions <- parse("R/Qualtrics_Helper_Secondary.R")
function_definition <- Filter(function(expression) {
  is.call(expression) && identical(expression[[1]], as.name("<-")) &&
    identical(expression[[2]], as.name("concentrate_unresolved_monitor_qualtrics"))
}, source_expressions)
stopifnot(length(function_definition) == 1L)
example_environment <- new.env(parent = baseenv())
example_environment$`%>%` <- magrittr::`%>%`
eval(function_definition[[1]], envir = example_environment)

# One sensor has one tracking issue; every health/data category is clear.
# The Clarity fields let the same table support the function's Clarity branch,
# but Label identifies this sole row as PurpleAir.
monitors <- tibble::tibble(
  Label = "PA-EXAMPLE",
  DeviceID = "EXAMPLE-1",
  SiteName = "Example site",
  PATQuestion1 = "Needs follow-up (*)",
  PAHQuestion1 = "No",
  PADQuestion1 = "No",
  CTQuestion1 = "No",
  CHQuestion1 = "No",
  CDQuestion1 = "No"
)

result <- example_environment$concentrate_unresolved_monitor_qualtrics(
  myData = list(Monitors = monitors),
  unresolvedList = tibble::tibble()
)

cat("Input: one PurpleAir tracking issue, no other issues.\n")
cat("Actual function result:\n")
print(result)
cat("is.null(result):", is.null(result), "\n")
