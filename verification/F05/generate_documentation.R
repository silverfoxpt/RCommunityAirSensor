arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) == 1L, dir.exists(arguments[[1]]))
roxygen2::roxygenise(arguments[[1]], roclets = "rd")
print(sessionInfo())
