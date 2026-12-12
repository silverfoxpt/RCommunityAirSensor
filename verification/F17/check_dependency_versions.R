# Run with Rscript --vanilla from the package source directory on the supported baseline.
minimum <- "4.4.2"
stopifnot(getRversion() == minimum)

description <- read.dcf("DESCRIPTION")
declared_minimum <- trimws(unname(description[1L, "Depends"]))
stopifnot(identical(declared_minimum, paste0("R (>= ", minimum, ")")))
installed <- utils::installed.packages(noCache = TRUE)
installed <- installed[!duplicated(rownames(installed)), , drop = FALSE]
project_name <- description[1L, "Package"]
project <- installed[1L, , drop = FALSE]
project[1L, ] <- NA_character_
metadata_fields <- intersect(colnames(description), colnames(project))
project[1L, metadata_fields] <- description[1L, metadata_fields]
rownames(project) <- project_name
package_db <- rbind(project, installed[rownames(installed) != project_name, , drop = FALSE])

required_fields <- c("Depends", "Imports", "LinkingTo")
runtime <- tools::package_dependencies(project_name, package_db, which = required_fields,
                                       recursive = TRUE)[[1L]]
development <- tools::package_dependencies(project_name, package_db, which = "Suggests")[[1L]]
development_tree <- tools::package_dependencies(development, package_db, which = required_fields, recursive = TRUE)
packages <- unique(c(project_name, runtime, development, unlist(development_tree, use.names = FALSE)))
available <- c(R = minimum, stats::setNames(package_db[, "Version"], rownames(package_db)))

split_clauses <- function(fields) {
  trimws(unlist(strsplit(fields[!is.na(fields)], ",", fixed = TRUE), use.names = FALSE))
}
check_clause <- function(clause) {
  match <- regmatches(clause, regexec(
    "^([A-Za-z][A-Za-z0-9.]*)\\s*(?:\\(\\s*(>=|<=|==|!=|>|<)\\s*([0-9.-]+)\\s*\\))?$", clause, perl = TRUE
  ))[[1L]]
  if (!length(match)) return(paste("unrecognized requirement", clause))
  actual <- unname(available[match[[2L]]])
  if (is.na(actual)) return(paste("missing", clause))
  operation <- match[[3L]]
  if (!nzchar(operation)) return(character())
  version_matches <- do.call(operation, list(package_version(actual), package_version(match[[4L]])))
  if (!version_matches) return(paste("requires", clause, "but the available version is", actual))
  character()
}

missing_packages <- setdiff(packages, names(available))
clauses <- lapply(intersect(packages, rownames(package_db)), function(package) {
  fields <- if (package == project_name) c(required_fields, "Suggests") else required_fields
  split_clauses(package_db[package, fields])
})
names(clauses) <- intersect(packages, rownames(package_db))
conflicts <- lapply(clauses, function(items) unlist(lapply(items, check_clause), use.names = FALSE))
conflicts <- Filter(length, conflicts)

cat("Runtime:", R.version.string, "\n")
cat("Declared minimum:", declared_minimum, "\n")
cat("Required runtime dependencies:", length(runtime), "\n")
cat("Additional test and development dependencies:", length(setdiff(packages, c(project_name, runtime))), "\n")
cat("Dependency declarations checked:", sum(lengths(clauses)), "\n")
cat("Missing packages:", length(missing_packages), "\n")
cat("Packages with version conflicts:", length(conflicts), "\n")
for (package in missing_packages) cat("Missing:", package, "\n")
for (package in names(conflicts)) cat(package, paste(conflicts[[package]], collapse = "; "), "\n")
stopifnot(!length(missing_packages), !length(conflicts))
