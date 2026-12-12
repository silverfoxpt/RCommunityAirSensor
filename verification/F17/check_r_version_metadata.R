# Run with Rscript --vanilla from the package source directory.
description <- read.dcf("DESCRIPTION")
installed <- utils::installed.packages(noCache = TRUE)
project <- installed[1L, , drop = FALSE]
project[1L, ] <- NA_character_
fields <- intersect(colnames(description), colnames(project))
project[1L, fields] <- description[1L, fields]
rownames(project) <- description[1L, "Package"]
package_db <- rbind(project, installed)

required_fields <- c("Depends", "Imports", "LinkingTo")
dependencies <- tools::package_dependencies("CoAirSensor", db = package_db,
                                            which = required_fields, recursive = TRUE)[[1L]]
present <- intersect(dependencies, rownames(installed))
r_version_clause <- function(depends) {
  if (is.na(depends)) return(NA_character_)
  clauses <- trimws(strsplit(depends, ",", fixed = TRUE)[[1L]])
  grep("^R\\s*\\(", clauses, value = TRUE)[1L]
}
requires <- vapply(installed[present, "Depends"], r_version_clause, character(1L))
version_floor <- sub("^R\\s*\\(\\s*>=\\s*([0-9.]+)\\s*\\)$", "\\1", requires)
valid_floor <- !is.na(version_floor) & grepl("^[0-9]+(\\.[0-9]+)+$", version_floor)
newer <- names(version_floor)[valid_floor][numeric_version(version_floor[valid_floor]) > numeric_version("4.2.0")]

cat("Runtime:", R.version.string, "\n")
cat("CoAirSensor Depends:", if ("Depends" %in% colnames(description)) description[1L, "Depends"] else "<absent>", "\n")
cat("Installed packages in the declared dependency graph:", length(present), "\n")
cat("Missing packages in this graph:", length(setdiff(dependencies, present)), "\n")
cat("Installed version floors above the draft minimum:\n")
for (name in newer) {
  cat(name, installed[name, "Version"], requires[[name]], "\n")
  parents <- tools::package_dependencies(name, db = package_db, which = required_fields, reverse = TRUE)[[1L]]
  cat("  Required by:", paste(intersect(parents, dependencies), collapse = ", "), "\n")
}
cat("Other R version clauses:", paste(unique(requires[!is.na(requires) & !valid_floor]), collapse = ", "), "\n")
