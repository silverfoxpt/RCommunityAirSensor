validate_automatic_download <- function(mode) {
  valid_modes <- c("AUTO_ACCEPT", "AUTO_REJECT", "MANUAL")
  if (!is.character(mode) || length(mode) != 1L || !mode %in% valid_modes) {
    stop("automatic_download (AUTOMATIC_DOWNLOAD) must be AUTO_ACCEPT, AUTO_REJECT, or MANUAL.",
         call. = FALSE)
  }
}

accept_partial_download <- function(mode, manual_confirmation) {
  # Only MANUAL evaluates the caller's confirmation prompt.
  switch(mode,
         AUTO_ACCEPT = TRUE,
         AUTO_REJECT = FALSE,
         MANUAL = manual_confirmation)
}
