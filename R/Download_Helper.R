#' Validate and apply the incomplete-download mode
#'
#' `validate_automatic_download()` checks the mode before requests are sent.
#' `accept_partial_download()` applies a validated mode after requests finish.
#'
#' @param mode One case-sensitive string, either `"AUTO_ACCEPT"`,
#'   `"AUTO_REJECT"`, or `"MANUAL"`.
#' @param manual_confirmation Logical expression evaluated only in manual mode.
#'   The download workflow supplies the user's decision in interactive R or
#'   `FALSE` in a non-interactive session.
#' @return Validation returns invisibly on success and errors on invalid input.
#'   The decision helper returns `TRUE` for automatic acceptance, `FALSE` for
#'   automatic rejection, or the value of `manual_confirmation`.
#' @keywords internal
validate_automatic_download <- function(mode) {
  valid_modes <- c("AUTO_ACCEPT", "AUTO_REJECT", "MANUAL")
  if (!is.character(mode) || length(mode) != 1L || !mode %in% valid_modes) {
    stop("automatic_download (AUTOMATIC_DOWNLOAD) must be AUTO_ACCEPT, AUTO_REJECT, or MANUAL.",
         call. = FALSE)
  }
}

#' @rdname validate_automatic_download
accept_partial_download <- function(mode, manual_confirmation) {
  # Only MANUAL evaluates the caller's confirmation prompt.
  switch(mode,
         AUTO_ACCEPT = TRUE,
         AUTO_REJECT = FALSE,
         MANUAL = manual_confirmation)
}
