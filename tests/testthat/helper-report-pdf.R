local_pdf_report_tools <- function() {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available("2.8"), "Pandoc 2.8 or later is required for PDF rendering")
  engine <- unname(Sys.which("pdflatex"))
  skip_if(!nzchar(engine), "pdfLaTeX is required for PDF rendering")
  version <- tryCatch(
    suppressWarnings(system2(engine, "--version", stdout = TRUE, stderr = TRUE)),
    error = function(e) character()
  )
  skip_if(!length(version) || !is.null(attr(version, "status")), "pdfLaTeX must be runnable")
  withr::local_options(tinytex.install_packages = FALSE, .local_envir = parent.frame())
  # Keep the probed engine when TinyTeX would otherwise prefer a user installation.
  tlmgr <- unname(Sys.which("tlmgr"))
  if (nzchar(tlmgr) && identical(dirname(tlmgr), dirname(engine))) {
    withr::local_options(tinytex.tlmgr.path = tlmgr, .local_envir = parent.frame())
  }
  invisible(version[[1L]])
}
