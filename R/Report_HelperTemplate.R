default_report_template <- function(filename) {
  folder <- Sys.getenv("REPORT_TEMPLATE_FOLDER")
  if (nzchar(folder)) {
    folder <- path.expand(folder)
    if (!dir.exists(folder)) {
      stop("REPORT_TEMPLATE_FOLDER is not a directory: ", folder, call. = FALSE)
    }
    override <- file.path(folder, filename)
    if (file.exists(override) && !dir.exists(override)) {
      return(normalizePath(override, winslash = "/"))
    }
  }
  system.file("report-templates", filename, package = "CoAirSensor", mustWork = TRUE)
}

render_report_template <- function(template_path, params, output_file = NULL, envir = parent.frame()) {
  bundled <- system.file("report-templates", package = "CoAirSensor")
  output_dir <- NULL
  if (nzchar(bundled) &&
      identical(normalizePath(dirname(template_path), winslash = "/", mustWork = FALSE),
                normalizePath(bundled, winslash = "/"))) {
    # R Markdown writes beside its input while knitting.
    if (is.null(output_file)) {
      output_dir <- getwd()
    } else {
      output_file <- as.character(fs::path_abs(output_file))
    }
    staged <- file.path(withr::local_tempdir("coairsensor-report-"), basename(template_path))
    if (!file.copy(template_path, staged)) {
      stop("Could not copy the bundled report template: ", template_path, call. = FALSE)
    }
    template_path <- staged
  }
  if (.Platform$OS.type == "windows") {
    # Pandoc can interpret backslashes in figure paths as Markdown escapes.
    figure_path_hook <- knitr::opts_hooks$get("fig.path")
    knitr::opts_hooks$set(fig.path = function(options) {
      if (!is.null(figure_path_hook)) options <- figure_path_hook(options)
      options$fig.path <- chartr("\\", "/", options$fig.path)
      options
    })
    withr::defer(knitr::opts_hooks$set(fig.path = figure_path_hook))
  }
  rmarkdown::render(template_path, params = params, output_file = output_file,
                    output_dir = output_dir, envir = envir)
}
