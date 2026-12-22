#' Analyse, visualise and report with one command
#'
#' Reads the documents, runs [doc_analyse()], draws every suitable plot and
#' writes a report.
#'
#' By default the files go to a new folder in the session's temporary
#' directory, which is deleted when R closes. Set `output_dir` to keep them.
#'
#' @param x File paths, a directory, a web address, a data frame, or the
#'   result of [doc_read()].
#' @param output_dir Directory for the results, created if needed.
#' @param format One or more report formats: `"html"`, `"pdf"`, `"docx"`,
#'   `"pptx"`.
#' @param save_plots Also save each plot as a PNG file in the sub-directory
#'   `figures`?
#' @param dashboard Open the dashboard afterwards?
#' @param open Open the first report when it is ready?
#' @param quiet Suppress progress messages?
#' @param ... Passed to [doc_analyse()], for example `language` or `topics`.
#'
#' @return The result of [doc_analyse()], invisibly, with the additional
#'   elements `plots` (see [doc_visualise()]) and `files`, the paths of
#'   everything that was written.
#' @export
#' @examples
#' \donttest{
#' res <- doc_auto(doc_example("report.html"), topics = 2, open = FALSE)
#' names(res$plots)
#' basename(res$files)
#' }
doc_auto <- function(x, output_dir = NULL, format = "html",
                     save_plots = FALSE, dashboard = FALSE,
                     open = interactive(), quiet = FALSE, ...) {
  format <- match.arg(format, c("html", "pdf", "docx", "pptx"),
                      several.ok = TRUE)
  check_flag(save_plots, "save_plots")
  check_flag(dashboard, "dashboard")
  check_flag(open, "open")
  res <- doc_analyse(x, quiet = quiet, ...)
  if (is.null(output_dir)) output_dir <- tempfile("docuViz_")
  if (!dir.exists(output_dir) &&
      !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
    stop("Cannot create the directory '", output_dir, "'.", call. = FALSE)
  }
  if (!quiet) message("Drawing plots")
  res$plots <- doc_visualise(res)
  d <- res$corpus$documents$doc_id
  stem <- if (length(d) == 1L) {
    gsub("[^\\p{L}\\p{N}_-]+", "_", d, perl = TRUE)
  } else {
    "documents"
  }
  files <- vapply(format, function(f) {
    if (!quiet) message("Writing the ", toupper(f), " report")
    doc_report(res, file.path(output_dir, paste0(stem, "_report.", f)),
               open = FALSE)
  }, "", USE.NAMES = FALSE)
  if (save_plots && length(res$plots)) {
    files <- c(files, suppressWarnings(doc_save_plots(
      res$plots, file.path(output_dir, "figures"), dpi = 200)))
  }
  res$files <- files
  if (!quiet) message("Results are in ", normalizePath(output_dir))
  if (open) utils::browseURL(normalizePath(files[1]))
  if (dashboard) print(doc_dashboard(res))
  invisible(res)
}
