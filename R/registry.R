# Extension registry ---------------------------------------------------------

registry <- new.env(parent = emptyenv())
registry$reader <- list()
registry$analysis <- list()
registry$plot <- list()

#' Extend docuViz with your own readers, analyses and plots
#'
#' `doc_register()` adds a function to the current session.
#' `doc_registered()` lists what has been added and `doc_unregister()` removes
#' it.
#'
#' The function you supply depends on `type`:
#' \describe{
#'   \item{`"reader"`}{`name` is a file extension without the dot. The
#'     function receives a file path and returns either a character vector of
#'     paragraphs, a data frame (treated as a table), or a list with any of
#'     the elements `blocks` (a data frame with `text`, and optionally `kind`
#'     and `page`), `tables` (a named list of data frames) and `metadata` (a
#'     named list).}
#'   \item{`"analysis"`}{The function receives the result of [doc_analyse()]
#'     and may return anything. The value is stored in `x$custom[[name]]`.}
#'   \item{`"plot"`}{The function receives the result of [doc_analyse()] and
#'     returns a `ggplot` object. The plot is then available by name in
#'     [doc_visualise()], [doc_report()] and the dashboard.}
#' }
#'
#' @param type One of `"reader"`, `"analysis"` or `"plot"`.
#' @param name A single name for the extension.
#' @param fun A function with at least one argument.
#'
#' @return `doc_register()` and `doc_unregister()` return `name` invisibly.
#'   `doc_registered()` returns a data frame with the columns `type` and
#'   `name`.
#' @export
#' @examples
#' # Count question marks in every document that is analysed
#' doc_register("analysis", "questions", function(x) {
#'   sum(grepl("?", x$corpus$blocks$text, fixed = TRUE))
#' })
#' doc_registered()
#'
#' res <- doc_analyse(doc_read(text = "Is this short? Yes, it is short."))
#' res$custom$questions
#'
#' doc_unregister("analysis", "questions")
doc_register <- function(type = c("reader", "analysis", "plot"), name, fun) {
  type <- match.arg(type)
  if (!is.character(name) || length(name) != 1L || is.na(name) ||
      !nzchar(name)) {
    stop("`name` must be a single non-empty string.", call. = FALSE)
  }
  if (!is.function(fun)) stop("`fun` must be a function.", call. = FALSE)
  if (type == "reader") name <- tolower(sub("^\\.", "", name))
  if (type == "plot" && name %in% names(plot_builders)) {
    stop("\"", name, "\" is the name of a built-in plot.", call. = FALSE)
  }
  registry[[type]][[name]] <- fun
  invisible(name)
}

#' @rdname doc_register
#' @export
doc_unregister <- function(type = c("reader", "analysis", "plot"), name) {
  type <- match.arg(type)
  registry[[type]][[name]] <- NULL
  invisible(name)
}

#' @rdname doc_register
#' @export
doc_registered <- function() {
  types <- c("reader", "analysis", "plot")
  nm <- lapply(types, function(t) names(registry[[t]]))
  data.frame(type = rep(types, lengths(nm)),
             name = as.character(unlist(nm)), stringsAsFactors = FALSE)
}
