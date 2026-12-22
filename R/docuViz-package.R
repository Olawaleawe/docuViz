#' docuViz: Automated Document Analytics and Visualisation
#'
#' Turn almost any document into text statistics, charts, word clouds,
#' networks, reports and a dashboard with one command.
#'
#' The quickest way in is [doc_auto()]. For more control, use the three-step
#' workflow: [doc_analyse()] to read and analyse, [doc_visualise()] to draw,
#' and [doc_report()] or [doc_dashboard()] to share.
#'
#' Every analysis is also available on its own, for example [doc_keywords()],
#' [doc_topics()], [doc_sentiment()], [doc_network()] and [doc_compare()].
#' These functions accept a file path, the result of [doc_read()] or the
#' result of [doc_analyse()].
#'
#' No function sends text over the internet. The only function that can use a
#' language model is [doc_ai()] (and [doc_ask()] when a model is supplied), and
#' then only through a function that you provide.
#'
#' @keywords internal
#' @importFrom ggplot2 ggplot aes .data
#' @importFrom stats setNames
"_PACKAGE"
