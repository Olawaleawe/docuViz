#' Summarise the tables and data in a document
#'
#' Recognises the type of every column in every table of a document, whether
#' the table comes from a data file or is embedded in a text, and calculates
#' suitable statistics.
#'
#' @param x A file path, a data frame, or the result of [doc_read()] or
#'   [doc_analyse()].
#'
#' @return An object of class `doc_data`: a list with one element per table.
#'   Each element holds `doc_id`, `name`, `data`, the data frame `columns`
#'   (type, missing values, distinct values and summary statistics per
#'   column) and `correlation`, a Pearson correlation matrix of the numeric
#'   columns computed from pairwise complete observations, or `NULL` if there
#'   are fewer than two.
#' @export
#' @examples
#' d <- doc_tables(doc_example("survey.csv"))
#' d
#' d[[1]]$columns
doc_tables <- function(x) {
  corpus <- as_corpus(x)
  if (!length(corpus$tables)) {
    stop("There are no tables in this document.", call. = FALSE)
  }
  out <- lapply(corpus$tables, function(t) {
    d <- t$data
    type <- vapply(d, column_type, "")
    # Identifiers carry no statistical information.
    num <- names(d)[type == "numeric"]
    num <- num[vapply(d[num], function(v) {
      sum(!is.na(v)) >= 5 && stats::sd(v, na.rm = TRUE) > 0
    }, NA)]
    cor <- if (length(num) >= 2L) {
      suppressWarnings(stats::cor(as.matrix(d[num]),
                                  use = "pairwise.complete.obs"))
    }
    list(doc_id = t$doc_id, name = t$name, data = d,
         columns = column_summary(d, type), correlation = cor)
  })
  multi <- length(unique(corpus$documents$doc_id)) > 1L
  names(out) <- make.unique(vapply(out, function(t) {
    if (multi) paste(t$doc_id, t$name, sep = ": ") else t$name
  }, ""))
  structure(out, class = "doc_data")
}

column_type <- function(v) {
  x <- v[!is.na(v)]
  if (!length(x)) return("empty")
  if (inherits(v, c("Date", "POSIXct"))) return("date")
  if (is.logical(v)) return("categorical")
  if (is.numeric(v)) {
    id <- length(x) >= 10 && !anyDuplicated(x) && all(x == round(x)) &&
      all(diff(x) == 1)
    return(if (id) "identifier" else "numeric")
  }
  if (is_free_text(as.character(v))) return("text")
  x <- as.character(x)
  if (length(x) >= 10 && !anyDuplicated(x)) return("identifier")
  "categorical"
}

column_summary <- function(d, type) {
  rows <- lapply(seq_along(d), function(i) {
    v <- d[[i]]
    x <- v[!is.na(v)]
    num <- type[i] == "numeric"
    q <- if (num) stats::quantile(x, c(0, 0.25, 0.5, 0.75, 1), names = FALSE)
    top <- if (type[i] == "categorical") {
      f <- sort(table(as.character(x)), decreasing = TRUE)
      sprintf("%s (%d)", names(f)[1], f[[1]])
    } else if (type[i] == "date") {
      paste(format(min(x), "%Y-%m-%d"), "to", format(max(x), "%Y-%m-%d"))
    } else {
      ""
    }
    data.frame(
      column = names(d)[i], type = type[i], missing = sum(is.na(v)),
      distinct = length(unique(x)),
      mean = if (num) mean(x) else NA_real_,
      sd = if (num && length(x) > 1) stats::sd(x) else NA_real_,
      min = if (num) q[1] else NA_real_, q25 = if (num) q[2] else NA_real_,
      median = if (num) q[3] else NA_real_, q75 = if (num) q[4] else NA_real_,
      max = if (num) q[5] else NA_real_, most_common_or_range = top,
      stringsAsFactors = FALSE)
  })
  rbind_all(rows)
}

#' @export
print.doc_data <- function(x, ...) {
  cat("<doc_data> ", length(x), if (length(x) == 1) " table" else " tables",
      "\n", sep = "")
  for (i in utils::head(seq_along(x), 10)) {
    t <- table(x[[i]]$columns$type)
    cat("  ", names(x)[i], ": ", nrow(x[[i]]$data), " rows, ",
        ncol(x[[i]]$data), " columns (",
        paste(t, names(t), collapse = ", "), ")\n", sep = "")
  }
  if (length(x) > 10) cat("  ... and", length(x) - 10, "more\n")
  invisible(x)
}
