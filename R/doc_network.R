#' Word co-occurrence network
#'
#' Links words that are used close together and finds clusters of related
#' words.
#'
#' @param x A file path, or the result of [doc_read()], [doc_clean()] or
#'   [doc_analyse()].
#' @param top Number of most frequent words to include.
#' @param context Words are linked when they share a `"sentence"`, a
#'   `"paragraph"`, or when at most this number of content words apart (a
#'   whole number).
#' @param min_count Drop links that occur fewer times than this.
#' @param measure Link strength: `"count"`, `"jaccard"` (shared contexts
#'   divided by all contexts of either word) or `"npmi"` (normalised pointwise
#'   mutual information; only positive associations are kept). The last two
#'   need a sentence or paragraph context.
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return An object of class `doc_network`: a list with the data frames
#'   `nodes` (`term`, `count`, `degree`, `strength`, `betweenness`, `cluster`)
#'   and `edges` (`from`, `to`, `count`, `weight`), and the 'igraph' object
#'   `graph`. Clusters come from the Louvain method.
#' @export
#' @examples
#' net <- doc_network(doc_example("article.docx"), top = 25)
#' net
#' head(net$nodes)
doc_network <- function(x, top = 40, context = "sentence", min_count = 2,
                        measure = c("count", "jaccard", "npmi"), ...) {
  measure <- match.arg(measure)
  top <- check_count(top, "top", 2)
  min_count <- check_count(min_count, "min_count")
  windowed <- is.numeric(context)
  if (windowed) {
    context <- check_count(context, "context")
    if (measure != "count") {
      stop("`measure = \"", measure, "\"` needs a sentence or paragraph ",
           "context.", call. = FALSE)
    }
  } else {
    context <- match.arg(context, c("sentence", "paragraph"))
  }
  tokens <- as_tokens(x, ...)
  ct <- content_tokens(tokens)
  f <- table(ct$token)
  o <- order(-as.integer(f), names(f))
  terms <- names(f)[o][seq_len(min(top, length(o)))]
  if (windowed) {
    e <- window_pairs(ct$token, ct$sentence, context)
    e <- e[e$from %in% terms & e$to %in% terms, ]
    names(e)[3] <- "count"
    e$weight <- e$count
  } else {
    unit <- if (context == "sentence") ct$sentence else {
      paste(ct$doc_id, ct$block)
    }
    k <- ct$token %in% terms
    m <- count_matrix(unit[k], ct$token[k], terms = terms) > 0
    n_unit <- length(unique(unit))
    co <- crossprod(m)
    i <- which(upper.tri(co) & co > 0, arr.ind = TRUE)
    occ <- diag(co)
    n <- co[i]
    a <- occ[i[, 1]]
    b <- occ[i[, 2]]
    w <- switch(measure, count = n, jaccard = n / (a + b - n),
                npmi = ifelse(n == n_unit, 1, log(n * n_unit / (a * b)) /
                                -log(n / n_unit)))
    e <- data.frame(from = terms[i[, 1]], to = terms[i[, 2]],
                    count = as.integer(n), weight = round(as.numeric(w), 4),
                    stringsAsFactors = FALSE)
    e <- e[e$weight > 0, ]
  }
  e <- e[e$count >= min_count, , drop = FALSE]
  e <- e[order(-e$weight, -e$count, e$from, e$to), ]
  rownames(e) <- NULL
  v <- data.frame(name = terms, count = as.integer(f[terms]),
                  stringsAsFactors = FALSE)
  v <- v[v$name %in% c(e$from, e$to), , drop = FALSE]
  g <- igraph::graph_from_data_frame(e, directed = FALSE, vertices = v)
  if (nrow(e)) {
    cl <- with_seed(1, igraph::cluster_louvain(g, weights = e$weight))
    mem <- as.integer(igraph::membership(cl))
    # Number clusters from largest to smallest.
    mem <- match(mem, names(sort(-table(mem))))
    nodes <- data.frame(
      term = v$name, count = v$count, degree = as.integer(igraph::degree(g)),
      strength = round(as.numeric(igraph::strength(g, weights = e$weight)), 3),
      betweenness = round(as.numeric(igraph::betweenness(
        g, weights = 1 / e$weight, normalized = TRUE)), 4),
      cluster = mem, stringsAsFactors = FALSE)
    igraph::V(g)$cluster <- mem
    nodes <- nodes[order(-nodes$strength, nodes$term), ]
  } else {
    nodes <- data.frame(term = character(), count = integer(),
                        degree = integer(), strength = numeric(),
                        betweenness = numeric(), cluster = integer(),
                        stringsAsFactors = FALSE)
  }
  rownames(nodes) <- NULL
  structure(list(nodes = nodes, edges = e, graph = g, context = context,
                 measure = measure), class = "doc_network")
}

#' @export
print.doc_network <- function(x, ...) {
  cat("<doc_network> ", nrow(x$nodes), " words, ", nrow(x$edges), " links, ",
      length(unique(x$nodes$cluster)), " clusters\n", sep = "")
  for (i in sort(unique(x$nodes$cluster))) {
    t <- x$nodes$term[x$nodes$cluster == i]
    cat(sprintf("%2d  %s%s\n", i, paste(utils::head(t, 8), collapse = ", "),
                if (length(t) > 8) ", ..." else ""))
  }
  invisible(x)
}
