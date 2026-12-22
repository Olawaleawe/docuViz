#' Compare documents or sections
#'
#' Measures how similar documents are, groups them, and finds the words they
#' share and the words that set each one apart.
#'
#' Similarity is the cosine between term-weighted (TF-IDF) word profiles:
#' 0 means no shared vocabulary and 1 an identical profile. Groups come from
#' average-linkage hierarchical clustering of one minus the similarity.
#' Distinctive words are ranked by Dunning's log-likelihood statistic, which
#' compares a word's rate in one document with its rate in all the others.
#'
#' @param x File paths, a directory, or the result of [doc_read()],
#'   [doc_clean()] or [doc_analyse()].
#' @param by Compare per `"document"`, `"section"` or `"segment"`. `"auto"`
#'   uses documents if there are several and sections or segments otherwise.
#' @param clusters Number of groups, or `NULL` to choose the number with the
#'   largest average silhouette width.
#' @param top Number of distinctive words to report per document.
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return An object of class `doc_comparison`: a list with the matrix
#'   `similarity`, the `hclust` object `tree`, and the data frames `groups`,
#'   `distinctive` (with the log-likelihood `g2` and the binary log of the
#'   rate ratio `log_ratio`), `common` (words used by every document) and
#'   `unique` (words used by one document only).
#' @references
#' Dunning, T. (1993). Accurate methods for the statistics of surprise and
#' coincidence. Computational Linguistics, 19(1), 61-74.
#' <https://aclanthology.org/J93-1003/>
#' @export
#' @examples
#' files <- c(doc_example("article.docx"), doc_example("report.html"),
#'            doc_example("notes.md"))
#' cmp <- doc_compare(files)
#' cmp
#' head(cmp$distinctive)
doc_compare <- function(x, by = c("auto", "document", "section", "segment"),
                        clusters = NULL, top = 10, ...) {
  by <- match.arg(by)
  top <- check_count(top, "top")
  tokens <- as_tokens(x, ...)
  by <- resolve_by(tokens, by)
  ct <- content_tokens(tokens)
  g <- token_groups(tokens, by)[!tokens$stopword]
  keep <- if (by == "document") {
    levels(droplevels(g))
  } else {
    intersect(levels(g), large_groups(g))
  }
  if (length(keep) < 2L) {
    stop("At least two documents or sections are needed for a comparison.",
         call. = FALSE)
  }
  use <- g %in% keep
  m <- count_matrix(as.character(g[use]), ct$token[use], units = keep)
  sim <- round(cosine_rows(tfidf_matrix(m)), 4)
  d <- stats::as.dist(1 - sim)
  tree <- stats::hclust(d, method = "average")
  k <- if (is.null(clusters)) best_clusters(tree, as.matrix(d)) else {
    min(check_count(clusters, "clusters"), length(keep))
  }
  total <- colSums(m)
  n_all <- sum(m)
  dist_rows <- lapply(keep, function(r) {
    a <- m[r, ]
    b <- total - a
    n1 <- sum(a)
    n2 <- n_all - n1
    e1 <- n1 * total / n_all
    e2 <- n2 * total / n_all
    g2 <- 2 * (ifelse(a > 0, a * log(a / e1), 0) +
                 ifelse(b > 0, b * log(b / e2), 0))
    lr <- log2(((a + 0.5) / (n1 + 0.5)) / ((b + 0.5) / (n2 + 0.5)))
    i <- which(a / n1 > b / n2)
    i <- i[order(-g2[i], names(a)[i])]
    i <- i[seq_len(min(top, length(i)))]
    if (!length(i)) return(NULL)
    data.frame(group = r, rank = seq_along(i), term = names(a)[i],
               count = as.integer(a[i]), g2 = round(g2[i], 2),
               log_ratio = round(lr[i], 2), stringsAsFactors = FALSE)
  })
  n_docs <- colSums(m > 0)
  all_in <- which(n_docs == nrow(m))
  all_in <- all_in[order(-total[all_in], names(all_in))]
  rate <- sweep(m, 1, rowSums(m), `/`)
  one <- which(n_docs == 1L)
  one <- one[order(-total[one], names(one))]
  structure(list(
    by = by, similarity = sim, tree = tree,
    groups = data.frame(group = keep, words = as.integer(rowSums(m)),
                        cluster = as.integer(stats::cutree(tree, k)),
                        stringsAsFactors = FALSE),
    distinctive = rbind_all(dist_rows),
    common = data.frame(term = names(all_in), count = as.integer(total[all_in]),
                        lowest_per_1000 = round(1000 * apply(
                          rate[, all_in, drop = FALSE], 2, min), 2),
                        stringsAsFactors = FALSE, row.names = NULL),
    unique = data.frame(group = rownames(m)[max.col(t(m[, one, drop = FALSE]),
                                                    "first")],
                        term = names(one), count = as.integer(total[one]),
                        stringsAsFactors = FALSE)),
    class = "doc_comparison")
}

best_clusters <- function(tree, d) {
  n <- nrow(d)
  if (n < 4L) return(1L)
  ks <- 2:min(n - 1L, 10L)
  sil <- vapply(ks, function(k) {
    cl <- stats::cutree(tree, k)
    mean(vapply(seq_len(n), function(i) {
      own <- cl == cl[i]
      if (sum(own) == 1L) return(0)
      a <- sum(d[i, own]) / (sum(own) - 1)
      b <- min(tapply(d[i, !own], cl[!own], mean))
      if (max(a, b) == 0) 0 else (b - a) / max(a, b)
    }, 1))
  }, 1)
  ks[which.max(sil)]
}

#' @export
print.doc_comparison <- function(x, ...) {
  cat("<doc_comparison> ", nrow(x$similarity), " ", x$by, "s\n", sep = "")
  s <- x$similarity
  dimnames(s) <- rep(list(short_labels(rownames(s), 22)), 2)
  if (nrow(s) <= 12) print(round(s, 2)) else {
    cat("Mean similarity:", round(mean(s[upper.tri(s)]), 2), "\n")
  }
  d <- x$distinctive
  for (g in utils::head(unique(d$group), 12)) {
    cat(truncate_text(g, 30), ": ", paste(utils::head(d$term[d$group == g], 6),
                                          collapse = ", "), "\n", sep = "")
  }
  invisible(x)
}
