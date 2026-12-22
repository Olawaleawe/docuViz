#' Extract keywords
#'
#' Finds the words or phrases that best characterise a document.
#'
#' \describe{
#'   \item{`"tfidf"`}{Words that are frequent in one group but not in the
#'     others. Needs at least two groups, so a single document is compared
#'     section by section.}
#'   \item{`"rake"`}{Rapid automatic keyword extraction: phrases between
#'     stopwords, scored by the degree-to-frequency ratio of their words.}
#'   \item{`"textrank"`}{Words ranked by PageRank in the network of
#'     neighbouring words.}
#'   \item{`"frequency"`}{Words ranked by their count.}
#' }
#'
#' @param x A file path, or the result of [doc_read()], [doc_clean()] or
#'   [doc_analyse()].
#' @param method The extraction method.
#' @param top Number of keywords, per group for `"tfidf"`.
#' @param by Groups for `"tfidf"`: `"auto"` compares documents if there are
#'   several, sections if there is one structured document and segments
#'   otherwise.
#' @param max_words Longest phrase that `"rake"` may return.
#' @param min_count Drop keywords that occur fewer times than this.
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return A data frame with the columns `group`, `rank`, `term`, `count` and
#'   `score`. Scores are not comparable between methods.
#' @references
#' Rose, S., Engel, D., Cramer, N. and Cowley, W. (2010). Automatic keyword
#' extraction from individual documents. In Text Mining: Applications and
#' Theory, 3-20. Wiley. \doi{10.1002/9780470689646.ch1}
#'
#' Mihalcea, R. and Tarau, P. (2004). TextRank: Bringing order into text.
#' Proceedings of EMNLP 2004, 404-411. <https://aclanthology.org/W04-3252/>
#' @export
#' @examples
#' tokens <- doc_clean(doc_example("article.docx"))
#' doc_keywords(tokens, "rake", top = 5)
#' doc_keywords(tokens, "textrank", top = 5)
doc_keywords <- function(x, method = c("tfidf", "rake", "textrank",
                                       "frequency"),
                         top = 15, by = c("auto", "document", "section",
                                          "segment"),
                         max_words = 4, min_count = 1, ...) {
  method <- match.arg(method)
  by <- match.arg(by)
  top <- check_count(top, "top")
  max_words <- check_count(max_words, "max_words")
  min_count <- check_count(min_count, "min_count")
  tokens <- as_tokens(x, ...)
  switch(
    method,
    tfidf = kw_tfidf(tokens, resolve_by(tokens, by), top, min_count),
    rake = kw_rake(tokens, top, max_words, min_count),
    textrank = kw_textrank(tokens, top, min_count),
    frequency = {
      f <- doc_frequency(tokens, top = top)
      f <- f[f$count >= min_count, ]
      data.frame(f[, c("group", "rank", "term", "count")], score = f$count)
    })
}

kw_frame <- function(group, term, count, score, top) {
  if (!length(term)) {
    return(data.frame(group = character(), rank = integer(),
                      term = character(), count = integer(),
                      score = numeric(), stringsAsFactors = FALSE))
  }
  o <- order(-score, -count, term)
  o <- o[seq_len(min(top, length(o)))]
  data.frame(group = group, rank = seq_along(o), term = term[o],
             count = as.integer(count[o]), score = round(score[o], 4),
             stringsAsFactors = FALSE)
}

kw_tfidf <- function(tokens, by, top, min_count) {
  g <- token_groups(tokens, by)
  ct <- !tokens$stopword
  keep <- large_groups(g[ct])
  use <- ct & g %in% keep
  if (!any(use)) content_tokens(tokens)
  m <- count_matrix(as.character(g[use]), tokens$token[use],
                    units = intersect(levels(g), keep))
  w <- tfidf_matrix(m)
  rows <- lapply(rownames(m), function(r) {
    i <- m[r, ] >= min_count
    if (!any(i)) return(NULL)
    kw_frame(r, colnames(m)[i], m[r, i], w[r, i], top)
  })
  rbind_all(rows) %||% kw_frame("", character(), 1L, 1, top)
}

kw_rake <- function(tokens, top, max_words, min_count) {
  t <- tokens
  n <- nrow(t)
  brk <- c(TRUE, t$sentence[-1] != t$sentence[-n] |
             t$position[-1] != t$position[-n] + 1L)
  # A new candidate starts after a stopword, a gap or a sentence end.
  id <- cumsum(brk | t$stopword | c(TRUE, t$stopword[-n]))
  id <- id[!t$stopword]
  w <- t$token[!t$stopword]
  if (!length(w)) content_tokens(tokens)
  len <- table(id)
  l <- as.integer(len[as.character(id)])
  ok <- l <= max_words
  id <- id[ok]
  w <- w[ok]
  l <- l[ok]
  if (!length(w)) return(kw_frame("", character(), 1L, 1, top))
  freq <- tapply(rep(1, length(w)), w, sum)
  degree <- tapply(l, w, sum)
  score <- degree / freq
  phrase <- vapply(split(w, id), paste, "", collapse = " ")
  ps <- vapply(split(as.numeric(score[w]), id), sum, 1)
  cnt <- table(phrase)
  u <- !duplicated(phrase)
  term <- unname(phrase[u])
  count <- as.integer(cnt[term])
  i <- count >= min_count
  # Weight by log frequency so that repeated phrases outrank one-off ones.
  kw_frame("All text", term[i], count[i],
           unname(ps[u][i]) * (1 + log(count[i])), top)
}

kw_textrank <- function(tokens, top, min_count) {
  ct <- content_tokens(tokens)
  e <- window_pairs(ct$token, ct$sentence, 3L)
  f <- table(ct$token)
  if (!nrow(e)) {
    return(kw_frame("All text", names(f), as.integer(f), as.numeric(f), top))
  }
  gr <- igraph::graph_from_data_frame(e, directed = FALSE)
  pr <- igraph::page_rank(gr, weights = e$weight)$vector
  cnt <- as.integer(f[names(pr)])
  i <- cnt >= min_count
  kw_frame("All text", names(pr)[i], cnt[i], unname(pr[i]), top)
}

# Weighted pairs of words that occur within `window` words of each other.
window_pairs <- function(token, unit, window) {
  n <- length(token)
  out <- lapply(seq_len(min(window, n - 1L)), function(k) {
    i <- seq_len(n - k)
    ok <- unit[i] == unit[i + k] & token[i] != token[i + k]
    cbind(token[i][ok], token[i + k][ok])
  })
  m <- do.call(rbind, out)
  tally_pairs(m)
}

tally_pairs <- function(m) {
  if (is.null(m) || !nrow(m)) {
    return(data.frame(from = character(), to = character(),
                      weight = integer(), stringsAsFactors = FALSE))
  }
  # Compare positions, since some characters have no order in some locales.
  lev <- sort(unique(as.vector(m)), method = "radix")
  sw <- match(m[, 1], lev) > match(m[, 2], lev)
  a <- ifelse(sw, m[, 2], m[, 1])
  b <- ifelse(sw, m[, 1], m[, 2])
  key <- paste(a, b, sep = "\r")
  t <- table(key)
  u <- !duplicated(key)
  out <- data.frame(from = a[u], to = b[u],
                    weight = as.integer(t[key[u]]), stringsAsFactors = FALSE)
  out <- out[order(-out$weight, out$from, out$to), ]
  rownames(out) <- NULL
  out
}
