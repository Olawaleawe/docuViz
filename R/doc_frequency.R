#' Word and phrase frequencies
#'
#' `doc_frequency()` counts words and `doc_ngrams()` counts phrases of `n`
#' consecutive words within a sentence.
#'
#' Phrases may not begin or end with a stopword. Phrases of three or more
#' words may contain one in the middle, such as "analysis of variance".
#'
#' @param x A file path, or the result of [doc_read()], [doc_clean()] or
#'   [doc_analyse()].
#' @param top Number of terms to return per group. Use `Inf` for all.
#' @param by Count over all text (`"none"`), or per `"document"`, `"section"`
#'   or `"segment"` (ten parts of equal length).
#' @param stopwords Include stopwords?
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return A data frame with the columns `group`, `rank`, `term`, `count` and
#'   `per_1000`, the rate per 1,000 words of the group including stopwords.
#' @export
#' @examples
#' tokens <- doc_clean(doc_example("article.docx"))
#' doc_frequency(tokens, top = 5)
#' doc_ngrams(tokens, n = 2, top = 5)
doc_frequency <- function(x, top = 25, by = c("none", "document", "section",
                                              "segment"),
                          stopwords = FALSE, ...) {
  by <- match.arg(by)
  check_count(top, "top")
  tokens <- as_tokens(x, ...)
  g <- token_groups(tokens, by)
  keep <- if (check_flag(stopwords, "stopwords")) {
    rep(TRUE, nrow(tokens))
  } else {
    !tokens$stopword
  }
  rank_terms(tokens$token[keep], g[keep], table(g), top)
}

rank_terms <- function(term, group, size, top, min_count = 1L) {
  rows <- lapply(names(size), function(l) {
    f <- table(term[group == l])
    f <- f[f >= min_count]
    if (!length(f)) return(NULL)
    o <- order(-as.integer(f), names(f))
    o <- o[seq_len(min(top, length(o)))]
    data.frame(group = l, rank = seq_along(o), term = names(f)[o],
               count = as.integer(f)[o],
               per_1000 = round(1000 * as.integer(f)[o] / size[[l]], 2),
               stringsAsFactors = FALSE)
  })
  rbind_all(rows) %||% data.frame(
    group = character(), rank = integer(), term = character(),
    count = integer(), per_1000 = numeric(), stringsAsFactors = FALSE)
}

#' @rdname doc_frequency
#' @param n Number of words in a phrase.
#' @param min_count Drop phrases that occur fewer times than this.
#' @export
doc_ngrams <- function(x, n = 2, top = 25, min_count = 2,
                       by = c("none", "document", "section", "segment"), ...) {
  by <- match.arg(by)
  n <- check_count(n, "n", 2)
  check_count(top, "top")
  min_count <- check_count(min_count, "min_count")
  tokens <- as_tokens(x, ...)
  g <- token_groups(tokens, by)
  size <- table(g)
  m <- nrow(tokens)
  if (m < n) return(rank_terms(character(), character(), size, top))
  i <- seq_len(m - n + 1L)
  last <- i + n - 1L
  # Consecutive positions within one sentence, so removed words break phrases.
  ok <- tokens$sentence[i] == tokens$sentence[last] &
    tokens$position[last] - tokens$position[i] == n - 1L &
    !tokens$stopword[i] & !tokens$stopword[last]
  i <- i[ok]
  term <- do.call(paste, lapply(seq_len(n) - 1L, function(k) {
    tokens$token[i + k]
  }))
  rank_terms(as.character(term), g[i], size, top, min_count)
}

#' Find words in context
#'
#' Lists every occurrence of a word or phrase with the text around it.
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param pattern A word or phrase. Letter case is ignored.
#' @param window Number of characters to show on each side.
#' @param regex Treat `pattern` as a regular expression? By default it is
#'   matched literally as a whole word.
#'
#' @return A data frame with the columns `doc_id`, `section_title`, `before`,
#'   `match` and `after`.
#' @export
#' @examples
#' doc_context(doc_example("article.docx"), "uncertainty", window = 30)
doc_context <- function(x, pattern, window = 40, regex = FALSE) {
  if (!is.character(pattern) || length(pattern) != 1L || is.na(pattern) ||
      !nzchar(pattern)) {
    stop("`pattern` must be a single non-empty string.", call. = FALSE)
  }
  window <- check_count(window, "window")
  b <- need_text(as_corpus(x))$blocks
  rx <- if (check_flag(regex, "regex")) pattern else {
    paste0("(?<![\\p{L}\\p{N}])\\Q", pattern, "\\E(?![\\p{L}\\p{N}])")
  }
  loc <- stringi::stri_locate_all_regex(
    b$text, rx, omit_no_match = TRUE,
    opts_regex = stringi::stri_opts_regex(case_insensitive = TRUE))
  n <- vapply(loc, nrow, 1L)
  row <- rep(seq_along(n), n)
  m <- do.call(rbind, loc)
  if (is.null(m) || !nrow(m)) {
    return(data.frame(doc_id = character(), section_title = character(),
                      before = character(), match = character(),
                      after = character(), stringsAsFactors = FALSE))
  }
  tx <- b$text[row]
  data.frame(
    doc_id = b$doc_id[row], section_title = b$section_title[row],
    before = stringi::stri_sub(tx, pmax(1, m[, 1] - window), m[, 1] - 1),
    match = stringi::stri_sub(tx, m[, 1], m[, 2]),
    after = stringi::stri_sub(tx, m[, 2] + 1, m[, 2] + window),
    stringsAsFactors = FALSE)
}

#' Years mentioned in a document
#'
#' Counts four-digit years in the text, which shows the period a document
#' talks about. Reference lists are left out.
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param from,to Range of years to look for.
#'
#' @return A data frame with the columns `doc_id`, `year` and `count`.
#' @export
#' @examples
#' doc_timeline(doc_example("article.docx"))
doc_timeline <- function(x, from = 1800, to = 2100) {
  from <- check_count(from, "from", 1000)
  to <- check_count(to, "to", from)
  b <- as_corpus(x)$blocks
  b <- b[!b$references, , drop = FALSE]
  y <- stringi::stri_extract_all_regex(
    b$text, "(?<![\\p{L}\\d.,/-])\\d{4}(?![\\p{L}\\d]|[.,]\\d)",
    omit_no_match = TRUE)
  d <- data.frame(doc_id = rep(b$doc_id, lengths(y)),
                  year = as.integer(unlist(y)), stringsAsFactors = FALSE)
  d <- d[d$year >= from & d$year <= to, , drop = FALSE]
  if (!nrow(d)) {
    return(data.frame(doc_id = character(), year = integer(),
                      count = integer(), stringsAsFactors = FALSE))
  }
  d$count <- 1L
  out <- stats::aggregate(count ~ year + doc_id, d, sum)
  out[, c("doc_id", "year", "count")]
}
