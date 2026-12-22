#' Clean and tokenise the text of a document
#'
#' Splits text into sentences and words, converts words to lower case and
#' marks stopwords. All the other text functions build on this step, so it is
#' also the place to control what counts as a word.
#'
#' Stopwords are marked rather than deleted, because phrases, networks and
#' sentiment need the original word order. Reference lists are left out by
#' default so that author names and journal titles do not dominate the
#' results.
#'
#' With `stem = TRUE`, inflected forms such as "model" and "models" are
#' grouped with the 'SnowballC' package and shown as the most frequent form.
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param language A two-letter language code, or `"auto"` to detect the
#'   language from its stopwords.
#' @param stopwords Mark common function words as stopwords?
#' @param extra_stopwords Further words to treat as stopwords.
#' @param keep_words Words that must never be treated as stopwords.
#' @param min_chars Words with fewer characters are treated as stopwords,
#'   except in Chinese and Japanese.
#' @param numbers Keep numbers as words?
#' @param stem Group inflected forms of the same word?
#' @param references Include reference lists?
#'
#' @return A data frame of class `doc_tokens` with one row per word and the
#'   columns `doc_id`, `block`, `section`, `section_title`, `sentence`,
#'   `position`, `token` and `stopword`. `position` counts words within the
#'   sentence and skips a number at commas, brackets and similar marks, so
#'   that phrases do not run across them. The attribute `language` holds the
#'   language that was used.
#' @export
#' @examples
#' tokens <- doc_clean(doc_example("article.docx"),
#'                     extra_stopwords = c("figure", "table"))
#' head(tokens)
#' mean(tokens$stopword)
doc_clean <- function(x, language = "auto", stopwords = TRUE,
                      extra_stopwords = NULL, keep_words = NULL,
                      min_chars = 2, numbers = FALSE, stem = FALSE,
                      references = FALSE) {
  if (inherits(x, "doc_tokens")) return(x)
  corpus <- need_text(as_corpus(x))
  min_chars <- check_count(min_chars, "min_chars")
  language <- resolve_language(corpus, language)
  b <- corpus$blocks
  if (!check_flag(references, "references") && !all(b$references)) {
    b <- b[!b$references, , drop = FALSE]
  }
  sent <- split_sentences(b$text, language)
  n_s <- lengths(sent)
  s_block <- rep(seq_len(nrow(b)), n_s)
  s_text <- as.character(unlist(sent, use.names = FALSE))
  # Punctuation inside a sentence separates phrases but not sentences.
  clause <- stringi::stri_split_regex(s_text, rx_clause, omit_empty = TRUE)
  n_c <- lengths(clause)
  words <- extract_words(as.character(unlist(clause, use.names = FALSE)),
                         language)
  n_w <- lengths(words)
  s_id <- rep(rep(seq_along(s_text), n_c), n_w)
  jump <- rep(sequence(n_c) - 1L, n_w)
  row <- s_block[s_id]
  tok <- as.character(unlist(words, use.names = FALSE))
  out <- data.frame(
    doc_id = b$doc_id[row], block = b$block[row], section = b$section[row],
    section_title = b$section_title[row],
    sentence = s_id, position = sequence(tabulate(s_id)[unique(s_id)]) + jump,
    token = tok, stringsAsFactors = FALSE)
  is_num <- grepl("^[\\d.,]+$", tok, perl = TRUE)
  if (!check_flag(numbers, "numbers")) {
    out <- out[!is_num, , drop = FALSE]
  }
  sw <- if (check_flag(stopwords, "stopwords")) get_stopwords(language)
  sw <- setdiff(c(sw, stringi::stri_trans_tolower(extra_stopwords)),
                stringi::stri_trans_tolower(keep_words))
  # A single character is often a whole word in Chinese and Japanese.
  if (language %in% c("zh", "ja")) min_chars <- 1L
  out$stopword <- out$token %in% sw | nchar(out$token) < min_chars
  if (check_flag(stem, "stem")) out$token <- group_stems(out, language)
  rownames(out) <- NULL
  structure(out, class = c("doc_tokens", "data.frame"), language = language)
}

rx_clause <- paste0(
  "[,;:]+(?=\\s|$)|[()\\[\\]{}\"\u201c\u201d\u201e\u00ab\u00bb\u2014]+|",
  "\\s[-\u2013]+(?=\\s)")

rx_abbrev <- paste0(
  "(^|[\\s(])(et al|al|e\\.g|i\\.e|cf|vs|etc|Fig|Figs|Tab|Eq|Eqs|Dr|Mr|Mrs|Ms|",
  "Prof|St|No|Nos|pp|p|vol|ed|eds|approx|ca|Dra|Sr|Sra|Nr|bzw|z\\.B|d\\.h|",
  "\\p{Lu})\\.\\s*$")

split_sentences <- function(text, language = "en") {
  s <- stringi::stri_split_boundaries(text, type = "sentence",
                                      locale = if (language == "el") "el" else {
                                        "en_US"
                                      })
  lapply(s, function(v) {
    if (length(v) > 1L) {
      cont <- stringi::stri_detect_regex(v[-length(v)], rx_abbrev)
      if (any(cont)) {
        id <- cumsum(c(TRUE, !cont))
        v <- vapply(split(v, id), paste, "", collapse = "")
      }
    }
    v <- stringi::stri_trim_both(unname(v))
    v[nzchar(v)]
  })
}

extract_words <- function(text, language) {
  if (!length(text)) return(list())
  text <- stringi::stri_replace_all_regex(
    text, "(https?://|www\\.|doi:)\\S+|\\S+@\\S+\\.\\S+", " ")
  text <- stringi::stri_trans_tolower(text)
  if (language %in% c("zh", "ja", "th", "km", "lo", "my")) {
    return(stringi::stri_extract_all_words(text, omit_no_match = TRUE))
  }
  text <- gsub("[\u2018\u2019]", "'", text)
  if (language %in% c("fr", "it", "ca")) {
    text <- stringi::stri_replace_all_regex(
      text, paste0("\\b(l|d|j|m|t|s|c|n|qu|jusqu|lorsqu|puisqu|un|all|dell|",
                   "nell|sull|dall)'(?=\\p{L})"), "$1 ")
  }
  w <- stringi::stri_extract_all_regex(
    text, "\\d+(?:[.,]\\d+)*(?![\\p{L}])|[\\p{L}\\p{M}\\p{N}]+(?:['-][\\p{L}\\p{M}\\p{N}]+)*",
    omit_no_match = TRUE)
  lapply(w, function(v) sub("'s$", "", v))
}

group_stems <- function(tokens, language) {
  need_pkg("SnowballC", "to group inflected forms")
  nm <- tolower(lang_names[language])
  if (is.na(nm) || !nm %in% SnowballC::getStemLanguages()) {
    warning("No stemmer is available for this language; words were left as ",
            "they are.", call. = FALSE)
    return(tokens$token)
  }
  tab <- table(tokens$token)
  term <- names(tab)
  st <- SnowballC::wordStem(term, language = nm)
  o <- order(st, -as.integer(tab), term)
  best <- !duplicated(st[o])
  rep_term <- term[o][best][match(st, st[o][best])]
  keep <- tokens$stopword
  out <- rep_term[match(tokens$token, term)]
  out[keep] <- tokens$token[keep]
  out
}

as_tokens <- function(x, ...) {
  if (inherits(x, "doc_tokens")) return(x)
  if (inherits(x, "docuviz")) {
    if (is.null(x$tokens)) need_text(x$corpus)
    if (!...length()) return(x$tokens)
  }
  doc_clean(x, ...)
}

content_tokens <- function(tokens) {
  out <- as.data.frame(tokens)[!tokens$stopword, , drop = FALSE]
  if (!nrow(out)) {
    stop("No words are left after removing stopwords.", call. = FALSE)
  }
  out
}

#' @export
as.data.frame.doc_tokens <- function(x, ...) {
  class(x) <- "data.frame"
  attr(x, "language") <- NULL
  x
}

# Group labels for tokens. Returns a factor in reading order.
token_groups <- function(tokens, by = c("none", "document", "section",
                                        "segment"), segments = 10L) {
  by <- match.arg(by)
  if (by == "none") return(factor(rep("All text", nrow(tokens))))
  if (by == "document") {
    return(factor(tokens$doc_id, unique(tokens$doc_id)))
  }
  if (by == "section") {
    multi <- length(unique(tokens$doc_id)) > 1L
    key <- paste(tokens$doc_id, tokens$section, sep = "\r")
    u <- !duplicated(key)
    lab <- tokens$section_title[u]
    if (multi) lab <- paste(tokens$doc_id[u], lab, sep = ": ")
    lab <- make.unique(lab, sep = " #")
    return(factor(lab[match(key, key[u])], lab))
  }
  k <- min(segments, nrow(tokens))
  factor(ceiling(seq_len(nrow(tokens)) / nrow(tokens) * k), seq_len(k),
         paste("Part", seq_len(k)))
}

# The most natural comparison unit: documents, then sections, then segments.
auto_by <- function(tokens, min_tokens = 25L) {
  if (length(unique(tokens$doc_id)) > 1L) return("document")
  n <- table(token_groups(tokens, "section"))
  if (sum(n >= min_tokens) >= 3L) "section" else "segment"
}

resolve_by <- function(tokens, by) {
  by <- match.arg(by, c("auto", "none", "document", "section", "segment"))
  if (by == "auto") auto_by(tokens) else by
}

# Drop groups that are too small to be compared.
large_groups <- function(group, min_tokens = 25L) {
  n <- table(group)
  keep <- names(n)[n >= min_tokens]
  if (length(keep) < 2L) keep <- names(n)[n > 0]
  keep
}
