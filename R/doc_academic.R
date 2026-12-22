#' Summarise a document by its key sentences
#'
#' Selects the most central sentences of a document, or the sentences that
#' state its questions, methods or findings. Sentences are quoted unchanged;
#' no new text is written.
#'
#' Sentences are ranked with PageRank on a network in which two sentences are
#' linked by the similarity of their words. For `focus` values other than
#' `"general"`, only sentences containing typical cue phrases, such as "our
#' results show", are considered. Cue phrases are available for English,
#' Portuguese, French, Spanish and German.
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param n Number of sentences per document.
#' @param focus `"general"`, `"questions"`, `"methods"` or `"findings"`.
#' @param language A two-letter language code or `"auto"`.
#'
#' @return A data frame with the columns `doc_id`, `section_title`, `text` and
#'   `score`, in reading order. It has no rows if nothing matches.
#' @export
#' @examples
#' path <- doc_example("article.docx")
#' doc_summary(path, n = 2)$text
#' doc_summary(path, n = 2, focus = "findings")$text
doc_summary <- function(x, n = 5, focus = c("general", "questions", "methods",
                                            "findings"),
                        language = "auto") {
  focus <- match.arg(focus)
  n <- check_count(n, "n")
  corpus <- need_text(as_corpus(x))
  language <- resolve_language(corpus, language)
  b <- corpus$blocks
  b <- b[b$kind == "paragraph" & !b$references, , drop = FALSE]
  empty <- data.frame(doc_id = character(), section_title = character(),
                      text = character(), score = numeric(),
                      stringsAsFactors = FALSE)
  if (!nrow(b)) return(empty)
  s <- split_sentences(b$text, language)
  d <- data.frame(doc_id = rep(b$doc_id, lengths(s)),
                  section_title = rep(b$section_title, lengths(s)),
                  text = unlist(s), stringsAsFactors = FALSE)
  sw <- get_stopwords(language)
  words <- lapply(extract_words(d$text, language), function(w) {
    w[!w %in% sw & nchar(w) > 1]
  })
  len <- lengths(words)
  is_sentence <- grepl("[.!?\u3002]['\")\u201d\u2019]*$", d$text)
  ok <- len >= 4 & count_words(d$text) <= 60 & is_sentence
  if (!any(ok)) ok <- len >= 2
  if (focus == "general") {
    # A question makes a poor summary sentence.
    q <- grepl("\\?['\")\u201d\u2019]*$", d$text)
    if (any(ok & !q)) ok <- ok & !q
  } else {
    ok <- ok & grepl(cue_phrases[[focus]], d$text, ignore.case = TRUE,
                     perl = TRUE)
  }
  out <- lapply(unique(d$doc_id), function(id) {
    i <- which(d$doc_id == id & ok)
    if (!length(i)) return(NULL)
    # Very long documents: rank within the sentences richest in key terms.
    if (length(i) > 1500L) {
      f <- table(unlist(words[i]))
      r <- vapply(words[i], function(w) mean(f[w]), 1)
      i <- sort(i[order(-r)[1:1500]])
    }
    sc <- rank_sentences(words[i])
    k <- sort(order(-sc)[seq_len(min(n, length(i)))])
    data.frame(d[i[k], ], score = round(sc[k], 4), stringsAsFactors = FALSE)
  })
  out <- rbind_all(out) %||% empty
  rownames(out) <- NULL
  out
}

rank_sentences <- function(words) {
  k <- length(words)
  if (k == 1L) return(1)
  m <- count_matrix(rep(seq_len(k), lengths(words)), unlist(words),
                    units = seq_len(k))
  s <- cosine_rows(tfidf_matrix(m))
  diag(s) <- 0
  s[s < 0.05] <- 0
  rs <- rowSums(s)
  p <- s / ifelse(rs > 0, rs, 1)
  p[rs == 0, ] <- 1 / k
  r <- rep(1 / k, k)
  for (i in seq_len(100)) {
    new <- 0.15 / k + 0.85 * as.numeric(r %*% p)
    if (sum(abs(new - r)) < 1e-8) break
    r <- new
  }
  new / max(new)
}

#' Extract references and citations
#'
#' Finds the reference list of an academic document and the author-year or
#' numbered citations in its text. Recognition rests on common formatting
#' patterns, so check the result before you use it for bibliometric work.
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#'
#' @return A list with the data frames `references` (`doc_id`, `year`, `doi`,
#'   `text`) and `citations` (`doc_id`, `citation`, `year`, `count`). For
#'   numbered citations `year` is `NA`.
#' @export
#' @examples
#' r <- doc_references(doc_example("article.docx"))
#' r$references[, c("year", "doi")]
#' r$citations
doc_references <- function(x) {
  b <- need_text(as_corpus(x))$blocks
  r <- b[b$references & b$kind == "paragraph", , drop = FALSE]
  refs <- data.frame(
    doc_id = r$doc_id,
    year = as.integer(stringi::stri_extract_first_regex(
      r$text, "(?<![\\d])(1[5-9]|20)\\d{2}(?=[a-z]?\\b)")),
    doi = sub("[.,;)]+$", "", stringi::stri_extract_first_regex(
      r$text, "10\\.\\d{4,9}/[^\\s\"<>]+")),
    text = r$text, stringsAsFactors = FALSE)
  # Notes that follow a reference list, such as addresses, have no year.
  if (any(!is.na(refs$year))) {
    refs <- refs[!is.na(refs$year) | !is.na(refs$doi), , drop = FALSE]
    rownames(refs) <- NULL
  }
  t <- b[!b$references & b$kind == "paragraph", , drop = FALSE]
  name <- paste0("\\p{Lu}[\\p{L}'\u2019-]+(?:\\s+(?:and|&|e|y|et|und)\\s+",
                 "\\p{Lu}[\\p{L}'\u2019-]+|,\\s+\\p{Lu}[\\p{L}'\u2019-]+)*",
                 "(?:,?\\s+et\\s+al\\.?)?")
  # Lead-in words such as "In" or "See" are not author names.
  lead <- "^(In|See|As|The|By|And|From|While|Both|For|Although|Since|Em|En|Selon|Nach|Segundo|Seg\u00fan)\\s+"
  yr <- "(?:1[5-9]|20)\\d{2}[a-z]?"
  paren <- stringi::stri_extract_all_regex(
    t$text, paste0(name, ",\\s*", yr, "(?=[^()]*\\))"), omit_no_match = TRUE)
  narr <- stringi::stri_extract_all_regex(
    t$text, paste0(name, "\\s+\\(", yr), omit_no_match = TRUE)
  nums <- stringi::stri_extract_all_regex(
    t$text, "(?<=[\\p{L}.,)\\s])\\[\\d{1,3}(?:\\s*[,\u2013-]\\s*\\d{1,3})*\\]",
    omit_no_match = TRUE)
  # Without a reference list, numbers in brackets are rarely citations.
  if (!nrow(refs)) nums[] <- list(character())
  ay <- c(unlist(paren), unlist(narr))
  ay_doc <- c(rep(t$doc_id, lengths(paren)), rep(t$doc_id, lengths(narr)))
  year <- as.integer(stringi::stri_extract_last_regex(ay, "\\d{4}"))
  who <- sub("[,\\s(]+\\d{4}[a-z]?$", "", ay, perl = TRUE)
  who <- gsub("&", "and", sub(lead, "", who), fixed = TRUE)
  cit <- data.frame(
    doc_id = c(ay_doc, rep(t$doc_id, lengths(nums))),
    citation = c(if (length(ay)) paste0(who, " (", sub(
      "^.*?(\\d{4}[a-z]?)$", "\\1", ay, perl = TRUE), ")"), unlist(nums)),
    year = c(year, rep(NA_integer_, length(unlist(nums)))),
    stringsAsFactors = FALSE)
  if (nrow(cit)) {
    key <- paste(cit$doc_id, cit$citation, sep = "\r")
    n <- table(key)
    cit <- cit[!duplicated(key), ]
    cit$count <- as.integer(n[paste(cit$doc_id, cit$citation, sep = "\r")])
    cit <- cit[order(match(cit$doc_id, unique(b$doc_id)), -cit$count,
                     cit$citation), ]
  } else {
    cit$count <- integer()
  }
  rownames(cit) <- NULL
  list(references = refs, citations = cit)
}
