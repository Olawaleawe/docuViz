#' Profile a document
#'
#' Counts the building blocks of each document: pages, sections, headings,
#' paragraphs, sentences, words, characters, tables and figure captions.
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param words_per_minute Reading speed used for the reading-time estimate.
#'
#' @return A data frame with one row per document. Counts cover the whole
#'   document, including its reference list. `reading_minutes` is
#'   `words / words_per_minute`.
#' @export
#' @examples
#' doc_profile(doc_example("article.docx"))
doc_profile <- function(x, words_per_minute = 220) {
  words_per_minute <- check_count(words_per_minute, "words_per_minute")
  corpus <- as_corpus(x)
  d <- corpus$documents
  b <- corpus$blocks
  rows <- lapply(seq_len(nrow(d)), function(i) {
    s <- b[b$doc_id == d$doc_id[i], , drop = FALSE]
    par <- s$text[s$kind == "paragraph"]
    lang <- if (nrow(s)) detect_language(s$text) else NA_character_
    w <- if (nrow(s)) unlist(extract_words(s$text, lang)) else character()
    fig <- "^(figure|fig\\.?|figura|abbildung|abb\\.?)\\s*\\d+"
    data.frame(
      document = d$doc_id[i], format = d$format[i], type = d$type[i],
      language = lang, pages = d$pages[i],
      sections = length(unique(s$section)),
      headings = sum(s$kind == "heading"), paragraphs = length(par),
      sentences = if (length(par)) {
        sum(lengths(split_sentences(par, lang)))
      } else 0L,
      words = length(w), unique_words = length(unique(w)),
      characters = sum(nchar(s$text)), tables = d$tables[i],
      figures = sum(grepl(fig, par, ignore.case = TRUE)),
      reading_minutes = round(length(w) / words_per_minute, 1),
      stringsAsFactors = FALSE)
  })
  rbind_all(rows)
}

#' Text statistics and readability
#'
#' Measures lexical richness, sentence and word length, and readability.
#'
#' Lexical richness is described by the type-token ratio (`ttr`), its moving
#' average over windows of 100 words (`mattr`, which unlike `ttr` can be
#' compared between texts of different length), Guiraud's root ratio, Herdan's
#' C, Yule's K and the share of words that occur once (`hapax_share`).
#'
#' Reading ease uses the Flesch formula for English and its published
#' adaptations for Spanish (Fernandez Huerta), French (Kandel and Moles),
#' German (Amstad) and Portuguese (Martins and colleagues). Higher values mean
#' easier text. The grade-level formulas (Flesch-Kincaid, Gunning fog, SMOG,
#' Coleman-Liau and the automated readability index) were calibrated for
#' English and are `NA` for other languages. Syllables are estimated from
#' vowel groups, so readability is approximate and unreliable for texts of
#' fewer than about 100 words.
#'
#' @param x A file path, or the result of [doc_read()], [doc_clean()] or
#'   [doc_analyse()].
#' @param by Report statistics per `"document"` or per `"section"`.
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return A data frame with one row per document or section.
#' @references
#' Flesch, R. (1948). A new readability yardstick. Journal of Applied
#' Psychology, 32(3), 221-233. \doi{10.1037/h0057532}
#'
#' Covington, M. A. and McFall, J. D. (2010). Cutting the Gordian knot: The
#' moving-average type-token ratio (MATTR). Journal of Quantitative
#' Linguistics, 17(2), 94-100. \doi{10.1080/09296171003643098}
#' @export
#' @examples
#' stats <- doc_statistics(doc_example("article.docx"))
#' stats[, c("words", "mattr", "words_per_sentence", "reading_ease")]
doc_statistics <- function(x, by = c("document", "section"), ...) {
  by <- match.arg(by)
  tokens <- as_tokens(x, ...)
  lang <- attr(tokens, "language") %||% "en"
  g <- token_groups(tokens, by)
  rows <- lapply(levels(g), function(l) {
    i <- which(g == l)
    data.frame(group = l, text_stats(tokens$token[i], tokens$sentence[i],
                                     lang), stringsAsFactors = FALSE)
  })
  out <- rbind_all(rows)
  names(out)[1] <- by
  out
}

text_stats <- function(w, sentence, language) {
  n <- length(w)
  f <- table(w)
  v <- length(f)
  ns <- length(unique(sentence))
  syl <- count_syllables(w, language)
  chars <- sum(nchar(gsub("[^\\p{L}\\p{N}]", "", w, perl = TRUE)))
  asl <- n / ns
  asw <- sum(syl) / n
  poly <- sum(syl >= 3)
  ff <- table(as.integer(f))
  m2 <- sum(as.numeric(names(ff))^2 * as.numeric(ff))
  ease <- switch(
    language,
    en = 206.835 - 1.015 * asl - 84.6 * asw,
    es = 206.84 - 60 * asw - 1.02 * asl,
    fr = 207 - 1.015 * asl - 73.6 * asw,
    de = 180 - asl - 58.5 * asw,
    pt = 248.835 - 1.015 * asl - 84.6 * asw,
    NA_real_)
  en <- language == "en"
  na_en <- function(v) if (en) round(v, 1) else NA_real_
  data.frame(
    words = n, unique_words = v, sentences = ns,
    words_per_sentence = round(asl, 1), chars_per_word = round(chars / n, 2),
    syllables_per_word = round(asw, 2), ttr = round(v / n, 3),
    mattr = round(moving_ttr(w), 3), guiraud = round(v / sqrt(n), 2),
    herdan_c = if (n > 1) round(log(v) / log(n), 3) else NA_real_,
    yule_k = round(1e4 * (m2 - n) / n^2, 1),
    hapax_share = round(sum(f == 1) / v, 3),
    reading_ease = round(ease, 1),
    flesch_kincaid = na_en(0.39 * asl + 11.8 * asw - 15.59),
    gunning_fog = na_en(0.4 * (asl + 100 * poly / n)),
    smog = na_en(1.043 * sqrt(poly * 30 / ns) + 3.1291),
    coleman_liau = na_en(5.88 * chars / n - 29.6 * ns / n - 15.8),
    ari = na_en(4.71 * chars / n + 0.5 * asl - 21.43))
}

moving_ttr <- function(w, window = 100L) {
  n <- length(w)
  if (n <= window) return(length(unique(w)) / n)
  id <- match(w, unique(w))
  counts <- integer(max(id))
  types <- 0L
  total <- 0
  for (i in seq_len(n)) {
    k <- id[i]
    if (counts[k] == 0L) types <- types + 1L
    counts[k] <- counts[k] + 1L
    if (i > window) {
      o <- id[i - window]
      counts[o] <- counts[o] - 1L
      if (counts[o] == 0L) types <- types - 1L
    }
    if (i >= window) total <- total + types
  }
  total / (n - window + 1) / window
}

count_syllables <- function(w, language = "en") {
  u <- unique(w)
  v <- "[aeiouy\u00e0-\u00e6\u00e8-\u00ef\u00f2-\u00f6\u00f8-\u00fd\u0153]"
  s <- stringi::stri_count_regex(u, paste0(v, "+"))
  if (language == "en") {
    s <- s - grepl("[^aeiouyl]e$|[^aeiouy]es$|[^aeiouytd]ed$", u, perl = TRUE) *
      !grepl("([sxz]|ch|sh|c|g)es$", u, perl = TRUE)
    s <- s + grepl("[^aeiou]ia|[^s]io[^nu]|eo|[iu]ous$|ism$", u, perl = TRUE)
  } else if (language %in% c("es", "pt")) {
    # Strong vowels and accented weak vowels form separate syllables.
    s <- s + stringi::stri_count_regex(
      u, "[aeo\u00e1\u00e9\u00f3\u00e2\u00ea\u00f4](?=[aeo\u00e1\u00e9\u00f3])|[aeo](?=[\u00ed\u00fa])|[\u00ed\u00fa](?=[aeo])")
  } else if (language == "fr") {
    s <- s - grepl("[^aeiouy\u00e9]e(s|nt)?$", u, perl = TRUE)
  }
  pmax(s, 1L)[match(w, u)]
}
