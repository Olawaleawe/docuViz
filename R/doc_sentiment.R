# Words that flip or change the strength of what follows.
valence <- list(
  negate = list(
    en = c("not", "no", "never", "neither", "nor", "cannot", "without",
           "hardly", "barely", "don't", "doesn't", "didn't", "isn't",
           "aren't", "wasn't", "weren't", "won't", "wouldn't", "can't",
           "couldn't", "shouldn't", "hasn't", "haven't", "hadn't"),
    pt = c("n\u00e3o", "nunca", "jamais", "nem", "sem", "nenhum", "nenhuma"),
    fr = c("ne", "pas", "jamais", "sans", "aucun", "aucune", "ni"),
    es = c("no", "nunca", "jam\u00e1s", "ni", "sin", "ning\u00fan", "ninguna"),
    de = c("nicht", "kein", "keine", "keinen", "keiner", "nie", "niemals",
           "ohne")),
  amplify = list(
    en = c("very", "extremely", "highly", "really", "especially",
           "particularly", "strongly", "greatly", "deeply", "most"),
    pt = c("muito", "muita", "extremamente", "altamente", "especialmente"),
    fr = c("tr\u00e8s", "extr\u00eamement", "particuli\u00e8rement", "fortement"),
    es = c("muy", "mucho", "extremadamente", "altamente", "especialmente"),
    de = c("sehr", "\u00e4u\u00dferst", "besonders", "stark", "h\u00f6chst")),
  dampen = list(
    en = c("slightly", "somewhat", "fairly", "partly", "relatively", "less",
           "little"),
    pt = c("pouco", "ligeiramente", "relativamente", "menos"),
    fr = c("peu", "l\u00e9g\u00e8rement", "relativement", "moins"),
    es = c("poco", "ligeramente", "relativamente", "menos"),
    de = c("etwas", "wenig", "relativ", "weniger")))

#' Sentiment analysis
#'
#' Scores every sentence as positive, negative or neutral from the words it
#' contains.
#'
#' Each sentence score is the sum of the values of its opinion words divided
#' by the square root of the sentence length. Opinion words are weighted up
#' or down by an intensifier in the previous two words and reversed by a
#' negation in the previous three. Sentences scoring above `threshold` are
#' positive and those below `-threshold` negative.
#'
#' The method counts words and does not understand irony, context or
#' specialist meaning. In a statistics paper, for example, "error" and "bias"
#' are technical terms. Check `words` in the result and pass an adapted
#' `lexicon` where needed.
#'
#' @param x A file path, or the result of [doc_read()], [doc_clean()] or
#'   [doc_analyse()].
#' @param lexicon `"builtin"` for the package's own word lists (see
#'   [doc_lexicon()]), one of `"syuzhet"`, `"bing"`, `"afinn"` or `"nrc"` from
#'   the 'syuzhet' package, or a data frame with the columns `word` and
#'   `value`.
#' @param emotions Also count words for eight emotions, using the NRC lexicon
#'   in the 'syuzhet' package? Check that lexicon's licence before commercial
#'   use.
#' @param threshold Score beyond which a sentence is not neutral.
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return An object of class `doc_sentiment`: a list with the data frames
#'   `sentences`, `summary` (one row per document), `sections`, `words` (the
#'   opinion words found and their total contribution) and `emotions` (`NULL`
#'   unless requested).
#' @export
#' @examples
#' s <- doc_sentiment(doc_read(text = c(
#'   review = "The course was excellent. The room was not good at all."
#' )))
#' s$sentences[, c("text", "score", "label")]
#'
#' # Add domain words to the built-in lexicon
#' lex <- rbind(doc_lexicon("en"), data.frame(word = "peer-reviewed", value = 1))
#' doc_sentiment(doc_example("article.docx"), lexicon = lex)
doc_sentiment <- function(x, lexicon = "builtin", emotions = FALSE,
                          threshold = 0.1, ...) {
  if (!is.numeric(threshold) || length(threshold) != 1L || threshold < 0) {
    stop("`threshold` must be a single non-negative number.", call. = FALSE)
  }
  check_flag(emotions, "emotions")
  tokens <- as_tokens(x, ...)
  lang <- attr(tokens, "language") %||% "en"
  lex <- resolve_lexicon(lexicon, lang)
  t <- as.data.frame(tokens)
  value <- lex$value[match(t$token, lex$word)]
  value[is.na(value)] <- 0
  neg <- t$token %in% valence$negate[[lang]]
  amp <- t$token %in% valence$amplify[[lang]]
  damp <- t$token %in% valence$dampen[[lang]]
  # Intensifiers modify other words and are not opinions themselves.
  value[neg | amp | damp] <- 0
  n <- nrow(t)
  near <- function(flag, k) {
    out <- logical(n)
    for (j in seq_len(min(k, n - 1L))) {
      i <- seq_len(n - j)
      ok <- t$sentence[i] == t$sentence[i + j]
      out[i + j] <- out[i + j] | (flag[i] & ok)
    }
    out
  }
  adj <- value * ifelse(near(amp, 2L), 1.5, 1) * ifelse(near(damp, 2L), 0.5, 1)
  adj <- ifelse(near(neg, 3L), -0.8 * adj, adj)
  # In French the second half of "ne ... pas" follows the verb.
  sid <- factor(t$sentence, unique(t$sentence))
  first <- !duplicated(t$sentence)
  len <- as.integer(table(sid))
  score <- as.numeric(rowsum(adj, sid, reorder = FALSE)) / sqrt(len)
  sentences <- data.frame(
    doc_id = t$doc_id[first], block = t$block[first],
    section = t$section[first], section_title = t$section_title[first],
    sentence = seq_along(len), words = len, score = round(score, 3),
    label = factor(ifelse(score > threshold, "positive",
                          ifelse(score < -threshold, "negative", "neutral")),
                   c("negative", "neutral", "positive")),
    stringsAsFactors = FALSE)
  if (!inherits(x, "doc_tokens")) {
    sentences$text <- sentence_text(x, tokens, first)
  }
  agg <- function(key) {
    rbind_all(lapply(split(sentences, factor(key, unique(key))), function(s) {
      data.frame(doc_id = s$doc_id[1], section_title = s$section_title[1],
                 sentences = nrow(s), mean_score = round(mean(s$score), 3),
                 positive = round(mean(s$label == "positive"), 3),
                 neutral = round(mean(s$label == "neutral"), 3),
                 negative = round(mean(s$label == "negative"), 3),
                 stringsAsFactors = FALSE)
    }))
  }
  summary <- agg(sentences$doc_id)
  summary$section_title <- NULL
  hit <- adj != 0
  words <- if (any(hit)) {
    w <- rowsum(cbind(count = 1, contribution = adj[hit]), t$token[hit])
    w <- data.frame(term = rownames(w), count = as.integer(w[, 1]),
                    contribution = round(w[, 2], 2), stringsAsFactors = FALSE)
    w <- w[order(-abs(w$contribution), w$term), ]
    rownames(w) <- NULL
    w
  } else {
    data.frame(term = character(), count = integer(),
               contribution = numeric(), stringsAsFactors = FALSE)
  }
  structure(list(
    sentences = sentences, summary = summary,
    sections = agg(paste(sentences$doc_id, sentences$section)),
    words = words, emotions = if (emotions) count_emotions(t, lang),
    language = lang), class = "doc_sentiment")
}

sentence_text <- function(x, tokens, first) {
  corpus <- as_corpus(x)
  t <- as.data.frame(tokens)[first, ]
  b <- corpus$blocks
  key <- paste(b$doc_id, b$block)
  # Sentence numbers run over the blocks that were tokenised, in order.
  refs <- any(b$references & key %in% paste(t$doc_id, t$block))
  use <- if (refs || all(b$references)) rep(TRUE, nrow(b)) else !b$references
  s <- unlist(split_sentences(b$text[use], attr(tokens, "language") %||% "en"),
              use.names = FALSE)
  s[t$sentence]
}

resolve_lexicon <- function(lexicon, lang) {
  if (is.data.frame(lexicon)) {
    if (!all(c("word", "value") %in% names(lexicon)) ||
        !is.numeric(lexicon$value)) {
      stop("`lexicon` must have the columns `word` and `value` (numeric).",
           call. = FALSE)
    }
    lexicon$word <- stringi::stri_trans_tolower(as.character(lexicon$word))
    # The last entry wins, so appended words override earlier ones.
    return(lexicon[!duplicated(lexicon$word, fromLast = TRUE), ])
  }
  lexicon <- match.arg(lexicon, c("builtin", "syuzhet", "bing", "afinn", "nrc"))
  if (lexicon == "builtin") {
    if (!lang %in% lexicon_languages) {
      stop("There is no built-in sentiment lexicon for language \"", lang,
           "\". Supply your own through `lexicon`.", call. = FALSE)
    }
    return(doc_lexicon(lang))
  }
  need_pkg("syuzhet", "for this lexicon")
  if (lexicon == "nrc") {
    d <- nrc_dictionary(lang)
    d <- d[d$sentiment %in% c("positive", "negative"), ]
    v <- tapply(ifelse(d$sentiment == "positive", 1, -1), d$word, sum)
    return(data.frame(word = names(v), value = as.numeric(v),
                      stringsAsFactors = FALSE))
  }
  if (lang != "en") {
    stop("The \"", lexicon, "\" lexicon is for English only.", call. = FALSE)
  }
  suppressWarnings(as.data.frame(syuzhet::get_sentiment_dictionary(lexicon)))
}

nrc_dictionary <- function(lang) {
  nm <- tolower(lang_names[lang])
  d <- if (is.na(nm)) NULL else {
    suppressWarnings(as.data.frame(syuzhet::get_sentiment_dictionary(
      "nrc", language = nm)))
  }
  if (is.null(d) || !nrow(d)) {
    stop("The NRC lexicon does not cover this language.", call. = FALSE)
  }
  d
}

count_emotions <- function(t, lang) {
  need_pkg("syuzhet", "to analyse emotions")
  d <- nrc_dictionary(lang)
  emo <- c("anger", "anticipation", "disgust", "fear", "joy", "sadness",
           "surprise", "trust")
  d <- unique(d[d$sentiment %in% emo, c("word", "sentiment")])
  out <- lapply(unique(t$doc_id), function(i) {
    f <- table(t$token[t$doc_id == i])
    n <- vapply(emo, function(e) {
      sum(f[names(f) %in% d$word[d$sentiment == e]])
    }, 1)
    data.frame(doc_id = i, emotion = emo, count = as.integer(n),
               share = round(n / max(1, sum(n)), 3), stringsAsFactors = FALSE)
  })
  rbind_all(out)
}

#' @export
print.doc_sentiment <- function(x, ...) {
  cat("<doc_sentiment> ", nrow(x$sentences), " sentences\n", sep = "")
  print(x$summary, row.names = FALSE)
  if (nrow(x$words)) {
    p <- x$words$term[x$words$contribution > 0]
    q <- x$words$term[x$words$contribution < 0]
    cat("Positive:", paste(utils::head(p, 8), collapse = ", "), "\n")
    cat("Negative:", paste(utils::head(q, 8), collapse = ", "), "\n")
  }
  invisible(x)
}
