#' Analyse a document
#'
#' Runs the complete analysis: profile, text statistics, frequencies, phrases,
#' keywords, topics, sentiment, word network, key sentences, references,
#' years, comparison and data summaries. Parts that do not apply to a
#' document, such as topics for a very short text, are skipped and listed in
#' `notes`.
#'
#' @param x File paths, a directory, a web address, a data frame, or the
#'   result of [doc_read()].
#' @param language A two-letter language code or `"auto"`.
#' @param topics Number of topics, `"auto"`, or `FALSE` to skip topic
#'   modelling.
#' @param topic_method Passed to [doc_topics()] as `method`.
#' @param lexicon,emotions Passed to [doc_sentiment()].
#' @param extra_stopwords,stem Passed to [doc_clean()].
#' @param seed Seed for the topic model.
#' @param quiet Suppress progress messages?
#' @param ... Passed to [doc_read()], for example `ocr_language`.
#'
#' @return An object of class `docuviz`: a list with the elements `corpus`,
#'   `tokens`, `language`, `profile`, `statistics`, `frequency`, `phrases`,
#'   `keywords`, `topics`, `sentiment`, `network`, `summary`, `references`,
#'   `timeline`, `comparison`, `data`, `custom` and `notes`. Elements that do
#'   not apply are `NULL`.
#' @seealso [doc_visualise()], [doc_report()] and [doc_dashboard()] for what
#'   to do next.
#' @export
#' @examples
#' res <- doc_analyse(doc_example("article.docx"), topics = 3)
#' res
#' summary(res)
doc_analyse <- function(x, language = "auto", topics = "auto",
                        topic_method = "nmf", lexicon = "builtin",
                        emotions = FALSE, extra_stopwords = NULL,
                        stem = FALSE, seed = 1, quiet = TRUE, ...) {
  check_flag(quiet, "quiet")
  say <- function(...) if (!quiet) message(...)
  corpus <- if (inherits(x, "doc_corpus")) x else {
    if (inherits(x, "docuviz")) x$corpus else {
      say("Reading ", if (is.character(x)) {
        paste(utils::head(basename(x), 3), collapse = ", ")
      } else {
        "data"
      })
      doc_read(x, ...)
    }
  }
  notes <- character()
  attempt <- function(label, expr) {
    say("  ", label)
    withCallingHandlers(
      tryCatch(expr, error = function(e) {
        notes <<- c(notes, paste0(label, " skipped: ", conditionMessage(e)))
        NULL
      }),
      warning = function(w) {
        notes <<- c(notes, paste0(label, ": ", conditionMessage(w)))
        invokeRestart("muffleWarning")
      })
  }
  out <- list(corpus = corpus, tokens = NULL, language = NA_character_,
              profile = doc_profile(corpus))
  slots <- c("statistics", "frequency", "phrases", "keywords", "topics",
             "sentiment", "network", "summary", "references", "timeline",
             "comparison", "data", "custom")
  out[slots] <- list(NULL)
  if (nrow(corpus$blocks)) {
    # A bad setting is the user's to fix, so it is not caught here.
    tokens <- doc_clean(corpus, language = language,
                        extra_stopwords = extra_stopwords, stem = stem)
    out$tokens <- tokens
    out$language <- attr(tokens, "language")
    put <- function(name, label, expr) {
      v <- attempt(label, expr)
      if (!is.null(v)) out[[name]] <<- v
    }
    if (any(!tokens$stopword)) {
      put("statistics", "Text statistics", doc_statistics(tokens))
      put("frequency", "Word frequencies", doc_frequency(tokens, top = 100))
      put("phrases", "Phrases", {
        p2 <- doc_ngrams(tokens, 2, top = 30)
        p3 <- doc_ngrams(tokens, 3, top = 15)
        data.frame(n = rep(2:3, c(nrow(p2), nrow(p3))), rbind(p2, p3))
      })
      put("keywords", "Keywords", list(
        rake = doc_keywords(tokens, "rake", top = 25),
        textrank = doc_keywords(tokens, "textrank", top = 25),
        tfidf = doc_keywords(tokens, "tfidf", top = 10)))
      if (!isFALSE(topics)) {
        put("topics", "Topics", doc_topics(tokens, k = topics,
                                           method = topic_method, seed = seed))
      }
      put("sentiment", "Sentiment", {
        s <- doc_sentiment(tokens, lexicon = lexicon, emotions = emotions)
        s$sentences$text <- sentence_text(corpus, tokens,
                                          !duplicated(tokens$sentence))
        s
      })
      put("network", "Word network", doc_network(tokens))
      put("summary", "Key sentences", doc_summary(corpus, language =
                                                    out$language))
      put("timeline", "Years", doc_timeline(corpus))
      put("comparison", "Comparison", doc_compare(tokens))
    } else {
      notes <- c(notes, "The text contains only stopwords.")
    }
    put("references", "References", doc_references(corpus))
  }
  if (length(corpus$tables)) {
    out$data <- attempt("Data tables", doc_tables(corpus))
  }
  out$notes <- notes
  out <- structure(out, class = "docuviz")
  for (nm in names(registry$analysis)) {
    v <- attempt(paste("Custom analysis", nm), registry$analysis[[nm]](out))
    if (!is.null(v)) out$custom[[nm]] <- v
  }
  out$notes <- notes
  out
}

#' @rdname doc_analyse
#' @export
doc_analyze <- doc_analyse

as_docuviz <- function(x, ...) {
  if (inherits(x, "docuviz")) x else doc_analyse(x, ...)
}

#' @export
print.docuviz <- function(x, ...) {
  d <- x$corpus$documents
  cat("<docuviz> ", if (nrow(d) == 1) d$doc_id else paste(nrow(d),
                                                          "documents"),
      "\n", sep = "")
  cat(paste0("  ", key_facts(x)), sep = "\n")
  if (length(x$notes)) {
    cat("Notes:\n")
    cat(paste0("  - ", x$notes), sep = "\n")
  }
  invisible(x)
}

#' @export
summary.docuviz <- function(object, ...) {
  out <- list(facts = key_facts(object), sentences = object$summary$text)
  structure(out, class = "summary.docuviz")
}

#' @export
print.summary.docuviz <- function(x, ...) {
  cat(paste0("- ", x$facts), sep = "\n")
  if (length(x$sentences)) {
    cat("\nKey sentences:\n")
    for (s in x$sentences) cat(strwrap(s, 78, initial = "  * ",
                                       prefix = "    "), sep = "\n")
  }
  invisible(x)
}

# Plain-language statements about the results, used by print() and reports.
key_facts <- function(x) {
  p <- x$profile
  out <- character()
  plural <- function(n, one, many = paste0(one, "s")) {
    paste(fmt_num(n), if (n == 1) one else many)
  }
  if (sum(p$words) > 0) {
    lang <- unname(lang_names[x$language])
    out <- c(out, sprintf(
      "%s in %s and %s (about %s to read), language: %s.",
      plural(sum(p$words), "word"), plural(sum(p$sentences), "sentence"),
      plural(sum(p$paragraphs), "paragraph"),
      plural(max(1, round(sum(p$reading_minutes))), "minute"),
      if (length(lang) && !is.na(lang)) lang else x$language))
  }
  s <- x$statistics
  if (!is.null(s) && nrow(s) == 1L && !is.na(s$reading_ease) &&
      s$words >= 100) {
    out <- c(out, sprintf(
      "Reading ease %s (%s), with %s words per sentence on average.",
      fmt_num(s$reading_ease, 0), ease_label(s$reading_ease),
      fmt_num(s$words_per_sentence, 1)))
  }
  if (!is.null(x$frequency) && nrow(x$frequency)) {
    out <- c(out, paste0("Most frequent words: ", paste(utils::head(
      x$frequency$term, 5), collapse = ", "), "."))
  }
  if (!is.null(x$topics)) {
    t <- x$topics$topics
    out <- c(out, sprintf("%d topics; the largest covers %.0f%% of the text (%s).",
                          nrow(t), 100 * t$share[1], t$label[1]))
  }
  if (!is.null(x$sentiment)) {
    n <- table(x$sentiment$sentences$label)
    out <- c(out, sprintf(
      "%.0f%% of sentences are positive, %.0f%% neutral and %.0f%% negative.",
      100 * n[["positive"]] / sum(n), 100 * n[["neutral"]] / sum(n),
      100 * n[["negative"]] / sum(n)))
  }
  if (!is.null(x$comparison) && x$comparison$by == "document" &&
      nrow(x$comparison$similarity) > 2L) {
    m <- x$comparison$similarity
    m[!upper.tri(m)] <- -1
    i <- which(m == max(m), arr.ind = TRUE)[1, ]
    out <- c(out, sprintf("Most similar documents: %s and %s (%.2f).",
                          rownames(m)[i[1]], rownames(m)[i[2]], max(m)))
  }
  if (!is.null(x$references) && nrow(x$references$references)) {
    out <- c(out, sprintf("%s in the reference list.", plural(
      nrow(x$references$references), "entry", "entries")))
  }
  if (!is.null(x$data)) {
    n <- length(x$data)
    rows <- vapply(x$data, function(t) nrow(t$data), 1L)
    out <- c(out, if (n == 1L) {
      sprintf("One table with %s and %s.", plural(rows, "row"),
              plural(ncol(x$data[[1]]$data), "column"))
    } else {
      sprintf("%d tables with %s in total.", n, plural(sum(rows), "row"))
    })
  }
  if (!length(out)) out <- "Nothing to report."
  out
}

ease_label <- function(v) {
  as.character(cut(v, c(-Inf, 30, 50, 60, 70, 80, Inf),
                   c("very difficult", "difficult", "fairly difficult",
                     "standard", "fairly easy", "easy")))
}
