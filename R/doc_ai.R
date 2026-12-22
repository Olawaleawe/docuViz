#' Ask questions about a document
#'
#' Finds the passages that best match a question and, if you supply a
#' language model, asks it to answer from those passages only.
#'
#' Without a model, nothing leaves your computer and the matching passages
#' are returned. Matching is by shared words weighted by how rare they are,
#' so use words you expect in the document.
#'
#' @section Language models:
#' `model` is either a function that takes one prompt (a string) and returns
#' the reply (a string), or an object with a `chat()` method such as the chat
#' objects of the 'ellmer' package, for example
#' `model = ellmer::chat_openai()`. docuViz has no built-in provider and
#' stores no keys. If the model runs on a remote service, the passages in the
#' prompt are sent to that service, so check that you may share the document.
#' Models make mistakes: verify answers against the cited passages.
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param question A single question.
#' @param n Number of passages to use.
#' @param model `NULL`, or a language model as described below.
#' @param language A two-letter language code or `"auto"`.
#'
#' @return A list of class `doc_answer` with `question`, `answer` (`NULL`
#'   without a model) and `passages`, a data frame with the columns `doc_id`,
#'   `section_title`, `page`, `text` and `score`.
#' @export
#' @examples
#' path <- doc_example("article.docx")
#' doc_ask(path, "How should uncertainty be shown in charts?", n = 2)
#'
#' # Any function can act as the model
#' echo <- function(prompt) paste("The prompt has", nchar(prompt), "characters.")
#' doc_ask(path, "What is statistical literacy?", n = 1, model = echo)$answer
doc_ask <- function(x, question, n = 4, model = NULL, language = "auto") {
  if (!is.character(question) || length(question) != 1L || is.na(question) ||
      !nzchar(question)) {
    stop("`question` must be a single non-empty string.", call. = FALSE)
  }
  n <- check_count(n, "n")
  model <- as_model(model)
  corpus <- need_text(as_corpus(x))
  language <- resolve_language(corpus, language)
  b <- corpus$blocks
  b <- b[b$kind == "paragraph" & !b$references, , drop = FALSE]
  sw <- get_stopwords(language)
  prep <- function(t) {
    lapply(extract_words(t, language), function(w) {
      w <- w[!w %in% sw]
      if (has_pkg("SnowballC") && tolower(lang_names[language]) %in%
          SnowballC::getStemLanguages()) {
        w <- SnowballC::wordStem(w, tolower(lang_names[language]))
      }
      w
    })
  }
  # Section titles help to match short paragraphs.
  p <- prep(paste(b$section_title, b$text, sep = ". "))
  q <- unique(prep(question)[[1]])
  score <- numeric(nrow(b))
  if (length(q) && nrow(b)) {
    # Okapi BM25
    len <- lengths(p)
    tf <- vapply(q, function(w) vapply(p, function(v) sum(v == w), 1),
                 numeric(length(p)))
    tf <- matrix(tf, nrow = length(p))
    df <- colSums(tf > 0)
    idf <- log(1 + (length(p) - df + 0.5) / (df + 0.5))
    norm <- 1.2 * (0.25 + 0.75 * len / max(mean(len), 1))
    score <- as.numeric((tf * 2.2 / (tf + norm)) %*% idf)
  }
  i <- order(-score)
  i <- i[score[i] > 0]
  i <- i[seq_len(min(n, length(i)))]
  pas <- data.frame(b[i, c("doc_id", "section_title", "page", "text")],
                    score = round(score[i], 3), stringsAsFactors = FALSE)
  rownames(pas) <- NULL
  answer <- NULL
  if (!is.null(model)) {
    answer <- if (!nrow(pas)) {
      "The document has no passage that matches this question."
    } else {
      model(paste0(
        "Answer the question using only the numbered passages below. Cite ",
        "passages as [1], [2]. If they do not contain the answer, say so.\n\n",
        paste0("[", seq_len(nrow(pas)), "] ", pas$text, collapse = "\n\n"),
        "\n\nQuestion: ", question))
    }
  }
  structure(list(question = question, answer = answer, passages = pas),
            class = "doc_answer")
}

as_model <- function(model) {
  if (is.null(model)) return(NULL)
  if (!is.function(model)) {
    chat <- tryCatch(model$chat, error = function(e) NULL)
    if (!is.function(chat)) {
      stop("`model` must be a function, or an object with a chat() method.",
           call. = FALSE)
    }
    model <- chat
  }
  function(prompt) {
    out <- model(prompt)
    paste(as.character(out), collapse = "\n")
  }
}

#' @export
print.doc_answer <- function(x, ...) {
  cat("Question:", x$question, "\n\n")
  if (!is.null(x$answer)) {
    cat(strwrap(x$answer, 78), sep = "\n")
    cat("\n")
  }
  if (!nrow(x$passages)) {
    cat("No matching passages.\n")
    return(invisible(x))
  }
  for (i in seq_len(nrow(x$passages))) {
    cat("[", i, "] ", x$passages$section_title[i], "\n", sep = "")
    cat(strwrap(truncate_text(x$passages$text[i], 400), 76, indent = 4,
                exdent = 4), sep = "\n")
  }
  invisible(x)
}

#' Interpret a document with a language model
#'
#' Builds a prompt for a common reading task and sends it to a language model
#' that you supply. Without a model the prompt itself is returned, so you can
#' read it or paste it into a tool of your choice.
#'
#' Long documents are shortened to `max_words` by keeping their most central
#' sentences, found with [doc_summary()].
#'
#' @inheritSection doc_ask Language models
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param task `"summary"`, `"questions"` (research questions), `"findings"`
#'   or `"themes"` (interprets the topics found by [doc_topics()]).
#' @param model `NULL`, or a language model as described below.
#' @param max_words Longest extract of the document to include.
#'
#' @return A string: the reply of the model, or the prompt if `model` is
#'   `NULL`.
#' @export
#' @examples
#' prompt <- doc_ai(doc_example("article.docx"), "findings", max_words = 100)
#' cat(substr(prompt, 1, 300))
#'
#' # Any function that turns a prompt into a reply can act as the model
#' model <- function(prompt) "A reply would appear here."
#' doc_ai(doc_example("article.docx"), "summary", model = model)
doc_ai <- function(x, task = c("summary", "questions", "findings", "themes"),
                   model = NULL, max_words = 3000) {
  task <- match.arg(task)
  max_words <- check_count(max_words, "max_words", 20)
  model <- as_model(model)
  corpus <- need_text(as_corpus(x))
  b <- corpus$blocks
  body <- paste(b$text[!b$references], collapse = "\n\n")
  if (count_words(body) > max_words) {
    s <- doc_summary(corpus, n = max(3, max_words %/% 20))
    s <- s[order(-s$score), ]
    s <- s[cumsum(count_words(s$text)) <= max_words, , drop = FALSE]
    s <- s[order(as.integer(rownames(s))), ]
    body <- paste(s$text, collapse = "\n")
  }
  ask <- switch(
    task,
    summary = "Summarise the document in one paragraph for a general reader.",
    questions = "List the research questions or aims that the document states.",
    findings = "List the main findings, each with the evidence given for it.",
    themes = {
      t <- if (inherits(x, "docuviz") && !is.null(x$topics)) x$topics else {
        doc_topics(corpus)
      }
      paste0("A topic model found these word groups:\n", paste(vapply(
        t$topics$topic, function(i) {
          paste0(i, ". ", paste(t$terms$term[t$terms$topic == i],
                                collapse = ", "))
        }, ""), collapse = "\n"),
        "\nGive each group a short name and explain it in one sentence.")
    })
  prompt <- paste0(ask, " Use only the text below and do not add facts.\n\n",
                   "Document:\n", body)
  if (is.null(model)) prompt else model(prompt)
}
