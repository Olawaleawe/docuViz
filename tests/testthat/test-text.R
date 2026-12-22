art <- doc_example("article.docx")

test_that("tokens carry position, stopwords and phrase breaks", {
  t <- doc_clean(doc_read(text = "The cat's 3 toys, red balls (new) aren't bad."),
                 language = "en")
  expect_equal(t$token, c("the", "cat", "toys", "red", "balls", "new",
                          "aren't", "bad"))
  expect_true(t$stopword[1])
  # A comma, a bracket or a removed number breaks a phrase.
  n <- doc_ngrams(t, 2, min_count = 1)
  expect_equal(n$term, "red balls")
  s <- doc_clean(doc_read(text = "Smith et al. (2020) agree. We do too."))
  expect_equal(max(s$sentence), 2)
})

test_that("stopword options work", {
  a <- doc_clean(art, extra_stopwords = "Data", keep_words = "the")
  expect_true(all(a$stopword[a$token == "data"]))
  expect_false(any(a$stopword[a$token == "the"]))
  expect_false("jordan" %in% doc_clean(art)$token)
  expect_true("jordan" %in% doc_clean(art, references = TRUE)$token)
})

test_that("languages are detected", {
  tx <- c(en = "This is the text that we have written for the test and it is good",
          pt = "Este \u00e9 o texto que n\u00f3s escrevemos para o teste e ele \u00e9 muito bom",
          fr = "Ceci est le texte que nous avons \u00e9crit pour le test et il est bon",
          es = "Este es el texto que hemos escrito para la prueba y es muy bueno",
          de = "Das ist der Text, den wir f\u00fcr den Test geschrieben haben, und er ist gut")
  for (l in names(tx)) {
    expect_equal(attr(doc_clean(doc_read(text = tx[[l]])), "language"), l)
  }
  expect_error(doc_clean(art, language = "xx"), "Unknown language")
})

test_that("stems are grouped", {
  skip_if_not_installed("SnowballC")
  t <- doc_clean(doc_read(text = "Models model models."), stem = TRUE,
                 language = "en")
  expect_equal(unique(t$token), "models")
})

test_that("frequencies and n-grams are counted", {
  x <- doc_read(text = "Red cars pass. Red cars stop. Blue cars pass.")
  f <- doc_frequency(x, language = "en")
  expect_equal(f$count[f$term == "cars"], 3)
  expect_equal(f$per_1000[f$term == "cars"], round(3000 / 9, 2))
  n <- doc_ngrams(x, 2, language = "en")
  expect_equal(n$term[1:2], c("cars pass", "red cars"))
  expect_equal(sum(doc_frequency(x, top = Inf, language = "en")$count), 9)
  g <- doc_frequency(art, by = "section", top = 3)
  expect_true(all(table(g$group) <= 3))
})

test_that("statistics match hand calculation", {
  s <- doc_statistics(doc_read(text = "The cat sat. The dog sat down."),
                      language = "en")
  expect_equal(s$words, 7)
  expect_equal(s$sentences, 2)
  expect_equal(s$ttr, round(5 / 7, 3))
  expect_equal(s$syllables_per_word, 1)
  expect_equal(s$reading_ease, round(206.835 - 1.015 * 3.5 - 84.6, 1))
  pt <- doc_statistics(doc_example("resumo.txt"))
  expect_true(is.na(pt$smog))
  expect_false(is.na(pt$reading_ease))
})

test_that("syllable estimates are close for common words", {
  w <- c(data = 2, make = 1, table = 2, statistics = 3, uncertainty = 4,
         walked = 1, wanted = 2, houses = 2, being = 1)
  got <- docuViz:::count_syllables(names(w), "en")
  expect_lte(sum(abs(got - w)), 2)
})

test_that("moving type-token ratio equals the direct calculation", {
  w <- rep(c("a", "b", "c", "d", "a", "e"), length.out = 250)
  direct <- mean(vapply(1:151, function(i) {
    length(unique(w[i:(i + 99)])) / 100
  }, 1))
  expect_equal(docuViz:::moving_ttr(w), direct)
})

test_that("keywords come from each method", {
  t <- doc_clean(art)
  for (m in c("tfidf", "rake", "textrank", "frequency")) {
    k <- doc_keywords(t, m, top = 5)
    expect_named(k, c("group", "rank", "term", "count", "score"))
    expect_gt(nrow(k), 0)
  }
  r <- doc_keywords(doc_read(text = paste(
    "Topic models are useful. Topic models of the text are new.")), "rake",
    language = "en")
  expect_equal(r$term[1], "topic models")
})

test_that("context and years are found", {
  k <- doc_context(art, "confidence intervals")
  expect_equal(nrow(k), 1)
  expect_equal(k$match, "confidence intervals")
  expect_equal(nrow(doc_context(art, "zebra")), 0)
  expect_equal(nrow(doc_context(art, "chart(s?)", regex = TRUE)) > 5, TRUE)
  y <- doc_timeline(doc_read(text = "In 1999 and 2001, 1999 again; 3000 no. 1,999 no."))
  expect_equal(y$year, c(1999, 2001))
  expect_equal(y$count, c(2, 1))
})

test_that("references and citations are extracted", {
  for (f in c("article.docx", "article.pdf")) {
    r <- doc_references(doc_example(f))
    expect_equal(r$references$year, c(2003, 1984, 2002, 1999))
    expect_equal(sum(!is.na(r$references$doi)), 3)
    expect_setequal(r$citations$citation, c(
      "Blei et al. (2003)", "Cleveland and McGill (1984)", "Gal (2002)",
      "Wild and Pfannkuch (1999)"))
  }
})

test_that("summaries quote sentences from the text", {
  s <- doc_summary(art, n = 3)
  expect_equal(nrow(s), 3)
  tx <- doc_extract(art, "text")
  expect_true(all(vapply(s$text, grepl, NA, x = tx, fixed = TRUE)))
  q <- doc_summary(art, n = 9, focus = "questions")
  expect_true(any(grepl("\\?$", q$text)))
  expect_equal(nrow(doc_summary(doc_read(text = "Short words only here."),
                                focus = "findings")), 0)
})

test_that("questions return matching passages", {
  a <- doc_ask(art, "How is uncertainty communicated with intervals?", n = 2)
  expect_match(a$passages$section_title[1], "Uncertainty")
  expect_null(a$answer)
  b <- doc_ask(art, "What about intervals?", model = function(p) {
    expect_match(p, "[1]", fixed = TRUE)
    "ok"
  })
  expect_equal(b$answer, "ok")
  chat <- new.env()
  chat$chat <- function(prompt) "from object"
  expect_equal(doc_ai(art, "summary", model = chat), "from object")
  expect_match(doc_ai(art, "themes"), "word groups")
  expect_lt(docuViz:::count_words(doc_ai(art, "summary", max_words = 100)), 160)
  expect_equal(nrow(doc_ask(art, "zebra xylophone")$passages), 0)
  expect_error(doc_ask(art, "x", model = 1), "must be a function")
})
