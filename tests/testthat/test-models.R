art <- doc_example("article.docx")

two_themes <- function() {
  a <- "The river water level and the rain fill the lake with fresh water."
  b <- "The school teacher gives each student a book for the lesson at school."
  doc_read(text = c(paste(rep(a, 20), collapse = " "),
                    paste(rep(b, 20), collapse = " ")))
}

test_that("NMF separates obvious themes", {
  t <- doc_topics(two_themes(), k = 2, language = "en")
  top <- split(t$terms$term, t$terms$topic)
  river <- which(vapply(top, function(v) "river" %in% v, NA))
  expect_length(river, 1)
  expect_false("school" %in% top[[river]])
  p <- t$passages
  expect_equal(as.numeric(tapply(p$share, p$passage, sum)),
               rep(1, length(unique(p$passage))), tolerance = 0.001)
  expect_equal(sum(t$topics$share), 1, tolerance = 0.01)
})

test_that("topic models are reproducible and leave the RNG alone", {
  set.seed(42)
  before <- .Random.seed
  a <- doc_topics(art, k = 3)
  expect_identical(.Random.seed, before)
  b <- doc_topics(art, k = 3)
  expect_equal(a, b)
  expect_gte(doc_topics(art)$k, 2)
  expect_error(doc_topics(doc_read(text = "Too short.")), "too short")
  expect_error(doc_topics(art, k = 500), "at most")
})

test_that("optional topic models run", {
  skip_on_cran()
  skip_if_not_installed("topicmodels")
  skip_if_not_installed("slam")
  t <- doc_topics(two_themes(), k = 2, method = "lda", language = "en")
  expect_equal(t$k, 2)
  skip_if_not_installed("stm")
  s <- doc_topics(art, k = 3, method = "stm")
  expect_equal(nrow(s$topics), 3)
})

test_that("sentiment handles negation, strength and language", {
  s <- doc_sentiment(doc_read(text = paste(
    "The book is good. The book is very good. The book is not good.",
    "The book is here.")), language = "en")$sentences
  expect_equal(as.character(s$label),
               c("positive", "positive", "negative", "neutral"))
  expect_gt(s$score[2], s$score[1])
  expect_equal(s$score[1], 1 / sqrt(4))
  expect_equal(s$text[4], "The book is here.")
  pt <- doc_sentiment(doc_read(text = "O livro \u00e9 excelente e muito \u00fatil para todos n\u00f3s."))
  expect_equal(as.character(pt$sentences$label), "positive")
  expect_error(doc_sentiment(art, language = "sv"), "no built-in")
})

test_that("lexicons are valid and can be replaced", {
  for (l in c("en", "pt", "fr", "es", "de")) {
    x <- doc_lexicon(l)
    expect_false(anyDuplicated(x$word) > 0)
    expect_true(all(x$value != 0))
    expect_gt(nrow(x), 300)
  }
  own <- data.frame(word = c("chart", "chart"), value = c(1, 5))
  w <- doc_sentiment(art, lexicon = own)$words
  expect_equal(w$term, "chart")
  expect_equal(w$contribution, 5 * w$count)
  expect_error(doc_sentiment(art, lexicon = data.frame(a = 1)), "columns")
})

test_that("external lexicons and emotions work", {
  skip_if_not_installed("syuzhet")
  s <- doc_sentiment(art, lexicon = "bing", emotions = TRUE)
  expect_equal(nrow(s$emotions), 8)
  expect_gt(nrow(s$words), 5)
})

test_that("sentence text stays aligned when references are included", {
  s <- doc_sentiment(art, references = TRUE)$sentences
  i <- grep("Blei, D", s$text)
  expect_equal(s$section_title[i[1]], "References")
})

test_that("networks count shared sentences", {
  x <- doc_read(text = "Red apple fell. Red apple grew. Green apple fell.")
  n <- doc_network(x, min_count = 1, language = "en")
  e <- n$edges
  key <- paste(pmin(e$from, e$to), pmax(e$from, e$to))
  expect_equal(e$count[key == "apple red"], 2)
  expect_equal(e$count[key == "apple fell"], 2)
  j <- doc_network(x, min_count = 1, measure = "jaccard", language = "en")
  je <- j$edges
  jk <- paste(pmin(je$from, je$to), pmax(je$from, je$to))
  expect_equal(je$weight[jk == "apple red"], round(2 / 3, 4))
  expect_s3_class(doc_network(art, context = 3), "doc_network")
  expect_true(all(doc_network(art, measure = "npmi")$edges$weight > 0))
  expect_equal(nrow(doc_network(x, min_count = 99, language = "en")$edges), 0)
  expect_error(doc_network(art, context = 3, measure = "npmi"), "needs")
})

test_that("comparison finds similar documents and distinctive words", {
  x <- doc_read(text = c(
    a = "Water flows down the river. Water fills the lake.",
    b = "Water fills the river and the lake.",
    c = "Teachers write lessons. Teachers mark tests for schools.",
    d = "Schools need teachers and lessons."))
  cmp <- doc_compare(x, clusters = 2, language = "en")
  s <- cmp$similarity
  expect_equal(unname(diag(s)), rep(1, 4))
  expect_true(isSymmetric(s))
  expect_gt(s["a", "b"], s["a", "c"])
  cl <- cmp$groups$cluster
  expect_equal(cl[1], cl[2])
  expect_false(cl[1] == cl[3])
  expect_true("teachers" %in%
                cmp$distinctive$term[cmp$distinctive$group == "c"])
  expect_error(doc_compare(doc_read(text = "One text.")), "At least two")
})

test_that("log-likelihood matches the textbook formula", {
  x <- doc_read(text = c(a = "cat cat cat dog", b = "cat dog dog dog bird"))
  d <- doc_compare(x, language = "en")$distinctive
  e1 <- 4 * 4 / 9
  e2 <- 5 * 4 / 9
  g2 <- 2 * (3 * log(3 / e1) + 1 * log(1 / e2))
  expect_equal(d$g2[d$group == "a" & d$term == "cat"], round(g2, 2))
})

test_that("tables are profiled", {
  d <- doc_tables(doc_example("survey.csv"))[[1]]
  ty <- setNames(d$columns$type, d$columns$column)
  expect_equal(ty[["id"]], "identifier")
  expect_equal(ty[["date"]], "date")
  expect_equal(ty[["country"]], "categorical")
  expect_equal(ty[["test_score"]], "numeric")
  expect_equal(ty[["comment"]], "text")
  raw <- utils::read.csv(doc_example("survey.csv"))
  row <- d$columns[d$columns$column == "hours_per_week", ]
  expect_equal(row$mean, mean(raw$hours_per_week, na.rm = TRUE))
  expect_equal(row$missing, sum(is.na(raw$hours_per_week)))
  expect_equal(d$correlation["confidence", "test_score"],
               cor(raw$confidence, raw$test_score))
  expect_error(doc_tables(doc_example("notes.md")), "no tables")
})
