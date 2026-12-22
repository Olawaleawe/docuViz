res <- doc_analyse(doc_example("article.docx"), topics = 3)
survey <- doc_analyse(doc_example("survey.csv"), topics = FALSE)

draw <- function(p) {
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  on.exit({
    grDevices::dev.off()
    unlink(f)
  })
  print(p)
  TRUE
}

test_that("the full analysis runs without notes", {
  expect_s3_class(res, "docuviz")
  expect_length(res$notes, 0)
  expect_output(print(res), "Most frequent words: data")
  expect_output(print(summary(res)), "Key sentences")
  expect_s3_class(doc_analyze(survey$corpus, topics = FALSE), "docuviz")
})

test_that("short and odd inputs do not fail", {
  one <- doc_analyse(doc_read(text = "Hello."))
  expect_s3_class(one, "docuviz")
  expect_gt(length(one$notes), 0)
  sw <- doc_analyse(doc_read(text = "the and of"))
  expect_match(sw$notes, "only stopwords")
  expect_warning(em <- doc_analyse(doc_read(text = "")), "No text")
  expect_output(print(em), "Nothing to report")
  num <- doc_analyse(data.frame(a = 1:12, b = (1:12)^2))
  expect_null(num$tokens)
  expect_s3_class(doc_visualise(num), "doc_plots")
  ja <- doc_analyse(doc_read(text = "\u3053\u308c\u306f\u672c\u3067\u3059\u3002\u672c\u306f\u9762\u767d\u3044\u3002"))
  expect_true("\u672c" %in% ja$frequency$term)
})

test_that("all plots can be built and drawn", {
  p <- doc_visualise(res)
  expect_true(all(c("frequency", "wordcloud", "topics", "network",
                    "similarity", "data_numeric") %in% names(p)))
  expect_true(draw(p))
  skip_on_cran()
  q <- doc_visualise(survey)
  expect_true(all(c("data_categories", "data_correlation", "data_trend",
                    "data_missing") %in% names(q)))
  expect_true(draw(q))
})

test_that("unsuitable plot requests are explained", {
  expect_error(doc_visualise(res, "nope"), "Unknown plot")
  expect_error(doc_visualise(res, "emotions"), "does not apply")
})

test_that("word clouds never overlap or leave the panel", {
  set.seed(1)
  len <- sort(runif(60, 5, 30), decreasing = TRUE)
  high <- len / 5
  turn <- rep(c(FALSE, FALSE, TRUE), 20)
  for (s in c("circle", "heart", "star", "square")) {
    p <- docuViz:::place_words(len, high, turn, 260, 260, s)
    expect_false(is.null(p))
    w <- ifelse(turn, high, len) / 2
    h <- ifelse(turn, len, high) / 2
    expect_true(all(abs(p$x) + w <= 130 & abs(p$y) + h <= 130))
    dx <- abs(outer(p$x, p$x, "-")) >= outer(w, w, "+")
    dy <- abs(outer(p$y, p$y, "-")) >= outer(h, h, "+")
    expect_true(all((dx | dy)[upper.tri(dx)]))
  }
  expect_null(docuViz:::place_words(len * 10, high * 10, turn, 50, 50,
                                    "circle"))
})

test_that("word cloud options work", {
  expect_true(draw(doc_wordcloud(res, by = "topic", top = 5)))
  skip_on_cran()
  expect_true(draw(doc_wordcloud(res, by = "section", weight = "tfidf",
                                 top = 10, rotate = 0.3)))
  expect_true(draw(doc_wordcloud(res, phrases = TRUE, top = 10,
                                 shape = "triangle")))
  expect_error(doc_wordcloud(res, rotate = 2), "between 0 and 1")
  skip_if_not_installed("wordcloud2")
  expect_s3_class(doc_wordcloud(res, interactive = TRUE), "htmlwidget")
})

test_that("interactive plots are returned", {
  skip_on_cran()
  skip_if_not_installed("plotly")
  p <- doc_visualise(res, c("frequency", "network", "topics"),
                     interactive = TRUE)
  expect_true(all(vapply(p, inherits, NA, "plotly")))
})

test_that("plots are saved only where asked", {
  expect_error(doc_save_plots(doc_visualise(res, "lengths")), "directory")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  f <- doc_save_plots(doc_visualise(res, c("lengths", "phrases")), d, dpi = 50)
  expect_true(all(file.exists(f)))
})

test_that("HTML reports are complete and self-contained", {
  f <- doc_report(res, dpi = 40, open = FALSE, title = "A <b> & C",
                  sections = c("overview", "topics", "references"))
  on.exit(unlink(f))
  h <- xml2::read_html(f)
  expect_equal(xml2::xml_text(xml2::xml_find_first(h, "//h1")), "A <b> & C")
  src <- xml2::xml_attr(xml2::xml_find_all(h, "//img"), "src")
  expect_true(length(src) > 0 && all(startsWith(src, "data:image/png")))
  id <- xml2::xml_attr(xml2::xml_find_all(h, "//section"), "id")
  link <- sub("#", "", xml2::xml_attr(xml2::xml_find_all(h, "//nav//a"),
                                      "href"))
  expect_equal(id, link)
  expect_true("references" %in% id)
})

test_that("base64 encoding is correct", {
  f <- tempfile()
  on.exit(unlink(f))
  for (s in c("Man", "Ma", "M", "any carnal pleasure")) {
    writeBin(charToRaw(s), f)
    want <- c(Man = "TWFu", Ma = "TWE=", M = "TQ==",
              `any carnal pleasure` = "YW55IGNhcm5hbCBwbGVhc3VyZQ==")[[s]]
    expect_equal(docuViz:::base64_file(f), want)
  }
})

test_that("other report formats are written", {
  f <- doc_report(survey, format = "pdf", open = FALSE,
                  sections = c("overview", "data"))
  expect_gt(pdftools::pdf_info(f)$pages, 1)
  unlink(f)
  skip_on_cran()
  skip_if_not_installed("officer")
  for (e in c("docx", "pptx")) {
    f <- doc_report(res, format = e, dpi = 40, open = FALSE,
                    sections = c("overview", "topics"))
    expect_gt(nrow(doc_read(f)$blocks), 3)
    unlink(f)
  }
})

test_that("report arguments are checked", {
  expect_error(doc_report(res, "report.xyz"), "must end in")
  expect_error(doc_report(res, "report.pdf", format = "html"), "does not match")
  expect_error(doc_report(res, file.path(tempdir(), "no", "r.html")),
               "does not exist")
})

test_that("doc_auto writes to the folder it reports", {
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  out <- doc_auto(doc_example("notes.md"), output_dir = d, quiet = TRUE,
                  open = FALSE, topics = FALSE)
  expect_equal(basename(out$files), "notes_report.html")
  expect_true(all(file.exists(out$files)))
  expect_s3_class(out$plots, "doc_plots")
})

test_that("extensions are used and removed", {
  doc_register("reader", ".abc", function(path) c("First part.", "Second."))
  doc_register("analysis", "n", function(x) nrow(x$corpus$blocks))
  doc_register("plot", "mine", function(x) {
    ggplot2::ggplot() + ggplot2::labs(title = x$custom$n)
  })
  on.exit({
    doc_unregister("reader", "abc")
    doc_unregister("analysis", "n")
    doc_unregister("plot", "mine")
  })
  f <- tempfile(fileext = ".abc")
  file.create(f)
  x <- doc_analyse(f)
  expect_equal(x$custom$n, 2)
  expect_s3_class(doc_visualise(x, "mine"), "ggplot")
  expect_equal(nrow(doc_registered()), 3)
  expect_true("abc" %in% doc_formats()$extension)
  expect_error(doc_register("plot", "network", identity), "built-in")
})

test_that("the dashboard can be built and responds", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- doc_dashboard()
  expect_s3_class(app, "shiny.appobj")
  skip_on_cran()
  server <- docuViz:::dashboard_server(res, NULL)
  shiny::testServer(server, {
    session$setInputs(Words_plot = "frequency", Words_tab = "frequency",
                      top = 10, find = "uncertainty", language = "auto",
                      k = "2", stop = "data", stem = FALSE)
    expect_match(output$Words_table, "readers")
    expect_match(output$context, "uncertainty")
    session$setInputs(run = 1)
    expect_equal(result()$topics$k, 2)
    expect_false("data" %in% result()$frequency$term)
  })
})
