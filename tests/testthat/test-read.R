fixture <- function(f) test_path("files", f)

test_that("every built-in example can be read", {
  for (f in doc_example()) {
    x <- doc_read(doc_example(f))
    expect_s3_class(x, "doc_corpus")
    expect_equal(nrow(x$documents), 1)
    expect_gt(nrow(x$blocks), 0)
  }
  expect_error(doc_example("nope"), "must be one of")
})

test_that("Word structure is recovered", {
  x <- doc_read(doc_example("article.docx"))
  h <- doc_extract(x, "headings")$text
  expect_equal(h, c("Reading Data in Public Life", "Abstract", "Introduction",
                    "Charts and Perception", "Communicating Uncertainty",
                    "Teaching Statistical Thinking", "Text as Data",
                    "Conclusion", "References"))
  t <- doc_extract(x, "tables")[[1]]
  expect_equal(dim(t), c(5, 4))
  expect_equal(t[[3]], c(12, 60, 200, 4, 80))
})

test_that("two-column PDF pages are read in order", {
  p <- doc_read(doc_example("article.pdf"))
  h <- doc_extract(p, "headings")$text
  sec <- c("Abstract", "1 Introduction", "2 Charts and Perception",
           "3 Communicating Uncertainty", "4 Teaching Statistical Thinking",
           "5 Text as Data", "6 Conclusion", "References")
  expect_equal(h[h %in% sec], sec)
  # The running text should match the Word version of the same article.
  d <- doc_read(doc_example("article.docx"))
  wp <- table(as.data.frame(doc_clean(p))$token)
  wd <- table(as.data.frame(doc_clean(d))$token)
  both <- union(names(wp), names(wd))
  get <- function(t) ifelse(both %in% names(t), t[both], 0)
  expect_lt(sum(abs(get(wp) - get(wd))) / sum(wd), 0.02)
  expect_equal(doc_extract(p, "tables")[[1]][[3]], c(12, 60, 200, 4, 80))
})

test_that("other formats give the same headings and table", {
  want <- c("Summary", "Water Use", "Pipes and Leaks",
            "Reservoir and Rainfall", "Annual Figures", "Recommendations")
  for (f in c(doc_example("report.html"), fixture("report.epub"),
              fixture("report.odt"))) {
    x <- doc_read(f)
    h <- doc_extract(x, "headings")$text
    expect_true(all(want %in% h), info = f)
    t <- doc_extract(x, "tables")[[1]]
    expect_equal(t[[2]], c(4120, 4010, 3905, 3749), info = f)
  }
})

test_that("slides keep their order and titles", {
  x <- doc_read(doc_example("slides.pptx"))
  h <- doc_extract(x, "headings")
  expect_equal(h$page, 1:4)
  expect_equal(h$text[4], "Show uncertainty")
  expect_length(x$tables, 1)
})

test_that("RTF files are read", {
  skip_if_not_installed("striprtf")
  x <- doc_read(fixture("report.rtf"))
  expect_match(doc_extract(x, "text"), "town of Riverton")
})

test_that("Markdown is parsed", {
  f <- tempfile(fileext = ".md")
  on.exit(unlink(f))
  writeLines(c("---", "title: \"A title\"", "---", "Heading", "=======", "",
               "Some **bold** and a [link](http://a.b) with snake_case_name.",
               "", "```r", "hidden <- 1", "```", "", "- item one",
               "- item two", "", "| a | b |", "|---|---|", "| 1 | x |",
               "| 2 | y |"), f)
  x <- doc_read(f)
  expect_equal(x$blocks$text, c(
    "Heading", "Some bold and a link with snake_case_name.", "item one",
    "item two"))
  expect_equal(x$blocks$kind[1], "heading")
  expect_equal(x$metadata$value, "A title")
  expect_equal(x$tables[[1]]$data$a, c(1, 2))
})

test_that("delimiters, encodings and types are recognised", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("name;value;day;code", "\"a;b\";1,5;2024-01-02;007",
               "c;2,5;2024-01-03;010"), f)
  d <- doc_read(f)$tables[[1]]$data
  expect_equal(d$name, c("a;b", "c"))
  expect_equal(d$value, c(1.5, 2.5))
  expect_s3_class(d$day, "Date")
  expect_equal(d$code, c("007", "010"))

  g <- tempfile(fileext = ".txt")
  on.exit(unlink(g), add = TRUE)
  writeBin(as.raw(c(0x63, 0x61, 0x66, 0xe9)), g)
  expect_equal(doc_read(g)$blocks$text, "caf\u00e9")
})

test_that("Excel files are read", {
  skip_if_not_installed("readxl")
  x <- doc_read(readxl::readxl_example("datasets.xlsx"))
  expect_gt(x$documents$tables, 1)
  expect_equal(x$documents$type, "data")
})

test_that("scanned pages are read with OCR", {
  skip_on_cran()
  skip_if_not_installed("tesseract")
  skip_if(!"eng" %in% tryCatch(tesseract::tesseract_info()$available,
                               error = function(e) character()))
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f))
  grDevices::png(f, 1200, 300)
  grid::grid.newpage()
  grid::grid.text("Reading scanned documents", gp = grid::gpar(fontsize = 60))
  grDevices::dev.off()
  expect_match(doc_extract(f, "text"), "scanned documents")
})

test_that("text, data frames and directories are accepted", {
  x <- doc_read(text = c(a = "One text.", b = "Another\n\nin two parts."))
  expect_equal(x$documents$doc_id, c("a", "b"))
  expect_equal(nrow(x$blocks), 3)
  y <- doc_read(data.frame(v = 1:3, w = factor(c("a", "b", "a"))))
  expect_equal(y$documents$type, "data")
  d <- tempfile()
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  file.copy(c(doc_example("notes.md"), doc_example("resumo.txt")), d)
  expect_equal(nrow(doc_read(d)$documents), 2)
})

test_that("problems are reported clearly", {
  expect_error(doc_read("missing.pdf"), "File not found")
  expect_error(doc_read(), "either")
  f <- tempfile(fileext = c(".doc", ".docx", ".pdf"))
  file.create(f)
  on.exit(unlink(f))
  expect_error(doc_read(f[1]), "Save it as .docx")
  expect_error(doc_read(f[2]), "Could not read")
  expect_error(suppressMessages(doc_read(f[3])), "Could not read")
  expect_warning(doc_read(text = ""), "No text")
})
