#' Create a report
#'
#' Writes a complete, self-contained report with key facts, plots and tables.
#'
#' HTML reports are single files with embedded figures, a navigation menu and
#' sortable, searchable tables. They open in any browser and need no internet
#' connection. HTML and PDF reports need neither 'pandoc' nor 'LaTeX'. Word
#' and PowerPoint reports need the 'officer' package.
#'
#' @param x The result of [doc_analyse()], or a file path.
#' @param file File to write. By default a file in the session's temporary
#'   directory, which is deleted when R closes.
#' @param format `"html"`, `"pdf"`, `"docx"` or `"pptx"`. Taken from the
#'   extension of `file` when that is given.
#' @param title,author Text for the title page. `author` may be `NULL`.
#' @param sections Which parts to include: `"all"`, or any of `"overview"`,
#'   `"words"`, `"topics"`, `"sentiment"`, `"network"`, `"structure"`,
#'   `"comparison"`, `"references"`, `"data"` and `"custom"`.
#' @param top Number of words or phrases in the plots.
#' @param dpi Resolution of embedded figures.
#' @param open Open the report when it is ready?
#'
#' @return The path of the report, invisibly.
#' @export
#' @examples
#' \donttest{
#' res <- doc_analyse(doc_example("article.docx"), topics = 3)
#' out <- doc_report(res, format = "html", open = FALSE)
#' file.exists(out)
#' unlink(out)
#' }
doc_report <- function(x, file = NULL, format = c("html", "pdf", "docx",
                                                  "pptx"),
                       title = NULL, author = NULL, sections = "all",
                       top = 20, dpi = 110, open = interactive()) {
  formats <- c("html", "pdf", "docx", "pptx")
  if (is.null(file)) {
    format <- match.arg(format)
    file <- tempfile("docuViz_report_", fileext = paste0(".", format))
  } else {
    if (!is.character(file) || length(file) != 1L || is.na(file)) {
      stop("`file` must be a single file path.", call. = FALSE)
    }
    ext <- tolower(tools::file_ext(file))
    if (!ext %in% formats) {
      stop("`file` must end in .html, .pdf, .docx or .pptx.", call. = FALSE)
    }
    if (!missing(format) && !identical(match.arg(format), ext)) {
      stop("`format` does not match the extension of `file`.", call. = FALSE)
    }
    format <- ext
    if (!dir.exists(dirname(file))) {
      stop("The directory '", dirname(file), "' does not exist.",
           call. = FALSE)
    }
  }
  if (format %in% c("docx", "pptx")) {
    need_pkg("officer", "to write Word and PowerPoint reports")
  }
  check_flag(open, "open")
  top <- check_count(top, "top", 3)
  x <- as_docuviz(x)
  d <- x$corpus$documents
  title <- title %||% if (nrow(d) == 1L) {
    paste("Document report:", d$doc_id)
  } else {
    paste("Document report:", nrow(d), "documents")
  }
  content <- report_content(x, top, sections)
  switch(format,
         html = write_html(content, file, title, author, dpi),
         pdf = write_pdf(content, file, title, author),
         docx = write_docx(content, file, title, author, dpi),
         pptx = write_pptx(content, file, title, author, dpi))
  if (open) utils::browseURL(normalizePath(file))
  invisible(file)
}

report_sections <- c("overview", "words", "topics", "sentiment", "network",
                     "structure", "comparison", "references", "data",
                     "custom")

# The format-independent content of a report.
report_content <- function(x, top, sections = "all") {
  if (identical(sections, "all")) sections <- report_sections
  sections <- match.arg(sections, report_sections, several.ok = TRUE)
  plot_item <- function(type, table = 1L) {
    p <- tryCatch(build_plot(x, type, top, table), error = function(e) NULL)
    if (is.null(p)) NULL else list(type = "plot", name = type, plot = p)
  }
  plot_items <- function(types, ...) lapply(types, plot_item, ...)
  table_item <- function(caption, data, rows = 200L) {
    if (is.null(data) || !nrow(data)) return(NULL)
    list(type = "table", caption = caption, data = head_n(data, rows))
  }
  make <- function(id, title, text = NULL, items = list()) {
    items <- items[!vapply(items, is.null, NA)]
    if (!length(items) && !length(text)) return(NULL)
    list(id = id, title = title, text = text, items = items)
  }
  drop_cols <- function(d, cols) d[, setdiff(names(d), cols), drop = FALSE]
  out <- list()
  if ("overview" %in% sections) {
    st <- x$statistics
    if (!is.null(st)) {
      v <- vapply(st[-1], function(v) any(!is.na(v)), NA)
      st <- st[, c(TRUE, v), drop = FALSE]
      if (nrow(st) == 1L) {
        st <- data.frame(measure = stat_labels[names(st)[-1]],
                         value = as.numeric(st[1, -1]))
        rownames(st) <- NULL
      }
    }
    pr <- x$profile
    if (nrow(pr) == 1L) {
      pr <- pr[, !vapply(pr, function(v) is.na(v[1]), NA), drop = FALSE]
      pr <- data.frame(property = gsub("_", " ", names(pr)),
                       value = vapply(pr, function(v) {
                         if (is.numeric(v)) fmt_num(v, 1) else as.character(v)
                       }, ""), stringsAsFactors = FALSE)
      rownames(pr) <- NULL
    }
    out$overview <- make("overview", "Overview", key_facts(x), list(
      if (!is.null(x$summary) && nrow(x$summary)) {
        table_item("Key sentences, quoted from the text",
                   drop_cols(x$summary, c("score", if (
                     nrow(x$profile) == 1L) "doc_id")))
      },
      table_item("Profile", pr), table_item("Text statistics", st)))
  }
  if ("words" %in% sections && !is.null(x$frequency)) {
    out$words <- make("words", "Words and phrases", NULL, c(
      plot_items(c("wordcloud", "frequency", "phrases", "dispersion",
                   "heatmap", "keywords", "zipf")),
      list(table_item("Word frequencies", drop_cols(x$frequency, "group")),
           table_item("Key phrases (RAKE)", drop_cols(x$keywords$rake,
                                                      "group")))))
  }
  if ("topics" %in% sections && !is.null(x$topics)) {
    out$topics <- make("topics", "Topics", paste(
      "Topics are groups of words that tend to appear in the same passages.",
      "Read them as a guide to the text, not as fixed categories."),
      plot_items(c("topics", "topic_mix", "topic_cloud")))
  }
  if ("sentiment" %in% sections && !is.null(x$sentiment)) {
    s <- x$sentiment$sentences
    s <- s[order(-abs(s$score)), ]
    s <- s[s$label != "neutral", c("label", "score", "section_title", "text")]
    s$label <- as.character(s$label)
    out$sentiment <- make("sentiment", "Sentiment", paste(
      "Scores count favourable and unfavourable words. They do not recognise",
      "irony or technical meanings, so check the words behind them."),
      c(plot_items(c("sentiment", "sentiment_parts", "sentiment_words",
                     "emotions")),
        list(table_item("Most opinionated sentences", s, 20L))))
  }
  if ("network" %in% sections && !is.null(x$network)) {
    out$network <- make("network", "Word network", NULL, c(
      plot_items("network"),
      list(table_item("Words in the network", x$network$nodes, 50L))))
  }
  if ("structure" %in% sections && !is.null(x$tokens)) {
    h <- doc_extract(x, "headings")
    if (nrow(x$profile) == 1L) h <- drop_cols(h, "doc_id")
    out$structure <- make("structure", "Structure and readability", NULL, c(
      plot_items(c("structure", "lengths", "readability", "timeline")),
      list(table_item("Headings", h[, vapply(h, function(v) !all(is.na(v)),
                                             NA), drop = FALSE]))))
  }
  if ("comparison" %in% sections && !is.null(x$comparison)) {
    out$comparison <- make("comparison", "Comparison", paste(
      "Compares the vocabulary of each", x$comparison$by, "with the others."),
      c(plot_items(c("similarity", "tree", "distinctive",
                     "comparison_cloud")),
        list(table_item("Groups", x$comparison$groups),
             table_item("Distinctive words", x$comparison$distinctive))))
  }
  if ("references" %in% sections && !is.null(x$references)) {
    one <- nrow(x$profile) == 1L
    out$references <- make("references", "References and citations", NULL,
      list(table_item("Citations in the text", drop_cols(
        x$references$citations, if (one) "doc_id")),
        table_item("Reference list", drop_cols(
          x$references$references, if (one) "doc_id"), 500L)))
  }
  if ("data" %in% sections && !is.null(x$data)) {
    k <- seq_len(min(5L, length(x$data)))
    out$data <- make("data", "Data and tables", if (length(x$data) > 5L) {
      paste("The first five of", length(x$data), "tables are shown.")
    }, do.call(c, lapply(k, function(i) {
      col <- x$data[[i]]$columns
      col <- col[, vapply(col, function(v) {
        !all(is.na(v) | v == "")
      }, NA), drop = FALSE]
      c(list(table_item(paste("Columns of", names(x$data)[i]), col)),
        plot_items(c("data_numeric", "data_categories", "data_correlation",
                     "data_trend", "data_missing"), table = i))
    })))
  }
  if ("custom" %in% sections && length(registry$plot)) {
    out$custom <- make("custom", "Custom plots", NULL,
                       plot_items(names(registry$plot)))
  }
  out <- out[!vapply(out, is.null, NA)]
  m <- if (!is.null(x$tokens)) {
    paste0("Stopwords were removed for all word counts. ", if (
      !is.null(x$topics)) paste0("Topics were fitted with the method \"",
                                 x$topics$method, "\". "))
  }
  out$notes <- make("notes", "About this report", c(
    paste0(m, "Produced with docuViz ", utils::packageVersion("docuViz"),
           " on ", format(Sys.Date(), "%Y-%m-%d"), "."), x$notes))
  unname(out)
}

stat_labels <- c(
  words = "Words", unique_words = "Unique words", sentences = "Sentences",
  words_per_sentence = "Words per sentence",
  chars_per_word = "Characters per word",
  syllables_per_word = "Syllables per word", ttr = "Type-token ratio",
  mattr = "Moving-average type-token ratio", guiraud = "Guiraud's R",
  herdan_c = "Herdan's C", yule_k = "Yule's K",
  hapax_share = "Share of words used once", reading_ease = "Reading ease",
  flesch_kincaid = "Flesch-Kincaid grade", gunning_fog = "Gunning fog index",
  smog = "SMOG grade", coleman_liau = "Coleman-Liau index",
  ari = "Automated readability index")

# Figure height depends on the number of rows a plot has to show.
plot_height <- function(item) {
  if (item$name %in% c("wordcloud", "network", "topic_cloud",
                       "comparison_cloud")) return(6.2)
  if (item$name %in% c("lengths", "zipf", "sentiment", "timeline")) {
    return(4.4)
  }
  if (item$name %in% c("structure", "readability", "topic_mix",
                       "sentiment_parts", "tree")) {
    p <- item$plot
    n <- length(unique(unlist(lapply(c("label", "group"), function(v) {
      as.character(p$data[[v]])
    }))))
    return(min(9, max(3.2, 1.8 + 0.27 * n)))
  }
  5.6
}

save_png <- function(item, dpi, width = 9) {
  f <- tempfile(fileext = ".png")
  suppressWarnings(ggplot2::ggsave(f, item$plot, width = width,
                                   height = plot_height(item), dpi = dpi,
                                   bg = "white"))
  f
}

table_labels <- function(d) {
  n <- gsub("_", " ", names(d))
  paste0(toupper(substr(n, 1, 1)), substring(n, 2))
}

display_table <- function(d) {
  d[] <- lapply(names(d), function(n) {
    v <- d[[n]]
    if (n %in% c("year", "page", "section", "topic", "cluster", "rank")) {
      return(ifelse(is.na(v), "", as.character(v)))
    }
    if (is.numeric(v)) fmt_num(v, if (all(abs(v) < 1, na.rm = TRUE)) 3 else 2)
    else ifelse(is.na(v), "", as.character(v))
  })
  d
}

# HTML -----------------------------------------------------------------------

write_html <- function(content, file, title, author, dpi) {
  css <- readLines(system.file("report", "report.css", package = "docuViz",
                               mustWork = TRUE), encoding = "UTF-8")
  js <- readLines(system.file("report", "report.js", package = "docuViz",
                              mustWork = TRUE), encoding = "UTF-8")
  nav <- vapply(content, function(s) {
    sprintf("<li><a href=\"#%s\">%s</a></li>", s$id, html_escape(s$title))
  }, "")
  body <- vapply(content, function(s) {
    paste0(
      "<section id=\"", s$id, "\"><h2>", html_escape(s$title), "</h2>\n",
      if (length(s$text) > 1L) {
        paste0("<ul class=\"facts\">", paste0("<li>", html_escape(s$text),
                                              "</li>", collapse = ""),
               "</ul>\n")
      } else if (length(s$text)) {
        paste0("<p>", html_escape(s$text), "</p>\n")
      },
      paste(vapply(s$items, html_item, "", dpi = dpi), collapse = "\n"),
      "</section>")
  }, "")
  out <- c(
    "<!DOCTYPE html>", "<html lang=\"en\">", "<head>",
    "<meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>", html_escape(title), "</title>"),
    "<style>", css, "</style>", "</head>", "<body>",
    paste0("<nav><strong>Contents</strong><ul>", paste(nav, collapse = ""),
           "</ul></nav>"),
    "<main>", paste0("<header><h1>", html_escape(title), "</h1><p>",
                     html_escape(paste(c(author, format(
                       Sys.Date(), "%Y-%m-%d")), collapse = ", ")),
                     "</p></header>"),
    body, "</main>", "<script>", js, "</script>", "</body>", "</html>")
  con <- file(file, "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(enc2utf8(out), con)
}

html_item <- function(item, dpi) {
  if (item$type == "plot") {
    f <- save_png(item, dpi)
    on.exit(unlink(f))
    alt <- item$plot$labels$title %||% item$name
    return(paste0("<figure><img alt=\"", html_escape(alt),
                  "\" src=\"data:image/png;base64,", base64_file(f),
                  "\"></figure>"))
  }
  num <- vapply(item$data, is.numeric, NA)
  cls <- ifelse(num, " class=\"num\"", "")
  # Raw values are kept for sorting, formatted ones are shown.
  shown <- display_table(item$data)
  cells <- lapply(seq_along(shown), function(j) {
    raw <- if (num[j]) {
      paste0(" data-v=\"", ifelse(is.na(item$data[[j]]), "",
                                  item$data[[j]]), "\"")
    } else {
      ""
    }
    paste0("<td", cls[j], raw, ">", html_escape(shown[[j]]), "</td>")
  })
  rows <- paste0("<tr>", do.call(paste0, cells), "</tr>")
  long <- nrow(item$data) > 12L
  paste0(
    "<div class=\"table\"><div class=\"caption\"><span>",
    html_escape(item$caption), "</span>",
    if (long) "<input type=\"search\" placeholder=\"Filter rows\" aria-label=\"Filter rows\">",
    "</div><div class=\"scroll", if (long) " long", "\"><table><thead><tr>",
    paste0("<th", cls, " scope=\"col\"><button type=\"button\">", html_escape(
      table_labels(item$data)), "</button></th>", collapse = ""),
    "</tr></thead><tbody>", paste(rows, collapse = "\n"),
    "</tbody></table></div></div>")
}

# PDF ------------------------------------------------------------------------

write_pdf <- function(content, file, title, author) {
  w <- 8.27
  h <- 11.69
  if (isTRUE(capabilities("cairo"))) {
    grDevices::cairo_pdf(file, width = w, height = h, onefile = TRUE)
  } else {
    grDevices::pdf(file, width = w, height = h, onefile = TRUE,
                   title = "Document report")
  }
  dev <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(dev))
  pg <- new.env()
  pg$y <- 0
  margin <- 0.8
  new_page <- function() {
    grid::grid.newpage()
    pg$y <- h - margin
  }
  room <- function(need) if (pg$y - need < margin) new_page()
  text_width <- w - 2 * margin
  put_text <- function(text, size = 10, face = "plain", colour = ink,
                       indent = 0, after = 0.08) {
    line <- size / 72 * 1.35
    for (l in wrap_to(text, text_width - indent, size, face)) {
      room(line)
      grid::grid.text(l, grid::unit(margin + indent, "in"),
                      grid::unit(pg$y, "in"), just = c("left", "top"),
                      gp = grid::gpar(fontsize = size, fontface = face,
                                      col = colour))
      pg$y <- pg$y - line
    }
    pg$y <- pg$y - after
  }
  new_page()
  put_text(title, 20, "bold", after = 0.05)
  put_text(paste(c(author, format(Sys.Date(), "%Y-%m-%d")), collapse = ", "),
           10, colour = ink2, after = 0.3)
  for (s in content) {
    # Keep a heading together with the first item below it.
    first <- if (length(s$items)) s$items[[1]]
    room(if (!is.null(first) && first$type == "plot") {
      0.9 + 0.25 * length(s$text) + plot_height(first) * text_width / 9 * 1.12
    } else {
      1.6
    })
    put_text(s$title, 15, "bold", after = 0.1)
    for (t in s$text) {
      put_text(if (length(s$text) > 1L) paste("-", t) else t)
    }
    for (it in s$items) {
      if (it$type == "plot") {
        ph <- plot_height(it) * text_width / 9 * 1.12
        room(ph)
        vp <- grid::viewport(
          x = grid::unit(margin, "in"), y = grid::unit(pg$y, "in"),
          width = grid::unit(text_width, "in"), height = grid::unit(ph, "in"),
          just = c("left", "top"))
        p <- it$plot + ggplot2::theme(text = ggplot2::element_text(size = 9))
        suppressWarnings(print(p, vp = vp, newpage = FALSE))
        pg$y <- pg$y - ph - 0.15
      } else {
        pdf_table(it, pg, new_page, put_text, margin, text_width)
      }
    }
    pg$y <- pg$y - 0.2
  }
}

# Wrap text to a width in inches, using the current device's font metrics.
wrap_to <- function(text, width, size, face = "plain") {
  words <- strsplit(squish(text), " ", fixed = TRUE)[[1]]
  if (!length(words)) return("")
  gp <- grid::gpar(fontsize = size, fontface = face)
  measure <- function(s) {
    grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = gp)), "in",
                       valueOnly = TRUE)
  }
  ww <- vapply(words, measure, 1, USE.NAMES = FALSE)
  # Break words that are wider than a line, such as web addresses.
  long <- ww > width & nchar(words) > 1L
  if (any(long)) {
    words <- unlist(Map(function(w, wide, size) {
      if (!wide) return(w)
      k <- max(1L, floor(0.9 * nchar(w) * width / size))
      at <- seq(1L, nchar(w), by = k)
      substring(w, at, at + k - 1L)
    }, words, long, ww), use.names = FALSE)
    ww <- vapply(words, measure, 1, USE.NAMES = FALSE)
  }
  sp <- measure("a a") - 2 * measure("a")
  lines <- character()
  cur <- character()
  used <- 0
  for (i in seq_along(words)) {
    if (length(cur) && used + sp + ww[i] > width) {
      lines <- c(lines, paste(cur, collapse = " "))
      cur <- character()
      used <- 0
    }
    used <- used + ww[i] + if (length(cur)) sp else 0
    cur <- c(cur, words[i])
  }
  c(lines, paste(cur, collapse = " "))
}

pdf_table <- function(item, pg, new_page, put_text, margin, width,
                      max_rows = 30L) {
  d <- head_n(item$data, max_rows)
  num <- vapply(d, is.numeric, NA)
  s <- display_table(d)
  head <- table_labels(d)
  size <- if (ncol(s) > 9) 6.5 else if (ncol(s) > 6) 7.5 else 8.5
  char <- size / 72 * 0.56
  # Share the width by need: long text columns wrap, short ones do not.
  longest_word <- vapply(seq_along(s), function(j) {
    max(nchar(unlist(strsplit(c(head[j], s[[j]]), " ", fixed = TRUE))), 1L)
  }, 1L)
  need <- vapply(seq_along(s), function(j) max(nchar(c(head[j], s[[j]]))), 1L)
  lo <- pmin(longest_word, 24) * char + 0.14
  hi <- need * char + 0.14
  wd <- if (sum(hi) <= width) hi else {
    spare <- max(0, width - sum(lo))
    extra <- hi - lo
    lo + if (sum(extra) > 0) spare * extra / sum(extra) else 0
  }
  if (sum(wd) > width) wd <- wd * width / sum(wd)
  left <- margin + c(0, cumsum(wd)[-length(wd)])
  line <- size / 72 * 1.3
  draw_row <- function(cells, face = "plain") {
    wrapped <- lapply(seq_along(cells), function(j) {
      wrap_to(cells[j], wd[j] - 0.1, size, face)
    })
    rh <- max(lengths(wrapped)) * line + 0.05
    if (pg$y - rh < margin) {
      new_page()
      if (face == "plain") draw_row(head, "bold")
    }
    for (j in seq_along(cells)) {
      right <- num[j]
      grid::grid.text(
        paste(wrapped[[j]], collapse = "\n"),
        grid::unit(if (right) left[j] + wd[j] - 0.08 else left[j], "in"),
        grid::unit(pg$y, "in"), just = c(if (right) "right" else "left",
                                         "top"),
        gp = grid::gpar(fontsize = size, fontface = face, lineheight = 1.08,
                        col = if (face == "bold") ink else "#333333"))
    }
    pg$y <- pg$y - rh
    grid::grid.lines(grid::unit(c(margin, margin + sum(wd)), "in"),
                     grid::unit(rep(pg$y + 0.025, 2), "in"),
                     gp = grid::gpar(col = "#dddddd", lwd = 0.5))
  }
  if (pg$y - 1.2 < margin) new_page()
  put_text(item$caption, 10, "bold", after = 0.04)
  draw_row(head, "bold")
  for (i in seq_len(nrow(s))) {
    draw_row(vapply(s, function(v) truncate_text(v[i], 700), ""))
  }
  if (nrow(item$data) > max_rows) {
    pg$y <- pg$y - 0.04
    put_text(paste("The first", max_rows, "of", nrow(item$data),
                   "rows are shown."), 8, colour = ink2)
  }
  pg$y <- pg$y - 0.15
}

# Office ---------------------------------------------------------------------

write_docx <- function(content, file, title, author, dpi) {
  doc <- officer::read_docx()
  doc <- officer::set_doc_properties(doc, title = title,
                                     creator = author %||% "docuViz")
  add <- function(text, style = "Normal") {
    doc <<- officer::body_add_par(doc, text, style = style)
  }
  add(title, "heading 1")
  add(paste(c(author, format(Sys.Date(), "%Y-%m-%d")), collapse = ", "))
  tmp <- character()
  on.exit(unlink(tmp))
  for (s in content) {
    add(s$title, "heading 1")
    for (t in s$text) add(if (length(s$text) > 1L) paste("\u2022", t) else t)
    for (it in s$items) {
      if (it$type == "plot") {
        f <- save_png(it, max(dpi, 150))
        tmp <- c(tmp, f)
        doc <- officer::body_add_img(doc, f, width = 6.2,
                                     height = 6.2 * plot_height(it) / 9)
      } else {
        add(it$caption, "heading 2")
        t <- display_table(head_n(it$data, 40L))
        names(t) <- make.unique(table_labels(it$data))
        doc <- officer::body_add_table(
          doc, t, style = "table_template",
          alignment = ifelse(vapply(it$data, is.numeric, NA), "r", "l"))
        if (nrow(it$data) > 40L) {
          add(paste("The first 40 of", nrow(it$data), "rows are shown."))
        }
        add("")
      }
    }
  }
  print(doc, target = file)
}

write_pptx <- function(content, file, title, author, dpi) {
  doc <- officer::read_pptx()
  master <- "Office Theme"
  doc <- officer::add_slide(doc, "Title Slide", master)
  doc <- officer::ph_with(doc, title,
                          officer::ph_location_type(type = "ctrTitle"))
  doc <- officer::ph_with(doc, paste(c(author, format(
    Sys.Date(), "%Y-%m-%d")), collapse = ", "),
    officer::ph_location_type(type = "subTitle"))
  tmp <- character()
  on.exit(unlink(tmp))
  for (s in content) {
    if (length(s$text) && s$id %in% c("overview", "notes")) {
      doc <- officer::add_slide(doc, "Title and Content", master)
      doc <- officer::ph_with(doc, s$title,
                              officer::ph_location_type(type = "title"))
      par <- lapply(s$text, function(t) {
        officer::fpar(officer::ftext(t, officer::fp_text(font.size = 18)))
      })
      doc <- officer::ph_with(doc, do.call(officer::block_list, par),
                              officer::ph_location_type(type = "body"))
    }
    for (it in s$items) {
      if (it$type != "plot") next
      # The slide has its own title, so the plot does not need one.
      head <- it$plot$labels$title %||% s$title
      it$plot <- it$plot + ggplot2::labs(title = NULL)
      ht <- plot_height(it)
      f <- save_png(it, max(dpi, 150))
      tmp <- c(tmp, f)
      scale <- min(9 / 9, 5.6 / ht)
      doc <- officer::add_slide(doc, "Title Only", master)
      doc <- officer::ph_with(doc, officer::fpar(officer::ftext(
        head, officer::fp_text(font.size = 26, bold = TRUE))),
        officer::ph_location(left = 0.5, top = 0.3, width = 9, height = 0.8))
      doc <- officer::ph_with(
        doc, officer::external_img(f, width = 9 * scale, height = ht * scale),
        officer::ph_location(left = (10 - 9 * scale) / 2, top = 1.25,
                             width = 9 * scale, height = ht * scale))
    }
  }
  print(doc, target = file)
}
