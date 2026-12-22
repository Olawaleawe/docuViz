# Format readers -------------------------------------------------------------
# Each reader returns list(blocks, tables, metadata, pages, title). `blocks` has
# the columns text, kind ("heading" or "paragraph") and page.

new_blocks <- function(text = character(), kind = "paragraph",
                       page = NA_integer_) {
  n <- length(text)
  data.frame(text = as.character(text), kind = rep_len(kind, n),
             page = rep_len(as.integer(page), n), stringsAsFactors = FALSE)
}

read_text_file <- function(path) {
  raw <- readBin(path, "raw", file.size(path))
  if (!length(raw)) return("")
  if (length(raw) >= 2 && raw[1] == 0xFF && raw[2] == 0xFE) {
    txt <- stringi::stri_encode(raw, "UTF-16LE", "UTF-8")
  } else if (length(raw) >= 2 && raw[1] == 0xFE && raw[2] == 0xFF) {
    txt <- stringi::stri_encode(raw, "UTF-16BE", "UTF-8")
  } else if (stringi::stri_enc_isutf8(list(raw))) {
    txt <- stringi::stri_encode(raw, "UTF-8", "UTF-8")
  } else {
    txt <- stringi::stri_encode(raw, "windows-1252", "UTF-8")
  }
  txt <- sub("^\ufeff", "", txt)
  stringi::stri_replace_all_regex(txt, "\\r\\n?", "\n")
}

split_lines <- function(txt) {
  stringi::stri_split_fixed(txt, "\n")[[1]]
}

# Does a single line look like a heading?
looks_like_heading <- function(x) {
  x <- squish(x)
  nw <- count_words(x)
  short <- nw >= 1 & nw <= 12 & nchar(x) <= 90
  ends <- grepl("[.,;:!]$", x) & !grepl("^\\d+(\\.\\d+)*\\.?$", x)
  numbered <- grepl(paste0("^(\\d+(\\.\\d+)*[.)]?|[IVX]+\\.|",
                           "(chapter|section|cap\u00edtulo|chapitre|kapitel)",
                           " \\S+)\\s+\\p{Lu}"),
                    x, perl = TRUE, ignore.case = FALSE)
  known <- grepl(rx_known_heading, sub("^\\d+(\\.\\d+)*[.)]?\\s*", "", x),
                 ignore.case = TRUE)
  letters_only <- gsub("[^\\p{L}]", "", x, perl = TRUE)
  caps <- nchar(letters_only) >= 4 &
    letters_only == stringi::stri_trans_toupper(letters_only)
  short & (known | ((numbered | caps) & !ends))
}

# Plain lines to blocks: blank lines separate paragraphs.
lines_to_blocks <- function(lines, page = NA_integer_) {
  blank <- !nzchar(stringi::stri_trim_both(lines))
  if (all(blank)) return(new_blocks())
  head <- !blank & looks_like_heading(lines)
  prev_blank <- c(TRUE, blank[-length(blank)])
  next_blank <- c(blank[-1], TRUE)
  # Numbered or capitalised lines inside running text are not headings.
  head <- head & prev_blank & (next_blank | c(!head[-1], TRUE))
  id <- cumsum(prev_blank | head | c(FALSE, head[-length(head)]))
  keep <- !blank
  txt <- vapply(split(lines[keep], id[keep]), join_lines, "")
  kind <- vapply(split(head[keep], id[keep]), any, NA)
  new_blocks(txt, ifelse(kind, "heading", "paragraph"), page)
}

# Join wrapped lines and undo end-of-line hyphenation.
join_lines <- function(x) {
  x <- paste(stringi::stri_trim_both(x), collapse = "\n")
  x <- gsub("(\\p{Ll})[-\u00ad]\n(\\p{Ll})", "\\1\\2", x, perl = TRUE)
  squish(gsub("\n", " ", x, fixed = TRUE))
}

read_plain <- function(path, ...) {
  b <- lines_to_blocks(split_lines(read_text_file(path)))
  list(blocks = b, tables = list(), metadata = list(), pages = NA_integer_)
}

strip_markdown <- function(x) {
  x <- gsub("!\\[[^]]*\\]\\([^)]*\\)", "", x)
  x <- gsub("\\[([^]]+)\\]\\([^)]*\\)", "\\1", x)
  x <- gsub("<((https?|mailto):[^>]+)>", "\\1", x)
  x <- gsub("(\\*\\*|__)(.+?)\\1", "\\2", x, perl = TRUE)
  x <- gsub("(?<![\\w*])[*_](?!\\s)([^*_]+?)[*_](?![\\w*])", "\\1", x,
            perl = TRUE)
  gsub("`([^`]*)`", "\\1", x)
}

read_markdown <- function(path, ...) {
  lines <- split_lines(read_text_file(path))
  meta <- list()
  if (length(lines) > 2 && grepl("^---\\s*$", lines[1])) {
    end <- which(grepl("^(---|\\.\\.\\.)\\s*$", lines[-1]))[1] + 1L
    if (!is.na(end)) {
      y <- lines[seq_len(end - 2L) + 1L]
      y <- y[grepl("^[A-Za-z_-]+:\\s*\\S", y)]
      val <- gsub("^[\"']|[\"']$", "",
                  stringi::stri_trim_both(sub("^[^:]+:", "", y)))
      meta <- as.list(setNames(val, sub(":.*$", "", y)))
      lines <- lines[-seq_len(end)]
    }
  }
  fence <- grepl("^\\s*(```|~~~)", lines)
  code <- cumsum(fence) %% 2 == 1 | fence
  lines[code] <- ""
  # Pipe tables
  tables <- list()
  sep <- which(grepl("^\\s*\\|?\\s*:?-{2,}:?\\s*(\\|\\s*:?-{2,}:?\\s*)+\\|?\\s*$",
                     lines))
  for (s in sep) {
    if (s < 2L || !grepl("|", lines[s - 1L], fixed = TRUE)) next
    e <- s
    while (e < length(lines) && grepl("|", lines[e + 1L], fixed = TRUE)) {
      e <- e + 1L
    }
    rows <- lapply(lines[c(s - 1L, if (e > s) (s + 1L):e)], function(l) {
      l <- gsub("^\\s*\\||\\|\\s*$", "", l)
      strip_markdown(stringi::stri_trim_both(strsplit(l, "|", fixed = TRUE)[[1]]))
    })
    tables[[paste("Table", length(tables) + 1L)]] <- rows_to_table(rows)
    lines[(s - 1L):e] <- ""
  }
  # Setext headings
  under <- which(grepl("^(=+|-{3,})\\s*$", lines))
  under <- under[under > 1L]
  under <- under[nzchar(stringi::stri_trim_both(lines[under - 1L]))]
  lines[under - 1L] <- paste("#", lines[under - 1L])
  lines[under] <- ""
  lines[grepl("^\\s*([-*_]\\s*){3,}$", lines)] <- ""
  head <- grepl("^#{1,6}\\s+\\S", lines)
  item <- grepl("^\\s*([-*+]|\\d+[.)])\\s+", lines) & !head
  blank <- !nzchar(stringi::stri_trim_both(lines))
  if (all(blank)) {
    return(list(blocks = new_blocks(), tables = tables, metadata = meta,
                pages = NA_integer_))
  }
  start <- c(TRUE, blank[-length(blank)]) | head | item |
    c(FALSE, head[-length(head)])
  id <- cumsum(start)
  lines <- gsub("^#{1,6}\\s+|\\s+#+\\s*$", "", lines)
  lines[!head] <- gsub("^\\s*([-*+]|\\d+[.)])\\s+|^\\s*>\\s?", "", lines[!head])
  txt <- vapply(split(lines[!blank], id[!blank]), join_lines, "")
  kind <- vapply(split(head[!blank], id[!blank]), any, NA)
  list(blocks = new_blocks(strip_markdown(txt),
                           ifelse(kind, "heading", "paragraph")),
       tables = tables, metadata = meta, pages = NA_integer_)
}

# A list of character rows to a data frame, using the first row as names.
rows_to_table <- function(rows) {
  rows <- rows[lengths(rows) > 0]
  if (length(rows) < 2L) return(NULL)
  k <- max(lengths(rows))
  m <- do.call(rbind, lapply(rows, function(r) c(r, rep("", k - length(r)))))
  nm <- squish(m[1, ])
  nm[!nzchar(nm)] <- paste0("V", which(!nzchar(nm)))
  d <- as.data.frame(m[-1, , drop = FALSE], stringsAsFactors = FALSE)
  names(d) <- make.unique(nm)
  rownames(d) <- NULL
  smart_types(d)
}

# Convert character columns that hold numbers, percentages or dates.
smart_types <- function(d) {
  d[] <- lapply(d, function(v) {
    if (!is.character(v)) return(v)
    s <- stringi::stri_trim_both(v)
    s[s %in% c("", "NA", "N/A", "n/a", "-", "\u2013", "\u2014")] <- NA
    ok <- !is.na(s)
    if (!any(ok)) return(s)
    u <- sub("%$", "", gsub("^[$\u20ac\u00a3]\\s*", "", s))
    en <- grepl("^[-+]?(\\d{1,3}(,\\d{3})+|\\d+)?(\\.\\d+)?([eE][-+]?\\d+)?$",
                u) & grepl("\\d", u)
    if (all(en[ok])) {
      # Codes such as "007" keep their leading zeros.
      if (any(grepl("^0\\d", u[ok]))) return(s)
      return(as.numeric(gsub(",", "", u, fixed = TRUE)))
    }
    eu <- grepl("^[-+]?(\\d{1,3}(\\.\\d{3})+|\\d+)(,\\d+)?$", u)
    if (all(eu[ok])) {
      return(as.numeric(sub(",", ".", gsub(".", "", u, fixed = TRUE),
                            fixed = TRUE)))
    }
    if (all(grepl("^\\d{4}-\\d{2}-\\d{2}$", s[ok]))) {
      dt <- as.Date(s, format = "%Y-%m-%d")
      if (!anyNA(dt[ok])) return(dt)
    }
    s
  })
  d
}

read_pdf <- function(path, ocr = "auto", ocr_language = "eng", ...) {
  info <- pdftools::pdf_info(path)
  if (isTRUE(info$locked)) {
    stop("The PDF is password protected: ", basename(path), call. = FALSE)
  }
  words <- tryCatch(suppressMessages(pdftools::pdf_data(path, font_info = TRUE)),
                    error = function(e) {
                      suppressMessages(pdftools::pdf_data(path))
                    })
  sizes <- pdftools::pdf_pagesize(path)
  n_words <- vapply(words, nrow, 1L)
  pages <- lapply(seq_along(words), function(i) {
    if (n_words[i] < 5L) return(NULL)
    pdf_page_lines(words[[i]], sizes$width[i], i)
  })
  scanned <- which(n_words < 5L)
  layout <- tryCatch(suppressMessages(pdftools::pdf_text(path)),
                     error = function(e) character())
  found <- pdf_tables(layout)
  lines <- rbind_all(pages)
  if (!is.null(lines) && length(found$lines)) {
    # Table rows are kept as data, so they are taken out of the text.
    in_table <- paste(lines$page, squish(lines$text)) %in% found$lines
    lines <- lines[!in_table, , drop = FALSE]
  }
  blocks <- pdf_lines_to_blocks(lines)
  if (length(scanned) && !identical(ocr, FALSE)) {
    if (has_pkg("tesseract")) {
      ob <- rbind_all(lapply(scanned, function(i) {
        ocr_pdf_page(path, i, ocr_language)
      }))
      blocks <- rbind(blocks, ob)
      blocks <- blocks[order(blocks$page), , drop = FALSE]
    } else if (isTRUE(ocr)) {
      need_pkg("tesseract", "to read scanned pages")
    } else if (length(scanned) == length(words)) {
      warning("'", basename(path), "' has no text layer. Install the ",
              "'tesseract' package to read scanned pages.", call. = FALSE)
    }
  }
  meta <- info$keys
  meta <- meta[!names(meta) %in% c("Producer", "Creator", "Trapped",
                                   "PTEX.Fullbanner")]
  if (inherits(info$created, "POSIXct")) {
    meta$created <- format(info$created, "%Y-%m-%d")
  }
  list(blocks = blocks, tables = found$tables, metadata = as.list(meta),
       pages = info$pages)
}

# Order the words of a page into reading lines, handling two-column layouts.
pdf_page_lines <- function(w, width, page) {
  w <- as.data.frame(w)
  w <- w[nzchar(stringi::stri_trim_both(w$text)) & w$height > 0, , drop = FALSE]
  if (!nrow(w)) return(NULL)
  w$right <- w$x + w$width
  base <- w$y + w$height
  ord <- order(base, w$x)
  w <- w[ord, ]
  base <- base[ord]
  tol <- max(2, 0.35 * stats::median(w$height))
  w$line <- cumsum(c(TRUE, diff(base) > tol))
  # Find the vertical band near the centre that the fewest lines cross.
  cand <- seq(0.38, 0.62, by = 0.01) * width
  n_lines <- length(unique(w$line))
  crossing <- vapply(cand, function(g) {
    length(unique(w$line[w$x < g & w$right > g]))
  }, 1L)
  best <- cand[crossing == min(crossing)]
  gut <- best[which.min(abs(best - stats::median(best)))]
  left <- w$right <= gut
  gap <- vapply(split(seq_len(nrow(w)), w$line), function(i) {
    l <- w$right[i][w$right[i] <= gut]
    r <- w$x[i][w$x[i] >= gut]
    if (!length(l) || !length(r)) return(NA_real_)
    min(r) - max(l)
  }, 1)
  both <- !is.na(gap)
  em <- stats::median(w$height)
  two <- n_lines >= 8 && min(crossing) <= 0.35 * n_lines &&
    sum(left) >= 0.2 * nrow(w) && sum(!left) >= 0.2 * nrow(w) &&
    sum(both) >= 5 && stats::median(gap[both]) >= 0.9 * em &&
    pdf_column_fill(w, gut, width)
  if (two) {
    ln <- as.integer(names(gap))
    span <- unique(w$line[w$x < gut & w$right > gut])
    tight <- ln[both & gap < 0.6 * em]
    full <- union(span, tight)
    w$full <- w$line %in% full
    lines <- unique(w[, c("line", "full")])
    band <- cumsum(c(TRUE, diff(lines$full) != 0))
    w$band <- band[match(w$line, lines$line)]
    w$col <- ifelse(w$full, 0L, ifelse(w$right <= gut, 1L, 2L))
  } else {
    w$band <- 1L
    w$col <- 0L
  }
  # Columns may have different baselines, so lines are rebuilt within each.
  parts <- split(w, list(w$band, w$col), drop = TRUE)
  key <- vapply(parts, function(p) p$band[1] * 10 + p$col[1], 1)
  out <- lapply(parts[order(key)], function(p) {
    b <- p$y + p$height
    o <- order(b, p$x)
    p <- p[o, ]
    p$line <- cumsum(c(TRUE, diff(b[o]) > tol))
    p <- p[order(p$line, p$x), ]
    g <- split(seq_len(nrow(p)), p$line)
    bold <- if (!is.null(p$font_name)) {
      grepl("bold|black|heavy|semib|cmbx|medi", p$font_name, ignore.case = TRUE)
    } else {
      rep(FALSE, nrow(p))
    }
    data.frame(
      text = vapply(g, function(i) paste(p$text[i], collapse = " "), ""),
      y = vapply(g, function(i) stats::median(p$y[i]), 1),
      x = vapply(g, function(i) min(p$x[i]), 1),
      right = vapply(g, function(i) max(p$right[i]), 1),
      size = vapply(g, function(i) stats::median(
        if (is.null(p$font_size)) p$height[i] else p$font_size[i]), 1),
      bold = vapply(g, function(i) mean(bold[i]) > 0.6, NA),
      part = paste(page, p$band[1], p$col[1]), page = page,
      top = FALSE, stringsAsFactors = FALSE)
  })
  out <- rbind_all(out)
  out$rel <- (out$y - min(out$y)) / max(1, diff(range(out$y)))
  out
}

# Tables also leave a gap in the middle; real columns are filled with text.
pdf_column_fill <- function(w, gut, width) {
  fill <- function(d, span) {
    l <- vapply(split(d$width, d$line), sum, 1)
    stats::median(l) / span
  }
  lo <- min(w$x)
  hi <- max(w$right)
  l <- w[w$right <= gut, ]
  r <- w[w$x >= gut, ]
  if (!nrow(l) || !nrow(r)) return(FALSE)
  fill(l, gut - lo) > 0.5 && fill(r, hi - gut) > 0.5
}

pdf_lines_to_blocks <- function(l) {
  if (is.null(l) || !nrow(l)) return(new_blocks())
  # Drop running headers, footers and page numbers.
  n_pages <- length(unique(l$page))
  edge <- l$rel < 0.06 | l$rel > 0.94
  norm <- gsub("[0-9]+", "#", squish(l$text))
  if (n_pages >= 3) {
    tab <- table(norm[edge])
    rep_txt <- names(tab)[tab >= max(3, 0.4 * n_pages)]
    l <- l[!(edge & norm %in% rep_txt), , drop = FALSE]
  }
  l <- l[!grepl("^\\W*(page\\s*)?\\d{1,4}\\W*(of\\s*\\d+)?$", l$text,
                ignore.case = TRUE) | l$rel < 0.9, , drop = FALSE]
  if (!nrow(l)) return(new_blocks())
  body <- as.numeric(names(which.max(tapply(nchar(l$text), round(l$size, 1),
                                            sum))))
  txt <- squish(l$text)
  nw <- count_words(txt)
  ends <- grepl("[.,;:]$", txt)
  big <- l$size >= body * 1.12
  head <- nw >= 1 & nw <= 16 & grepl("\\p{L}{2}", txt, perl = TRUE) & (
    (big & grepl("^[\\p{Lu}\\d]", txt, perl = TRUE)) |
      (l$bold & !ends & nw <= 12 & l$size >= body * 0.95) |
      (looks_like_heading(txt) & grepl(rx_known_heading, sub(
        "^\\d+(\\.\\d+)*[.)]?\\s*", "", txt), ignore.case = TRUE)))
  same <- c(FALSE, l$part[-1] == l$part[-nrow(l)])
  gap <- c(0, diff(l$y))
  lead <- stats::median(gap[same & gap > 0])
  if (is.na(lead)) lead <- body * 1.2
  part_left <- stats::ave(l$x, l$part, FUN = function(v) {
    as.numeric(names(which.max(table(round(v)))))
  })
  indent <- l$x - part_left > 0.6 * body & l$x - part_left < 4 * body
  prev_indent <- c(FALSE, indent[-length(indent)])
  # A hanging indent (as in reference lists) starts at the margin instead.
  hanging <- stats::ave(as.numeric(indent), l$part, FUN = mean) > 0.4
  # Inside the reference list the margin is that of the list itself.
  ref_head <- head & grepl(rx_references, txt, ignore.case = TRUE, perl = TRUE)
  in_refs <- !head & cumsum(ref_head) > 0 &
    stats::ave(as.numeric(ref_head), cumsum(head), FUN = max) == 1
  if (sum(in_refs) > 2L) {
    x0 <- stats::ave(l$x[in_refs], l$part[in_refs], FUN = min)
    ind <- l$x[in_refs] - x0 > 0.6 * body
    if (mean(ind) >= 0.2) {
      indent[in_refs] <- ind
      hanging[in_refs] <- TRUE
    }
  }
  new_par <- ifelse(hanging, !indent, indent & !prev_indent)
  prev_end <- c(TRUE, grepl("[.!?:)\"\u201d]$|\\d$", txt[-length(txt)]))
  # A line that stops well before the margin also ends a paragraph.
  part_right <- stats::ave(l$right, l$part, FUN = function(v) {
    stats::quantile(v, 0.9, names = FALSE)
  })
  short <- l$right < part_right - 2 * body
  prev_end <- prev_end | c(TRUE, short[-length(short)])
  change <- c(TRUE, head[-1] != head[-length(head)])
  size_change <- c(TRUE, abs(diff(l$size)) > 0.8 & same[-1])
  start <- change | size_change | (same & gap > 1.45 * lead) |
    (new_par & prev_end) | (!same & prev_end)
  # Indented lines of a hanging list always continue the entry above.
  start[hanging & indent & !change] <- FALSE
  start[1] <- TRUE
  id <- cumsum(start)
  text <- vapply(split(l$text, id), join_lines, "")
  kind <- vapply(split(head, id), all, NA)
  page <- vapply(split(l$page, id), function(p) p[1], 1L)
  out <- new_blocks(text, ifelse(kind, "heading", "paragraph"), page)
  out[nzchar(out$text), , drop = FALSE]
}

# Simple tables: runs of lines with the same number (3+) of spaced columns.
pdf_tables <- function(pages) {
  out <- list()
  used <- character()
  for (p in seq_along(pages)) {
    lines <- strsplit(pages[p], "\n", fixed = TRUE)[[1]]
    cells <- strsplit(stringi::stri_trim_both(lines), "\\s{2,}", perl = TRUE)
    cells[!nzchar(stringi::stri_trim_both(lines))] <- list(character())
    k <- lengths(cells)
    idx <- which(k > 0)
    if (length(idx) < 3) next
    r <- rle(k[idx])
    ends <- cumsum(r$lengths)
    starts <- ends - r$lengths + 1L
    for (j in which(r$values >= 3 & r$lengths >= 3)) {
      rows <- cells[idx[starts[j]:ends[j]]]
      body <- unlist(rows[-1])
      if (mean(nchar(body)) > 25) next
      num <- grepl("^[-+(<\u2212]?[$\u20ac\u00a3]?\\d[\\d.,]*[%)*]*$", body,
                   perl = TRUE)
      if (mean(num) < 0.3) next
      first <- grepl("^[-+(]?\\d", rows[[1]])
      if (mean(first) >= 0.5) rows <- c(list(paste0("V", seq_along(first))), rows)
      out[[paste0("Page ", p, ", table ",
                  sum(startsWith(as.character(names(out)),
                                 paste0("Page ", p, ","))) + 1L)]] <-
        rows_to_table(rows)
      used <- c(used, paste(p, squish(lines[idx[starts[j]:ends[j]]])))
    }
  }
  list(tables = out, lines = used)
}

ocr_pdf_page <- function(path, page, language) {
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp))
  suppressMessages(pdftools::pdf_convert(path, pages = page, dpi = 300,
                                         filenames = tmp, verbose = FALSE))
  ocr_image(tmp, language, page)
}

ocr_image <- function(path, language, page = NA_integer_) {
  txt <- tesseract::ocr(path, engine = tesseract::tesseract(language))
  lines_to_blocks(split_lines(txt), page)
}

read_image <- function(path, ocr_language = "eng", ...) {
  need_pkg("tesseract", "to read text from images")
  list(blocks = ocr_image(path, ocr_language, 1L), tables = list(),
       metadata = list(), pages = 1L)
}

# Unzip an Office or EPUB file into a private temporary directory.
unzip_temp <- function(path) {
  dir <- tempfile("docuviz")
  dir.create(dir)
  ok <- tryCatch(utils::unzip(path, exdir = dir), warning = function(w) NULL,
                 error = function(e) NULL)
  if (!length(ok)) {
    unlink(dir, recursive = TRUE)
    stop("'", basename(path), "' is not a valid ",
         toupper(tools::file_ext(path)), " file.", call. = FALSE)
  }
  dir
}

lname <- function(n) sprintf("*[local-name()='%s']", n)

ooxml_metadata <- function(dir) {
  f <- file.path(dir, "docProps", "core.xml")
  if (!file.exists(f)) return(list())
  kids <- xml2::xml_children(xml2::read_xml(f))
  val <- xml2::xml_text(kids)
  as.list(setNames(val, xml2::xml_name(kids, ns = character()))[nzchar(val)])
}

ooxml_table <- function(node) {
  rows <- xml2::xml_find_all(node, paste0("./", lname("tr")))
  cells <- lapply(rows, function(r) {
    tc <- xml2::xml_find_all(r, paste0("./", lname("tc")))
    vapply(tc, function(cell) {
      t <- xml2::xml_find_all(cell, paste0(".//", lname("p")))
      squish(paste(xml2::xml_text(t), collapse = " "))
    }, "")
  })
  rows_to_table(cells)
}

read_docx <- function(path, ...) {
  dir <- unzip_temp(path)
  on.exit(unlink(dir, recursive = TRUE))
  main <- file.path(dir, "word", "document.xml")
  if (!file.exists(main)) {
    stop("'", basename(path), "' is not a valid DOCX file.", call. = FALSE)
  }
  doc <- xml2::read_xml(main)
  # Style identifiers are localised, but style names are not.
  styles <- c()
  sf <- file.path(dir, "word", "styles.xml")
  if (file.exists(sf)) {
    st <- xml2::xml_find_all(xml2::read_xml(sf), paste0("//", lname("style")))
    nm <- xml2::xml_find_first(st, paste0("./", lname("name")))
    styles <- setNames(tolower(xml2::xml_attr(nm, "val")),
                       xml2::xml_attr(st, "styleId"))
  }
  skip <- sprintf("[not(ancestor::%s) and not(ancestor::%s)]", lname("tbl"),
                  lname("Fallback"))
  nodes <- xml2::xml_find_all(doc, paste0("//", lname("p"), skip, " | //",
                                          lname("tbl"), skip))
  is_tbl <- xml2::xml_name(nodes) == "tbl"
  tables <- lapply(nodes[is_tbl], ooxml_table)
  names(tables) <- sprintf("Table %d", seq_along(tables))
  p <- nodes[!is_tbl]
  text <- vapply(p, function(node) {
    t <- xml2::xml_find_all(node, paste0(
      ".//", lname("t"), " | .//", lname("tab"), "[parent::", lname("r"),
      "] | .//", lname("br")))
    v <- xml2::xml_text(t)
    v[xml2::xml_name(t) != "t"] <- " "
    squish(paste(v, collapse = ""))
  }, "")
  sid <- xml2::xml_attr(xml2::xml_find_first(
    p, paste0("./", lname("pPr"), "/", lname("pStyle"))), "val")
  style <- unname(styles[sid])
  style[is.na(style)] <- tolower(sid[is.na(style)])
  head <- !is.na(style) & grepl("^(heading|title$|subtitle$)", style)
  toc <- !is.na(style) & grepl("^toc", style)
  if (!any(head)) head <- looks_like_heading(text)
  keep <- nzchar(text) & !toc
  brk <- xml2::xml_find_lgl(p, sprintf("boolean(.//%s)",
                                       lname("lastRenderedPageBreak")))
  page <- if (any(brk)) 1L + cumsum(brk) else rep(NA_integer_, length(p))
  meta <- ooxml_metadata(dir)
  app <- file.path(dir, "docProps", "app.xml")
  pages <- NA_integer_
  if (file.exists(app)) {
    pg <- xml2::xml_find_first(xml2::read_xml(app), paste0("//", lname("Pages")))
    pages <- suppressWarnings(as.integer(xml2::xml_text(pg)))
  }
  list(blocks = new_blocks(text[keep], ifelse(head[keep], "heading",
                                              "paragraph"), page[keep]),
       tables = tables, metadata = meta, pages = pages)
}

read_pptx <- function(path, ...) {
  dir <- unzip_temp(path)
  on.exit(unlink(dir, recursive = TRUE))
  pres <- file.path(dir, "ppt", "presentation.xml")
  rels <- file.path(dir, "ppt", "_rels", "presentation.xml.rels")
  if (!file.exists(pres) || !file.exists(rels)) {
    stop("'", basename(path), "' is not a valid PPTX file.", call. = FALSE)
  }
  ids <- xml2::xml_find_all(xml2::read_xml(pres), paste0("//", lname("sldId")))
  rid <- xml2::xml_text(xml2::xml_find_first(
    ids, "./@*[local-name()='id' and namespace-uri()!='']"))
  rel <- xml2::xml_children(xml2::read_xml(rels))
  target <- setNames(xml2::xml_attr(rel, "Target"), xml2::xml_attr(rel, "Id"))
  files <- file.path(dir, "ppt", sub("^/ppt/", "", target[rid]))
  tables <- list()
  blocks <- lapply(seq_along(files), function(i) {
    if (!file.exists(files[i])) return(NULL)
    s <- xml2::read_xml(files[i])
    for (t in xml2::xml_find_all(s, paste0("//", lname("tbl")))) {
      tables[[paste("Slide", i, "table", length(tables) + 1L)]] <<-
        ooxml_table(t)
    }
    sp <- xml2::xml_find_all(s, paste0("//", lname("sp")))
    rbind_all(lapply(sp, function(shape) {
      ph <- xml2::xml_attr(xml2::xml_find_first(
        shape, paste0(".//", lname("ph"))), "type")
      if (!is.na(ph) && ph %in% c("sldNum", "ftr", "dt")) return(NULL)
      p <- xml2::xml_find_all(shape, paste0(".//", lname("p")))
      txt <- vapply(p, function(node) squish(paste(xml2::xml_text(
        xml2::xml_find_all(node, paste0(".//", lname("t")))),
        collapse = "")), "")
      txt <- txt[nzchar(txt)]
      if (!length(txt)) return(NULL)
      title <- !is.na(ph) && ph %in% c("title", "ctrTitle")
      if (title) txt <- paste(txt, collapse = " ")
      new_blocks(txt, if (title) "heading" else "paragraph", i)
    }))
  })
  list(blocks = rbind_all(blocks) %||% new_blocks(), tables = tables,
       metadata = ooxml_metadata(dir), pages = length(files))
}

read_odt <- function(path, ...) {
  dir <- unzip_temp(path)
  on.exit(unlink(dir, recursive = TRUE))
  doc <- xml2::read_xml(file.path(dir, "content.xml"))
  skip <- sprintf("[not(ancestor::%s)]", lname("table"))
  nodes <- xml2::xml_find_all(doc, paste0(
    "//", lname("h"), skip, " | //", lname("p"), skip))
  txt <- squish(xml2::xml_text(nodes))
  head <- xml2::xml_name(nodes) == "h"
  tb <- xml2::xml_find_all(doc, paste0("//", lname("table"), skip))
  tables <- lapply(tb, function(t) {
    rows <- xml2::xml_find_all(t, paste0(".//", lname("table-row")))
    rows_to_table(lapply(rows, function(r) squish(xml2::xml_text(
      xml2::xml_find_all(r, paste0("./", lname("table-cell")))))))
  })
  names(tables) <- sprintf("Table %d", seq_along(tables))
  keep <- nzchar(txt)
  meta <- list()
  mf <- file.path(dir, "meta.xml")
  if (file.exists(mf)) {
    m <- xml2::xml_find_all(xml2::read_xml(mf), paste0(
      "//*[local-name()='title' or local-name()='creator' or ",
      "local-name()='creation-date']"))
    meta <- as.list(setNames(xml2::xml_text(m), xml2::xml_name(
      m, ns = character())))
  }
  list(blocks = new_blocks(txt[keep], ifelse(head[keep], "heading",
                                             "paragraph")),
       tables = tables, metadata = meta, pages = NA_integer_)
}

read_html_file <- function(path, ...) {
  raw <- readBin(path, "raw", file.size(path))
  html_to_doc(xml2::read_html(raw))
}

html_to_doc <- function(doc) {
  xml2::xml_remove(xml2::xml_find_all(
    doc, "//script | //style | //noscript | //nav | //template"))
  heads <- "self::h1 or self::h2 or self::h3 or self::h4 or self::h5 or self::h6"
  block <- paste0(heads, " or self::p or self::li or self::blockquote or ",
                  "self::dd or self::dt or self::figcaption or self::div or ",
                  "self::section or self::article")
  # The innermost block elements that hold text, outside tables.
  nodes <- xml2::xml_find_all(doc, paste0(
    "//body//*[", block, "][not(ancestor::table)][not(.//*[", block, "])]",
    "[not(ancestor::*[", heads, "])]"))
  txt <- squish(xml2::xml_text(nodes))
  if (!any(nzchar(txt))) {
    txt <- squish(xml2::xml_text(xml2::xml_find_all(doc, "//body")))
    kind <- rep("paragraph", length(txt))
  } else {
    kind <- ifelse(grepl("^h[1-6]$", xml2::xml_name(nodes)), "heading",
                   "paragraph")
  }
  tb <- xml2::xml_find_all(doc, "//table[not(.//table)]")
  tables <- lapply(tb, function(t) {
    rows_to_table(lapply(xml2::xml_find_all(t, ".//tr"), function(r) {
      squish(xml2::xml_text(xml2::xml_find_all(r, "./td | ./th")))
    }))
  })
  names(tables) <- sprintf("Table %d", seq_along(tables))
  title <- squish(xml2::xml_text(xml2::xml_find_first(doc, "//head/title")))
  mt <- xml2::xml_find_all(doc, "//head/meta[@name and @content]")
  meta <- as.list(setNames(xml2::xml_attr(mt, "content"),
                           xml2::xml_attr(mt, "name")))
  meta <- meta[!names(meta) %in% c("viewport", "generator")]
  if (!is.na(title) && nzchar(title)) meta <- c(list(title = title), meta)
  # Permalink signs that site generators add to headings
  txt <- sub("\\s*[\u00b6#]$", "", txt)
  keep <- nzchar(txt)
  list(blocks = new_blocks(txt[keep], kind[keep]), tables = tables,
       metadata = meta, pages = NA_integer_)
}

read_epub <- function(path, ...) {
  dir <- unzip_temp(path)
  on.exit(unlink(dir, recursive = TRUE))
  cont <- xml2::read_xml(file.path(dir, "META-INF", "container.xml"))
  opf <- file.path(dir, xml2::xml_attr(xml2::xml_find_first(
    cont, paste0("//", lname("rootfile"))), "full-path"))
  pkg <- xml2::read_xml(opf)
  item <- xml2::xml_find_all(pkg, paste0("//", lname("manifest"), "/",
                                         lname("item")))
  href <- setNames(xml2::xml_attr(item, "href"), xml2::xml_attr(item, "id"))
  nav <- xml2::xml_attr(item, "id")[grepl("\\bnav\\b", xml2::xml_attr(
    item, "properties"))]
  spine <- xml2::xml_attr(xml2::xml_find_all(
    pkg, paste0("//", lname("itemref"))), "idref")
  spine <- setdiff(spine, nav)
  files <- file.path(dirname(opf), utils::URLdecode(paste(
    href[spine], collapse = "\n")))
  files <- file.path(dirname(opf), strsplit(utils::URLdecode(paste(
    href[spine], collapse = "\n")), "\n", fixed = TRUE)[[1]])
  parts <- lapply(files[file.exists(files)], read_html_file)
  tables <- do.call(c, lapply(parts, function(p) unname(p$tables)))
  if (length(tables)) names(tables) <- sprintf("Table %d", seq_along(tables))
  m <- xml2::xml_find_all(pkg, paste0("//", lname("metadata"), "/*[",
    "local-name()='title' or local-name()='creator' or ",
    "local-name()='language' or local-name()='date']"))
  list(blocks = rbind_all(lapply(parts, `[[`, "blocks")) %||% new_blocks(),
       tables = tables %||% list(),
       metadata = as.list(setNames(xml2::xml_text(m), xml2::xml_name(
         m, ns = character()))),
       pages = NA_integer_)
}

read_rtf_file <- function(path, ...) {
  need_pkg("striprtf", "to read RTF files")
  x <- striprtf::read_rtf(path)
  x <- squish(x)
  x <- x[nzchar(x)]
  list(blocks = new_blocks(x, ifelse(looks_like_heading(x), "heading",
                                     "paragraph")),
       tables = list(), metadata = list(), pages = NA_integer_)
}

read_delim_file <- function(path, ...) {
  txt <- read_text_file(path)
  first <- utils::head(split_lines(txt), 20)
  first <- first[nzchar(first)]
  if (!length(first)) stop("'", basename(path), "' is empty.", call. = FALSE)
  # The separator is the candidate that splits the lines most consistently.
  # Quoted text is ignored while counting.
  bare <- gsub("\"[^\"]*\"", "", first)
  score <- vapply(c(",", ";", "\t", "|"), function(s) {
    n <- stringi::stri_count_fixed(bare, s)
    if (min(n) == 0) return(0)
    stats::median(n) / (1 + stats::sd(c(n, n[1])))
  }, 1)
  sep <- if (max(score) > 0) names(score)[which.max(score)] else ","
  d <- utils::read.table(text = txt, sep = sep, header = TRUE, quote = "\"",
                         comment.char = "", fill = TRUE, check.names = FALSE,
                         colClasses = "character", na.strings = c("", "NA"),
                         encoding = "UTF-8", stringsAsFactors = FALSE)
  data_doc(setNames(list(smart_types(d)), basename(path)))
}

read_excel_file <- function(path, ...) {
  need_pkg("readxl", "to read Excel files")
  sheets <- readxl::excel_sheets(path)
  tabs <- lapply(sheets, function(s) {
    d <- suppressMessages(readxl::read_excel(path, sheet = s))
    as.data.frame(d, stringsAsFactors = FALSE)
  })
  names(tabs) <- sheets
  data_doc(lapply(tabs[vapply(tabs, function(d) nrow(d) > 0 && ncol(d) > 0,
                              NA)], smart_types))
}

# Free-text columns in a data file are analysed as text as well.
is_free_text <- function(v) {
  if (!is.character(v)) return(FALSE)
  v <- v[!is.na(v)]
  length(v) > 0 && stats::median(count_words(v)) >= 5 &&
    length(unique(v)) >= min(20, 0.5 * length(v))
}

data_doc <- function(tables) {
  blocks <- rbind_all(lapply(tables, function(d) {
    ft <- names(d)[vapply(d, is_free_text, NA)]
    rbind_all(lapply(ft, function(col) {
      v <- d[[col]][!is.na(d[[col]]) & nzchar(d[[col]])]
      rbind(new_blocks(col, "heading"), new_blocks(v))
    }))
  }))
  list(blocks = blocks %||% new_blocks(), tables = tables, metadata = list(),
       pages = NA_integer_)
}

format_table <- data.frame(
  extension = c("pdf", "docx", "pptx", "odt", "rtf", "epub", "html", "htm",
                "xhtml", "md", "markdown", "rmd", "qmd", "txt", "text", "log",
                "csv", "tsv", "xlsx", "xls", "png", "jpg", "jpeg", "tif",
                "tiff", "bmp"),
  format = c("PDF", "Word", "PowerPoint", "OpenDocument Text", "Rich Text",
             "EPUB", "HTML", "HTML", "HTML", "Markdown", "Markdown",
             "R Markdown", "Quarto", "Plain text", "Plain text", "Plain text",
             "Delimited data", "Delimited data", "Excel", "Excel",
             rep("Image (OCR)", 6)),
  needs = c(rep("", 4), "striprtf", rep("", 13), "readxl", "readxl",
            rep("tesseract", 6)),
  stringsAsFactors = FALSE)

reader_for <- function(ext) {
  if (!is.null(registry$reader[[ext]])) {
    fun <- registry$reader[[ext]]
    return(function(path, ...) custom_doc(fun(path)))
  }
  switch(
    ext,
    pdf = read_pdf, docx = read_docx, pptx = read_pptx, odt = read_odt,
    rtf = read_rtf_file, epub = read_epub,
    html = , htm = , xhtml = read_html_file,
    md = , markdown = , rmd = , qmd = read_markdown,
    txt = , text = , log = read_plain,
    csv = , tsv = read_delim_file,
    xlsx = , xls = read_excel_file,
    png = , jpg = , jpeg = , tif = , tiff = , bmp = read_image,
    NULL)
}

custom_doc <- function(r) {
  if (is.data.frame(r)) return(data_doc(list(Table = r)))
  if (is.character(r)) r <- list(blocks = new_blocks(r))
  if (!is.list(r)) {
    stop("A custom reader must return text, a data frame or a list.",
         call. = FALSE)
  }
  b <- r$blocks
  if (is.character(b)) b <- new_blocks(b)
  if (is.data.frame(b)) {
    b <- new_blocks(b$text, b$kind %||% "paragraph", b$page %||% NA_integer_)
  }
  list(blocks = b %||% new_blocks(), tables = r$tables %||% list(),
       metadata = r$metadata %||% list(), pages = r$pages %||% NA_integer_)
}
