#' Read documents into a common structure
#'
#' Reads one or more documents, detects headings, sections and tables, and
#' returns a corpus that every other docuViz function understands.
#'
#' The format is recognised from the file extension; see [doc_formats()].
#' Headings come from the document's own structure where the format has one
#' (Word styles, HTML tags, slide titles, Markdown). For PDF files they are
#' inferred from font size, weight and wording, and two-column pages are read
#' column by column. Structure recovered from a PDF is therefore an
#' approximation.
#'
#' Tables are kept apart from the text. Delimited and Excel files are treated
#' as data, but a column that holds free text, such as open survey answers, is
#' also analysed as text.
#'
#' @param path A character vector of file paths, a directory, a web address
#'   starting with `http://` or `https://`, or a data frame.
#' @param text A character vector of literal text to analyse instead of files.
#'   Each element becomes one document, and names become document names.
#' @param recursive Search sub-directories when `path` is a directory?
#' @param ocr `"auto"` reads scanned PDF pages with the 'tesseract' package if
#'   it is installed, `TRUE` requires it and `FALSE` turns it off.
#' @param ocr_language Language code for 'tesseract', for example `"eng"` or
#'   `"por"`.
#'
#' @return An object of class `doc_corpus`: a list with the data frames
#'   `documents` (one row per document), `blocks` (one row per heading or
#'   paragraph) and `metadata`, and the list `tables`.
#' @seealso [doc_extract()] to pull out parts of the result.
#' @export
#' @examples
#' corpus <- doc_read(doc_example("article.docx"))
#' corpus
#' head(corpus$blocks[, c("section_title", "kind", "text")], 3)
#'
#' doc_read(text = c(first = "A short text.", second = "Another short text."))
doc_read <- function(path = NULL, text = NULL, recursive = FALSE, ocr = "auto",
                     ocr_language = "eng") {
  if (!(isTRUE(ocr) || isFALSE(ocr) || identical(ocr, "auto"))) {
    stop("`ocr` must be \"auto\", TRUE or FALSE.", call. = FALSE)
  }
  if (is.null(path) == is.null(text)) {
    stop("Supply either `path` or `text`.", call. = FALSE)
  }
  if (!is.null(text)) {
    if (!is.character(text) || !length(text)) {
      stop("`text` must be a character vector.", call. = FALSE)
    }
    text <- enc2utf8(ifelse(is.na(text), "", text))
    nm <- names(text) %||% paste("Text", seq_along(text))
    parts <- lapply(text, function(t) {
      t <- stringi::stri_replace_all_regex(t, "\\r\\n?", "\n")
      list(blocks = lines_to_blocks(split_lines(t)), tables = list(),
           metadata = list(), pages = NA_integer_)
    })
    return(build_corpus(parts, nm, rep("Text", length(text)),
                        rep(NA_character_, length(text))))
  }
  if (is.data.frame(path)) {
    d <- as.data.frame(path, stringsAsFactors = FALSE)
    d[] <- lapply(d, function(v) if (is.factor(v)) as.character(v) else v)
    return(build_corpus(list(data_doc(list(Data = d))), "Data", "Data frame",
                        NA_character_))
  }
  if (!is.character(path) || !length(path) || anyNA(path)) {
    stop("`path` must be a character vector of file paths.", call. = FALSE)
  }
  files <- expand_paths(path, check_flag(recursive, "recursive"))
  parts <- vector("list", length(files))
  for (i in seq_along(files)) {
    parts[[i]] <- read_one(files[i], ocr, ocr_language)
  }
  ext <- vapply(parts, `[[`, "", "ext")
  known <- format_table$format[match(ext, format_table$extension)]
  known[is.na(known)] <- toupper(ext[is.na(known)])
  nm <- vapply(files, function(f) {
    if (is_url(f)) return(sub("^https?://", "", f))
    tools::file_path_sans_ext(basename(f))
  }, "", USE.NAMES = FALSE)
  if (anyDuplicated(nm)) {
    dup <- nm %in% nm[duplicated(nm)] & !is_url(files)
    nm[dup] <- basename(files[dup])
  }
  build_corpus(parts, nm, known, files)
}

is_url <- function(x) grepl("^https?://", x)

expand_paths <- function(path, recursive) {
  out <- lapply(path, function(p) {
    if (is_url(p)) return(p)
    if (dir.exists(p)) {
      f <- list.files(p, full.names = TRUE, recursive = recursive)
      ext <- tolower(tools::file_ext(f))
      f <- f[ext %in% c(format_table$extension, names(registry$reader)) &
               !startsWith(basename(f), "~$")]
      if (!length(f)) {
        stop("No supported documents found in '", p, "'.", call. = FALSE)
      }
      return(f)
    }
    if (!file.exists(p)) stop("File not found: '", p, "'.", call. = FALSE)
    p
  })
  unlist(out)
}

read_one <- function(file, ocr, ocr_language) {
  local <- file
  if (is_url(file)) {
    ext <- tolower(tools::file_ext(sub("[?#].*$", "", file)))
    if (is.null(reader_for(ext))) ext <- "html"
    local <- tempfile(fileext = paste0(".", ext))
    on.exit(unlink(local))
    ok <- tryCatch(utils::download.file(file, local, mode = "wb",
                                        quiet = TRUE),
                   error = function(e) 1L, warning = function(w) 1L)
    if (!identical(as.integer(ok), 0L)) {
      stop("Could not download '", file, "'.", call. = FALSE)
    }
  }
  ext <- tolower(tools::file_ext(local))
  reader <- reader_for(ext)
  if (is.null(reader)) {
    hint <- switch(ext,
                   doc = " Save it as .docx first.",
                   ppt = " Save it as .pptx first.",
                   " See doc_formats() for the formats that can be read.")
    stop("Cannot read '", basename(file), "': unsupported format.", hint,
         call. = FALSE)
  }
  r <- tryCatch(
    reader(local, ocr = ocr, ocr_language = ocr_language),
    error = function(e) {
      stop("Could not read '", basename(file), "': ", conditionMessage(e),
           call. = FALSE)
    })
  r$ext <- ext
  r
}

build_corpus <- function(parts, names, formats, paths) {
  ids <- make.unique(ifelse(nzchar(names), names, "Untitled"), sep = " ")
  blocks <- metadata <- vector("list", length(parts))
  tables <- list()
  for (i in seq_along(parts)) {
    p <- parts[[i]]
    b <- p$blocks
    b$text <- stringi::stri_trans_nfc(stringi::stri_enc_toutf8(
      b$text, validate = TRUE))
    b <- b[nzchar(b$text), , drop = FALSE]
    n <- nrow(b)
    if (n) {
      sec <- cumsum(b$kind == "heading")
      ttl <- c("(Opening text)", b$text[b$kind == "heading"])[sec + 1L]
      ref <- ref_sections(sec, ttl)
      blocks[[i]] <- data.frame(
        doc_id = ids[i], block = seq_len(n), page = b$page, section = sec,
        section_title = ttl, kind = b$kind, references = ref, text = b$text,
        stringsAsFactors = FALSE)
    }
    tb <- p$tables
    tb <- tb[vapply(tb, function(d) is.data.frame(d) && nrow(d) > 0, NA)]
    for (nm in names(tb)) {
      tables[[length(tables) + 1L]] <- list(doc_id = ids[i], name = nm,
                                            data = tb[[nm]])
    }
    m <- p$metadata
    m <- m[lengths(m) == 1L]
    m <- m[!is.na(m) & nzchar(vapply(m, as.character, ""))]
    if (length(m)) {
      metadata[[i]] <- data.frame(
        doc_id = ids[i], field = names(m),
        value = vapply(m, function(v) as.character(v), ""),
        stringsAsFactors = FALSE)
    }
  }
  blocks <- rbind_all(blocks) %||% data.frame(
    doc_id = character(), block = integer(), page = integer(),
    section = integer(), section_title = character(), kind = character(),
    references = logical(), text = character(), stringsAsFactors = FALSE)
  metadata <- rbind_all(metadata) %||% data.frame(
    doc_id = character(), field = character(), value = character(),
    stringsAsFactors = FALSE)
  n_tab <- vapply(ids, function(d) {
    sum(vapply(tables, function(t) t$doc_id == d, NA))
  }, 1L)
  has_text <- ids %in% blocks$doc_id
  type <- ifelse(has_text & n_tab > 0, "mixed",
                 ifelse(n_tab > 0, "data", ifelse(has_text, "text", "empty")))
  documents <- data.frame(
    doc_id = ids, format = formats, type = type,
    pages = vapply(parts, function(p) as.integer(p$pages %||% NA), 1L),
    tables = unname(n_tab), path = paths, stringsAsFactors = FALSE)
  if (all(type == "empty")) {
    warning("No text or tables were found.", call. = FALSE)
  }
  structure(list(documents = documents, blocks = blocks, tables = tables,
                 metadata = metadata), class = "doc_corpus")
}

# TRUE for blocks that belong to a reference list.
ref_sections <- function(sec, title) {
  is_ref <- grepl(rx_references, squish(title), ignore.case = TRUE,
                  perl = TRUE)
  sec %in% unique(sec[is_ref])
}

as_corpus <- function(x) {
  if (inherits(x, "docuviz")) return(x$corpus)
  if (inherits(x, "doc_corpus")) return(x)
  if (is.character(x) || is.data.frame(x)) return(doc_read(x))
  stop("`x` must be a file path or the result of doc_read() or ",
       "doc_analyse().", call. = FALSE)
}

need_text <- function(corpus) {
  if (!nrow(corpus$blocks)) {
    stop("There is no text to analyse in this document.", call. = FALSE)
  }
  corpus
}

#' @export
print.doc_corpus <- function(x, ...) {
  d <- x$documents
  cat("<doc_corpus> ", nrow(d), if (nrow(d) == 1) " document" else " documents",
      "\n", sep = "")
  b <- x$blocks
  show <- data.frame(
    document = truncate_text(d$doc_id, 32), format = d$format, type = d$type,
    headings = vapply(d$doc_id, function(i) {
      sum(b$doc_id == i & b$kind == "heading")
    }, 1L),
    words = vapply(d$doc_id, function(i) sum(count_words(
      b$text[b$doc_id == i])), 1),
    tables = d$tables, stringsAsFactors = FALSE)
  print(head_n(show, 20), row.names = FALSE)
  if (nrow(show) > 20) cat("... and", nrow(show) - 20, "more\n")
  invisible(x)
}

#' Supported document formats
#'
#' @return A data frame with the columns `extension`, `format`, `needs` (an
#'   optional package required for the format, or an empty string) and
#'   `available` (whether the format can be read in this session).
#' @export
#' @examples
#' doc_formats()
doc_formats <- function() {
  out <- format_table
  out$available <- vapply(out$needs, function(p) !nzchar(p) || has_pkg(p), NA,
                          USE.NAMES = FALSE)
  extra <- names(registry$reader)
  if (length(extra)) {
    out <- out[!out$extension %in% extra, ]
    out <- rbind(out, data.frame(extension = extra, format = "Custom reader",
                                 needs = "", available = TRUE,
                                 stringsAsFactors = FALSE))
    rownames(out) <- NULL
  }
  out
}

#' Example documents
#'
#' Returns the path of a small document shipped with the package. The texts
#' and the survey data were written for docuViz; the survey data are simulated.
#'
#' @param name File name of an example, or `NULL` to list them all.
#'
#' @return A file path, or a character vector of file names if `name` is
#'   `NULL`.
#' @export
#' @examples
#' doc_example()
#' doc_example("survey.csv")
doc_example <- function(name = NULL) {
  dir <- system.file("extdata", package = "docuViz", mustWork = TRUE)
  files <- list.files(dir)
  if (is.null(name)) return(files)
  if (!is.character(name) || length(name) != 1L || !name %in% files) {
    stop("`name` must be one of: ", paste(files, collapse = ", "), ".",
         call. = FALSE)
  }
  file.path(dir, name)
}

#' Extract parts of a document
#'
#' @param x A file path, or the result of [doc_read()] or [doc_analyse()].
#' @param what The part to return: `"text"` (one string per document),
#'   `"paragraphs"`, `"headings"`, `"sections"` (one row per section with its
#'   full text), `"tables"` or `"metadata"`.
#'
#' @return A named character vector for `"text"`, a named list of data frames
#'   for `"tables"` and a data frame otherwise.
#' @export
#' @examples
#' path <- doc_example("article.docx")
#' doc_extract(path, "headings")
#' doc_extract(path, "tables")
doc_extract <- function(x, what = c("text", "paragraphs", "headings",
                                    "sections", "tables", "metadata")) {
  what <- match.arg(what)
  corpus <- as_corpus(x)
  b <- corpus$blocks
  ids <- corpus$documents$doc_id
  switch(
    what,
    text = vapply(setNames(ids, ids), function(d) {
      paste(b$text[b$doc_id == d], collapse = "\n\n")
    }, ""),
    paragraphs = {
      out <- b[b$kind == "paragraph",
               c("doc_id", "page", "section_title", "text")]
      rownames(out) <- NULL
      out
    },
    headings = {
      out <- b[b$kind == "heading", c("doc_id", "page", "section", "text")]
      rownames(out) <- NULL
      out
    },
    sections = {
      key <- paste(match(b$doc_id, ids), b$section)
      out <- lapply(split(b, factor(key, unique(key))), function(s) {
        t <- s$text[s$kind == "paragraph"]
        data.frame(doc_id = s$doc_id[1], section = s$section[1],
                   section_title = s$section_title[1],
                   words = sum(count_words(t)),
                   text = paste(t, collapse = "\n\n"),
                   stringsAsFactors = FALSE)
      })
      rbind_all(out) %||% data.frame(
        doc_id = character(), section = integer(),
        section_title = character(), words = integer(), text = character())
    },
    tables = {
      multi <- length(ids) > 1L
      nm <- vapply(corpus$tables, function(t) {
        if (multi) paste(t$doc_id, t$name, sep = ": ") else t$name
      }, "")
      setNames(lapply(corpus$tables, `[[`, "data"), nm)
    },
    metadata = corpus$metadata)
}
