# Internal helpers -----------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

need_pkg <- function(pkg, why) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package '", pkg, "' is needed ", why, ". Install it with ",
         "install.packages(\"", pkg, "\").", call. = FALSE)
  }
  invisible(TRUE)
}

has_pkg <- function(pkg) requireNamespace(pkg, quietly = TRUE)

check_count <- function(x, name, min = 1) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < min) {
    stop("`", name, "` must be a single number of at least ", min, ".",
         call. = FALSE)
  }
  if (is.infinite(x)) x else as.integer(x)
}

check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop("`", name, "` must be TRUE or FALSE.", call. = FALSE)
  }
  x
}

# Evaluate `expr` with a fixed RNG seed and leave the user's RNG state alone.
with_seed <- function(seed, expr) {
  if (is.null(seed)) return(expr)
  env <- globalenv()
  old <- get0(".Random.seed", envir = env, inherits = FALSE)
  on.exit({
    if (is.null(old)) {
      if (exists(".Random.seed", envir = env, inherits = FALSE)) {
        rm(".Random.seed", envir = env)
      }
    } else {
      env[[".Random.seed"]] <- old
    }
  })
  set.seed(seed)
  expr
}

rbind_all <- function(l) {
  l <- l[!vapply(l, is.null, logical(1))]
  if (!length(l)) return(NULL)
  out <- do.call(rbind, unname(l))
  rownames(out) <- NULL
  out
}

head_n <- function(d, n) d[seq_len(min(n, nrow(d))), , drop = FALSE]

squish <- function(x) {
  stringi::stri_trim_both(stringi::stri_replace_all_regex(x, "\\s+", " "))
}

count_words <- function(x) {
  n <- stringi::stri_count_words(x)
  n[is.na(n)] <- 0L
  n
}

truncate_text <- function(x, width = 40) {
  long <- !is.na(x) & nchar(x) > width
  x[long] <- paste0(stringi::stri_trim_right(substr(x[long], 1, width - 3)),
                    "...")
  x
}

# Shorten labels and keep them unique, so that factor levels stay valid.
short_labels <- function(x, width = 32) {
  u <- unique(x)
  s <- make.unique(truncate_text(u, width), sep = " #")
  s[match(x, u)]
}

fmt_num <- function(x, digits = 2) {
  out <- ifelse(is.na(x), "", ifelse(
    x == round(x) & abs(x) < 1e15,
    formatC(x, format = "f", digits = 0, big.mark = ","),
    formatC(x, format = "f", digits = digits, big.mark = ",")))
  out
}

html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

base64_file <- function(path) {
  r <- as.integer(readBin(path, "raw", file.size(path)))
  n <- length(r)
  pad <- (3L - n %% 3L) %% 3L
  m <- matrix(c(r, rep(0L, pad)), nrow = 3)
  v <- m[1, ] * 65536L + m[2, ] * 256L + m[3, ]
  idx <- rbind(v %/% 262144L, (v %/% 4096L) %% 64L, (v %/% 64L) %% 64L,
               v %% 64L)
  ch <- c(LETTERS, letters, 0:9, "+", "/")[idx + 1L]
  if (pad) ch[length(ch) - seq_len(pad) + 1L] <- "="
  paste(ch, collapse = "")
}

# Cosine similarity between the rows of a matrix.
cosine_rows <- function(m) {
  len <- sqrt(rowSums(m^2))
  len[len == 0] <- 1
  s <- tcrossprod(m / len)
  s[s > 1] <- 1
  s
}

# Smoothed inverse document frequency weighting of a units x terms matrix.
tfidf_matrix <- function(m) {
  df <- colSums(m > 0)
  idf <- log((1 + nrow(m)) / (1 + df)) + 1
  tf <- m / pmax(rowSums(m), 1)
  sweep(tf, 2, idf, `*`)
}

# Units x terms count matrix from parallel vectors.
count_matrix <- function(unit, term, units = unique(unit),
                         terms = sort(unique(term))) {
  i <- match(unit, units)
  j <- match(term, terms)
  ok <- !is.na(i) & !is.na(j)
  m <- matrix(tabulate(i[ok] + (j[ok] - 1L) * length(units),
                       length(units) * length(terms)),
              nrow = length(units), ncol = length(terms),
              dimnames = list(units, terms))
  m
}
