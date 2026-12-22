#' Draw word clouds
#'
#' Draws one word cloud for the whole text, or a panel of clouds that
#' compares documents, sections or topics.
#'
#' Clouds are good for a first impression, but word length and colour distort
#' how large a word appears. Use [doc_frequency()] or the `"frequency"` plot
#' of [doc_visualise()] when exact comparison matters.
#'
#' @param x A file path, or the result of [doc_read()], [doc_clean()] or
#'   [doc_analyse()].
#' @param by `"none"` for a single cloud, or one cloud per `"document"`,
#'   `"section"`, `"segment"` or `"topic"`.
#' @param weight Size words by `"frequency"`, or by `"tfidf"` to emphasise what
#'   is distinctive about each group. Ignored for topics.
#' @param top Number of words per cloud.
#' @param phrases Use two-word phrases instead of single words?
#' @param shape Outline of the cloud: `"circle"`, `"square"`, `"diamond"`,
#'   `"triangle"`, `"pentagon"`, `"star"` or `"heart"`. An outline is easier to
#'   recognise with many words.
#' @param colours Colours from least to most frequent.
#' @param max_size Upper limit for the height of the largest word, in
#'   millimetres. Words are made smaller together until all of them fit, so
#'   the cloud adapts to the size of the figure and no word is dropped.
#' @param rotate Share of words to turn by 90 degrees, between 0 and 1.
#' @param max_groups Largest number of panels.
#' @param interactive Return an interactive cloud made with 'wordcloud2'?
#'   Only for `by = "none"`.
#' @param seed Seed for the placement of the words.
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return A `ggplot` object, or an HTML widget if `interactive = TRUE`.
#' @export
#' @examples
#' res <- doc_analyse(doc_example("article.docx"), topics = 3)
#' doc_wordcloud(res, top = 40)
#' \donttest{
#' doc_wordcloud(res, shape = "star", rotate = 0.2)
#' doc_wordcloud(res, by = "topic", top = 15)
#' }
doc_wordcloud <- function(x, by = c("none", "document", "section", "segment",
                                    "topic"),
                          weight = c("frequency", "tfidf"), top = 80,
                          phrases = FALSE, shape = "circle",
                          colours = c("#519ced", "#2370cd", "#0e3d7e"),
                          max_size = NULL, rotate = 0, max_groups = 6,
                          interactive = FALSE, seed = 1, ...) {
  by <- match.arg(by)
  weight <- match.arg(weight)
  shape <- match.arg(shape, c("circle", names(cloud_shapes)))
  top <- check_count(top, "top", 2)
  max_groups <- check_count(max_groups, "max_groups")
  if (!is.numeric(rotate) || length(rotate) != 1L || is.na(rotate) ||
      rotate < 0 || rotate > 1) {
    stop("`rotate` must be a number between 0 and 1.", call. = FALSE)
  }
  check_flag(phrases, "phrases")
  if (check_flag(interactive, "interactive") && by != "none") {
    stop("Interactive clouds are only available for `by = \"none\"`.",
         call. = FALSE)
  }
  if (by == "topic") {
    t <- if (inherits(x, "docuviz") && !is.null(x$topics)) x$topics else NULL
    if (is.null(t) || top > max(t$terms$rank)) {
      k <- if (is.null(t)) "auto" else t$k
      m <- if (is.null(t)) "nmf" else t$method
      t <- doc_topics(as_tokens(x, ...), k = k, method = m, top_terms = top)
    }
    d <- data.frame(group = paste0("Topic ", t$terms$topic),
                    term = t$terms$term, value = t$terms$weight,
                    stringsAsFactors = FALSE)
    d <- d[d$value > 0, ]
  } else {
    tokens <- as_tokens(x, ...)
    f <- if (phrases) {
      doc_ngrams(tokens, 2, top = Inf, by = by, min_count = 1)
    } else {
      doc_frequency(tokens, top = Inf, by = by)
    }
    if (!nrow(f)) stop("There are no words to draw.", call. = FALSE)
    n <- tapply(f$count, factor(f$group, unique(f$group)), sum)
    keep <- names(n)[n >= if (by == "none") 1 else 15]
    if (!length(keep)) keep <- names(n)
    if (length(keep) > max_groups) {
      big <- names(sort(-n[keep]))[seq_len(max_groups)]
      keep <- keep[keep %in% big]
    }
    f <- f[f$group %in% keep, ]
    f$value <- f$count
    if (weight == "tfidf" && length(keep) > 1L) {
      df <- table(f$term)
      f$value <- f$per_1000 * (log((1 + length(keep)) /
                                     (1 + as.numeric(df[f$term]))) + 1)
      f <- f[order(match(f$group, keep), -f$value, f$term), ]
      f$rank <- stats::ave(seq_len(nrow(f)), f$group, FUN = seq_along)
    }
    d <- f[f$rank <= top, c("group", "term", "value")]
  }
  if (interactive) {
    need_pkg("wordcloud2", "for interactive word clouds")
    w <- data.frame(word = d$term, freq = d$value)
    pal <- grDevices::colorRampPalette(rev(colours))(nrow(w))
    return(wordcloud2::wordcloud2(w, color = pal, shape = switch(
      shape, heart = "cardioid", triangle = "triangle", square = "circle",
      shape), rotateRatio = rotate, shuffle = FALSE))
  }
  groups <- unique(d$group)
  d$group <- factor(d$group, groups, short_labels(groups, 40))
  # Scale within each panel so that every cloud uses its full space.
  d$size <- d$value / stats::ave(d$value, d$group, FUN = max)
  n_g <- length(groups)
  max_size <- max_size %||% if (n_g == 1L) 20 else 14
  if (!is.numeric(max_size) || length(max_size) != 1L || max_size <= 0) {
    stop("`max_size` must be a single positive number.", call. = FALSE)
  }
  d$angle <- with_seed(seed, 90 * (stats::runif(nrow(d)) < rotate))
  p <- ggplot(d, aes(0, 0, label = .data$term, size = .data$size,
                     colour = .data$size, angle = .data$angle)) +
    ggplot2::layer(geom = GeomCloud, stat = "identity", position = "identity",
                   params = list(shape = shape), show.legend = FALSE) +
    ggplot2::scale_size_area(max_size = max_size) +
    ggplot2::scale_colour_gradientn(colours = colours) +
    theme_docuviz() + blank_panel()
  if (n_g > 1L) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$group))
  }
  p + ggplot2::labs(title = if (by == "none") "Word cloud" else {
    paste("Word cloud by", by)
  }, x = NULL, y = NULL)
}

# Word cloud layer -----------------------------------------------------------
# Words are placed when the plot is drawn, because only then are the panel size
# and the true width of each word known.

GeomCloud <- ggplot2::ggproto(
  "GeomCloud", ggplot2::Geom,
  required_aes = c("x", "y", "label", "size"),
  default_aes = aes(colour = "black", angle = 0, family = "",
                    fontface = "bold"),
  draw_panel = function(data, panel_params, coord, shape = "circle") {
    data <- data[order(-data$size), ]
    grid::gTree(words = data, shape = shape, cl = "docuviz_cloud")
  },
  draw_key = ggplot2::draw_key_blank)

#' @importFrom grid makeContent
#' @export
makeContent.docuviz_cloud <- function(x) {
  w <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  h <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  d <- x$words
  pt <- ggplot2::.pt
  # Measure every word once; metrics scale with the font size.
  m <- vapply(seq_len(nrow(d)), function(i) {
    g <- grid::textGrob(d$label[i], gp = grid::gpar(
      fontsize = d$size[i] * pt, fontface = d$fontface[i],
      fontfamily = d$family[i]))
    c(grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
      grid::convertHeight(grid::grobAscent(g), "mm", valueOnly = TRUE),
      grid::convertHeight(grid::grobDescent(g), "mm", valueOnly = TRUE))
  }, numeric(3))
  turn <- d$angle != 0
  scale <- 1
  for (try in seq_len(40L)) {
    pos <- place_words(m[1, ] * scale, (m[2, ] + m[3, ]) * scale, turn, w, h,
                       x$shape)
    if (!is.null(pos)) break
    scale <- scale * 0.92
  }
  if (is.null(pos)) return(x)
  asc <- m[2, ] * scale
  len <- m[1, ] * scale
  # Anchor each word at the left end of its baseline.
  bx <- ifelse(turn, pos$x - (asc + m[3, ] * scale) / 2 + asc, pos$x - len / 2)
  by <- ifelse(turn, pos$y - len / 2,
               pos$y - (asc + m[3, ] * scale) / 2 + m[3, ] * scale)
  grid::setChildren(x, grid::gList(grid::textGrob(
    d$label, grid::unit(bx + w / 2, "mm"), grid::unit(by + h / 2, "mm"),
    hjust = 0, vjust = 0, rot = d$angle, gp = grid::gpar(
      fontsize = d$size * pt * scale, fontface = d$fontface,
      fontfamily = d$family, col = d$colour))))
}

# Corner points of the outlines, in a square from -1 to 1.
regular <- function(n, r = 1, start = pi / 2) {
  a <- start + 2 * pi * (seq_len(n) - 1) / n
  r <- rep_len(r, n)
  cbind(r * cos(a), r * sin(a))
}

cloud_shapes <- list(
  square = cbind(c(1, -1, -1, 1), c(1, 1, -1, -1)),
  diamond = regular(4), triangle = regular(3) + cbind(rep(0, 3), -0.2),
  pentagon = regular(5), star = regular(10, c(1, 0.5)),
  heart = local({
    t <- seq(0, 2 * pi, length.out = 73)[-73]
    cbind(sin(t)^3, (13 * cos(t) - 5 * cos(2 * t) - 2 * cos(3 * t) -
                       cos(4 * t)) / 16 + 0.1)
  }))

# Distance from the centre to the outline in each direction.
outline_radius <- function(shape, theta) {
  if (shape == "circle") return(rep(1, length(theta)))
  v <- cloud_shapes[[shape]]
  n <- nrow(v)
  u <- v[c(2:n, 1), , drop = FALSE]
  e <- u - v
  out <- rep(0, length(theta))
  for (i in seq_len(n)) {
    det <- cos(theta) * e[i, 2] - sin(theta) * e[i, 1]
    r <- (v[i, 1] * e[i, 2] - v[i, 2] * e[i, 1]) / det
    s <- (v[i, 1] * sin(theta) - v[i, 2] * cos(theta)) / det
    ok <- is.finite(r) & r > 0 & s >= -1e-9 & s <= 1 + 1e-9
    out[ok] <- pmax(out[ok], r[ok])
  }
  out
}

# Place boxes from the centre outwards. NULL if they do not all fit.
place_words <- function(len, high, turn, w, h, shape, gap = 0.5) {
  bw <- ifelse(turn, high, len) / 2 + gap
  bh <- ifelse(turn, len, high) / 2 + gap / 2
  rx <- w / 2
  ry <- h / 2
  if (shape == "circle") {
    rx <- min(rx, 1.8 * ry)
    ry <- min(ry, 1.8 * rx)
  } else {
    rx <- ry <- min(rx, ry)
  }
  if (sum(4 * bw * bh) > 2.4 * rx * ry) return(NULL)
  # Candidate centres on a spiral with an even spacing.
  step <- max(0.8, min(rx, ry) / 36)
  a <- step / (2 * pi)
  k <- ceiling(pi * max(rx, ry)^2 / step^2 * 1.1)
  th <- sqrt(2 * seq(0, k) * step / a)
  px <- a * th * cos(th) * rx / max(rx, ry)
  py <- a * th * sin(th) * ry / max(rx, ry)
  tab <- seq(-pi, pi, length.out = 1441)
  rad <- outline_radius(shape, tab)
  inside <- function(x, y) {
    u <- x / rx
    v <- y / ry
    i <- 1L + round((atan2(v, u) + pi) / (2 * pi) * 1440)
    sqrt(u^2 + v^2) <= rad[i]
  }
  n <- length(len)
  x <- y <- numeric(n)
  for (i in seq_len(n)) {
    ok <- inside(px - bw[i], py - bh[i]) & inside(px + bw[i], py - bh[i]) &
      inside(px - bw[i], py + bh[i]) & inside(px + bw[i], py + bh[i])
    cx <- px[ok]
    cy <- py[ok]
    for (j in seq_len(i - 1L)) {
      free <- abs(cx - x[j]) >= bw[i] + bw[j] | abs(cy - y[j]) >= bh[i] + bh[j]
      cx <- cx[free]
      cy <- cy[free]
      if (!length(cx)) return(NULL)
    }
    if (!length(cx)) return(NULL)
    x[i] <- cx[1]
    y[i] <- cy[1]
    if (i < n) {
      # No later word can use a centre this close to the one just placed.
      r <- (i + 1L):n
      live <- abs(px - x[i]) >= bw[i] + min(bw[r]) |
        abs(py - y[i]) >= bh[i] + min(bh[r])
      px <- px[live]
      py <- py[live]
    }
  }
  list(x = x, y = y)
}
