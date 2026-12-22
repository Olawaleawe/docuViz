# Colours --------------------------------------------------------------------
pal_cat <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17",
             "#6a4ce2", "#ec4647")
pal_seq <- c("#f3f8fe", "#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e")
col_main <- pal_cat[1]
col_pos <- "#257de0"
col_neg <- "#ec4647"
col_mid <- "#d5d5d5"
ink <- "#191919"
ink2 <- "#666666"

#' A clean plot theme
#'
#' The 'ggplot2' theme used by all docuViz plots.
#'
#' @param base_size Base font size in points.
#'
#' @return A 'ggplot2' theme object.
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_docuviz()
theme_docuviz <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", colour = ink,
                                         size = base_size * 1.25),
      plot.subtitle = ggplot2::element_text(colour = ink2),
      plot.caption = ggplot2::element_text(colour = ink2, hjust = 0),
      plot.title.position = "plot", plot.caption.position = "plot",
      axis.text = ggplot2::element_text(colour = ink2),
      axis.title = ggplot2::element_text(colour = ink2),
      strip.text = ggplot2::element_text(face = "bold", colour = ink,
                                         hjust = 0),
      strip.clip = "off",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#ececec",
                                               linewidth = 0.3),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_text(colour = ink2),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(10, 14, 10, 10))
}

no_y_grid <- function() {
  ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

no_grid <- function() {
  ggplot2::theme(panel.grid.major = ggplot2::element_blank())
}

blank_panel <- function() {
  no_grid() + ggplot2::theme(axis.text = ggplot2::element_blank(),
                             axis.title = ggplot2::element_blank())
}

# Horizontal bars, largest at the top, with the value at the end.
bar_plot <- function(d, label, value, title, subtitle = NULL, xlab = NULL,
                     digits = 0) {
  d <- data.frame(label = factor(d[[label]], rev(unique(d[[label]]))),
                  value = d[[value]])
  ggplot(d, aes(x = .data$value, y = .data$label)) +
    ggplot2::geom_col(fill = col_main, width = 0.7) +
    ggplot2::geom_text(aes(label = fmt_num(.data$value, digits)),
                       hjust = -0.25, size = 3, colour = ink2) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0, 0.12))) +
    ggplot2::labs(title = title, subtitle = subtitle, x = xlab, y = NULL) +
    theme_docuviz() + no_y_grid()
}

# Bars in facets, ordered within each facet.
facet_bars <- function(d, value, title, subtitle, xlab, ncol = NULL) {
  g <- unique(d$group)
  d$group <- factor(d$group, g, short_labels(g, if (length(g) > 2L) 26 else 34))
  d$value <- d[[value]]
  d <- d[order(d$group, d$value), ]
  d$key <- factor(paste(d$group, d$term, sep = "\r"),
                  unique(paste(d$group, d$term, sep = "\r")))
  ggplot(d, aes(x = .data$value, y = .data$key)) +
    ggplot2::geom_col(fill = col_main, width = 0.7) +
    ggplot2::facet_wrap(ggplot2::vars(.data$group), scales = "free",
                        ncol = ncol) +
    ggplot2::scale_y_discrete(labels = function(v) sub("^.*\r", "", v)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0, 0.05)),
                                n.breaks = 4) +
    ggplot2::labs(title = title, subtitle = subtitle, x = xlab, y = NULL) +
    theme_docuviz() + no_y_grid()
}

# Up to `n` of the largest groups, in reading order.
main_groups <- function(tokens, by, n) {
  g <- token_groups(tokens, by)
  k <- large_groups(g[!tokens$stopword])
  size <- table(g)[k]
  intersect(levels(g), names(sort(-size))[seq_len(min(n, length(k)))])
}

# Plot builders --------------------------------------------------------------
# Each takes a docuviz object and `top`, and returns a ggplot or NULL.

plot_frequency <- function(x, top) {
  if (is.null(x$frequency)) return(NULL)
  bar_plot(head_n(x$frequency, top), "term", "count", "Most frequent words",
           "Stopwords removed", "Occurrences")
}

plot_phrases <- function(x, top) {
  d <- x$phrases
  if (is.null(d) || !nrow(d)) return(NULL)
  d <- d[order(-d$count, d$n, d$term), ]
  bar_plot(head_n(d, top), "term", "count", "Most frequent phrases",
           "Two and three-word phrases", "Occurrences")
}

plot_keywords <- function(x, top) {
  if (is.null(x$keywords)) return(NULL)
  d <- x$keywords$tfidf
  if (!nrow(d)) return(NULL)
  g <- main_groups(x$tokens, auto_by(x$tokens), 6)
  d <- d[d$group %in% g & d$rank <= 6, ]
  d <- d[order(match(d$group, g)), ]
  if (!nrow(d)) return(NULL)
  d$score <- 1000 * d$score
  facet_bars(d, "score", "What sets each part apart",
             "Words weighted by TF-IDF, largest parts shown",
             "TF-IDF weight (x 1,000)")
}

plot_wordcloud <- function(x, top) {
  if (is.null(x$frequency)) return(NULL)
  doc_wordcloud(x, top = 4 * top)
}

plot_comparison_cloud <- function(x, top) {
  if (is.null(x$tokens) || length(unique(x$tokens$doc_id)) < 2L) return(NULL)
  doc_wordcloud(x, by = "document", weight = "tfidf", top = 30)
}

plot_topic_cloud <- function(x, top) {
  if (is.null(x$topics)) return(NULL)
  doc_wordcloud(x, by = "topic", top = 20, max_groups = 8) +
    ggplot2::labs(title = "Word cloud by topic")
}

plot_zipf <- function(x, top) {
  if (is.null(x$tokens)) return(NULL)
  d <- doc_frequency(x$tokens, top = Inf, stopwords = TRUE)
  if (nrow(d) < 20) return(NULL)
  lab <- d[unique(pmin(nrow(d), c(1, 3, 8, 20, 50, 150))), ]
  ggplot(d, aes(.data$rank, .data$count)) +
    ggplot2::geom_point(colour = col_main, size = 1.6, alpha = 0.6) +
    ggplot2::geom_text(data = lab, aes(label = .data$term), hjust = -0.15,
                       vjust = -0.6, size = 3, colour = ink) +
    ggplot2::scale_x_log10(expand = ggplot2::expansion(c(0.03, 0.12))) +
    ggplot2::scale_y_log10(expand = ggplot2::expansion(c(0.03, 0.1))) +
    ggplot2::labs(title = "Word rank and frequency",
                  subtitle = paste("All words, both axes logarithmic. Natural",
                                   "text falls close to a straight line."),
                  x = "Rank", y = "Occurrences") + theme_docuviz()
}

plot_lengths <- function(x, top) {
  if (is.null(x$tokens)) return(NULL)
  n <- as.integer(table(x$tokens$sentence))
  if (length(n) < 5) return(NULL)
  m <- mean(n)
  ggplot(data.frame(n = n), aes(.data$n)) +
    ggplot2::geom_histogram(bins = min(30, max(8, ceiling(sqrt(length(n)) * 2))),
                            fill = col_main, colour = "white") +
    ggplot2::geom_vline(xintercept = m, colour = ink, linetype = 2) +
    ggplot2::annotate("text", x = m, y = Inf, vjust = 1.6, hjust = -0.1,
                      label = paste("Mean", fmt_num(m, 1)), size = 3.2,
                      colour = ink) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0, 0.12))) +
    ggplot2::labs(title = "Sentence length", x = "Words per sentence",
                  y = "Sentences") + theme_docuviz()
}

plot_structure <- function(x, top) {
  if (is.null(x$tokens)) return(NULL)
  multi <- length(unique(x$tokens$doc_id)) > 1L
  g <- token_groups(x$tokens, if (multi) "document" else "section")
  n <- table(g)
  if (length(n) < 2L) return(NULL)
  k <- max(top, 25)
  sub <- if (length(n) > k) paste("The", k, "longest are shown") else {
    if (multi) NULL else "In reading order"
  }
  if (length(n) > k) n <- n[sort(order(-n)[seq_len(k)])]
  d <- data.frame(label = short_labels(names(n), 42), n = as.integer(n))
  bar_plot(d, "label", "n", if (multi) "Length of each document" else {
    "Length of each section"
  }, sub, "Words")
}

plot_dispersion <- function(x, top) {
  t <- x$tokens
  if (is.null(x$frequency) || nrow(t) < 50) return(NULL)
  terms <- utils::head(x$frequency$term, min(top, 15))
  pos <- stats::ave(seq_len(nrow(t)), t$doc_id, FUN = function(i) {
    100 * (seq_along(i) - 0.5) / length(i)
  })
  k <- t$token %in% terms & !t$stopword
  docs <- unique(t$doc_id)
  if (length(docs) > 6) {
    docs <- names(sort(-table(t$doc_id)))[1:6]
    k <- k & t$doc_id %in% docs
  }
  d <- data.frame(term = factor(t$token[k], rev(terms)), pos = pos[k],
                  doc = factor(t$doc_id[k], docs, short_labels(docs)))
  p <- ggplot(d, aes(.data$pos, .data$term)) +
    ggplot2::geom_point(shape = 124, size = 4, colour = col_main) +
    ggplot2::scale_x_continuous(limits = c(0, 100), labels = function(v) {
      paste0(v, "%")
    }) +
    ggplot2::labs(title = "Where frequent words occur",
                  subtitle = "Each mark is one occurrence",
                  x = "Position in the document", y = NULL) + theme_docuviz()
  if (length(docs) > 1) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$doc))
  }
  p
}

plot_heatmap <- function(x, top) {
  if (is.null(x$frequency)) return(NULL)
  by <- auto_by(x$tokens)
  g <- main_groups(x$tokens, by, 12)
  terms <- utils::head(x$frequency$term, min(top, 20))
  if (length(g) < 2L || length(terms) < 2L) return(NULL)
  f <- doc_frequency(x$tokens, top = Inf, by = by)
  d <- expand.grid(term = terms, group = g, stringsAsFactors = FALSE)
  d$rate <- f$per_1000[match(paste(d$group, d$term), paste(f$group, f$term))]
  d$rate[is.na(d$rate)] <- 0
  d$term <- factor(d$term, rev(terms))
  d$group <- factor(d$group, g, short_labels(g, 24))
  ggplot(d, aes(.data$group, .data$term, fill = .data$rate)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::scale_fill_gradientn(colours = pal_seq,
                                  name = "Per 1,000 words") +
    ggplot2::labs(title = "Word use across the text", x = NULL, y = NULL) +
    theme_docuviz() + tilt_x() + no_grid()
}

tilt_x <- function() {
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 40, hjust = 1))
}

topic_names <- function(x) {
  t <- x$topics$topics
  paste0(t$topic, ". ", t$label)
}

plot_topics <- function(x, top) {
  if (is.null(x$topics)) return(NULL)
  d <- x$topics$terms
  t <- x$topics$topics
  d$group <- sprintf("Topic %d (%.0f%% of the text)", d$topic,
                     100 * t$share[d$topic])
  d <- d[d$rank <= 8, ]
  d$weight <- 100 * d$weight
  facet_bars(d, "weight", "Topics and their main words", NULL,
             "Probability of the word in the topic (%)")
}

plot_topic_mix <- function(x, top) {
  if (is.null(x$topics) || x$topics$k > 8) return(NULL)
  d <- x$topics$passages
  multi <- length(unique(d$doc_id)) > 1L
  g <- if (multi) d$doc_id else d$section_title
  lev <- unique(g)
  if (length(lev) < 2L) return(NULL)
  if (length(lev) > 25) lev <- lev[1:25]
  k <- g %in% lev
  a <- stats::aggregate(d$share[k], list(group = g[k], topic = d$topic[k]),
                        mean)
  a$group <- factor(a$group, rev(lev), rev(short_labels(lev, 34)))
  a$topic <- factor(a$topic, x$topics$topics$topic, topic_names(x))
  ggplot(a, aes(.data$x, .data$group, fill = .data$topic)) +
    ggplot2::geom_col(width = 0.7, colour = "white", linewidth = 0.5,
                      position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::scale_fill_manual(values = pal_cat, name = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2)) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(100 * v, "%"),
                                expand = c(0, 0)) +
    ggplot2::labs(title = "Topic mix across the text", x = NULL, y = NULL) +
    theme_docuviz() + no_y_grid()
}

plot_sentiment <- function(x, top) {
  if (is.null(x$sentiment)) return(NULL)
  s <- x$sentiment$sentences
  if (nrow(s) < 5) return(NULL)
  docs <- unique(s$doc_id)
  if (length(docs) > 6) docs <- names(sort(-table(s$doc_id)))[1:6]
  d <- rbind_all(lapply(docs, function(i) {
    v <- s$score[s$doc_id == i]
    k <- min(30L, length(v))
    b <- ceiling(seq_along(v) / length(v) * k)
    data.frame(doc = i, pos = 100 * (seq_len(k) - 0.5) / k, width = 100 / k,
               score = as.numeric(tapply(v, b, mean)))
  }))
  d$sign <- ifelse(d$score >= 0, "Positive", "Negative")
  d$doc <- factor(d$doc, docs, short_labels(docs))
  p <- ggplot(d, aes(.data$pos, .data$score, fill = .data$sign,
                     width = 0.85 * .data$width)) +
    ggplot2::geom_col() +
    ggplot2::geom_hline(yintercept = 0, colour = ink2, linewidth = 0.3) +
    ggplot2::scale_fill_manual(values = c(Positive = col_pos,
                                          Negative = col_neg), name = NULL) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(v, "%")) +
    ggplot2::labs(title = "Sentiment through the text",
                  subtitle = "Mean sentence score in consecutive parts",
                  x = "Position in the document", y = "Sentiment score") +
    theme_docuviz()
  if (length(docs) > 1) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$doc))
  }
  p
}

plot_sentiment_parts <- function(x, top) {
  if (is.null(x$sentiment)) return(NULL)
  multi <- nrow(x$sentiment$summary) > 1L
  d <- if (multi) x$sentiment$summary else x$sentiment$sections
  d$group <- if (multi) d$doc_id else make.unique(d$section_title, sep = " #")
  d <- d[d$sentences >= 2, ]
  if (nrow(d) < 2L) return(NULL)
  if (nrow(d) > 25) d <- d[sort(order(-d$sentences)[1:25]), ]
  lab <- short_labels(d$group, 34)
  l <- data.frame(
    group = factor(rep(lab, 3), rev(lab)),
    label = factor(rep(c("Negative", "Neutral", "Positive"), each = nrow(d)),
                   c("Negative", "Neutral", "Positive")),
    share = c(d$negative, d$neutral, d$positive))
  ggplot(l, aes(.data$share, .data$group, fill = .data$label)) +
    ggplot2::geom_col(width = 0.7, colour = "white", linewidth = 0.5,
                      position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::scale_fill_manual(values = c(
      Negative = col_neg, Neutral = col_mid, Positive = col_pos),
      name = NULL) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(100 * v, "%"),
                                expand = c(0, 0)) +
    ggplot2::labs(title = paste("Sentiment by", if (multi) "document" else {
      "section"
    }), x = "Share of sentences", y = NULL) + theme_docuviz() + no_y_grid()
}

plot_sentiment_words <- function(x, top) {
  if (is.null(x$sentiment) || !nrow(x$sentiment$words)) return(NULL)
  w <- x$sentiment$words
  k <- max(3, top %/% 2)
  w <- rbind(head_n(w[w$contribution > 0, ], k), head_n(
    w[w$contribution < 0, ], k))
  w <- w[order(w$contribution), ]
  w$term <- factor(w$term, w$term)
  w$sign <- ifelse(w$contribution > 0, "Positive", "Negative")
  ggplot(w, aes(.data$contribution, .data$term, fill = .data$sign)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::scale_fill_manual(values = c(Positive = col_pos,
                                          Negative = col_neg), name = NULL) +
    ggplot2::labs(title = "Words behind the sentiment scores",
                  x = "Total contribution", y = NULL) +
    theme_docuviz() + no_y_grid()
}

plot_emotions <- function(x, top) {
  d <- x$sentiment$emotions
  if (is.null(d)) return(NULL)
  a <- stats::aggregate(count ~ emotion, d, sum)
  a <- a[order(-a$count, a$emotion), ]
  bar_plot(a, "emotion", "count", "Emotion words", "NRC lexicon",
           "Occurrences")
}

plot_network <- function(x, top) {
  net <- x$network
  if (is.null(net) || nrow(net$edges) < 2L) return(NULL)
  network_plot(net)
}

network_plot <- function(net, max_edges = 120) {
  g <- net$graph
  w <- igraph::E(g)$weight
  if (length(w) > max_edges) {
    g <- igraph::delete_edges(g, order(-w)[-seq_len(max_edges)])
    g <- igraph::delete_vertices(g, igraph::degree(g) == 0)
    w <- igraph::E(g)$weight
  }
  xy <- with_seed(1, igraph::layout_with_fr(g, weights = sqrt(w / max(w)),
                                            niter = 2000))
  cl <- igraph::V(g)$cluster
  # Beyond seven clusters the remaining ones share one neutral colour.
  lab <- ifelse(cl <= 7, paste("Cluster", cl), "Other")
  v <- data.frame(name = igraph::V(g)$name, x = xy[, 1], y = xy[, 2],
                  count = igraph::V(g)$count,
                  cluster = factor(lab, c(paste("Cluster", 1:7), "Other")))
  e <- igraph::as_edgelist(g, names = FALSE)
  e <- data.frame(x = xy[e[, 1], 1], y = xy[e[, 1], 2], xend = xy[e[, 2], 1],
                  yend = xy[e[, 2], 2], weight = w)
  off <- 0.035 * diff(range(v$y))
  ggplot(v) +
    ggplot2::geom_segment(data = e, aes(
      .data$x, .data$y, xend = .data$xend, yend = .data$yend,
      linewidth = .data$weight), colour = "#9c9c9c", alpha = 0.45) +
    ggplot2::geom_point(aes(.data$x, .data$y, size = .data$count,
                            colour = .data$cluster)) +
    ggplot2::geom_text(aes(.data$x, .data$y + off, label = .data$name),
                       size = 3.3, colour = ink) +
    ggplot2::scale_linewidth(range = c(0.2, 1.8), guide = "none") +
    ggplot2::scale_size_area(max_size = 9, guide = "none") +
    ggplot2::scale_colour_manual(
      values = setNames(c(pal_cat[1:7], "#8a8a8a"),
                        c(paste("Cluster", 1:7), "Other")), name = NULL) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(0.08)) +
    ggplot2::labs(title = "Words used together",
                  subtitle = paste("Larger dots are more frequent words;",
                                   "thicker lines are stronger links"),
                  x = NULL, y = NULL) + theme_docuviz() + blank_panel()
}

plot_timeline <- function(x, top) {
  d <- x$timeline
  if (is.null(d) || nrow(d) < 3L) return(NULL)
  a <- stats::aggregate(count ~ year, d, sum)
  if (nrow(a) < 3L) return(NULL)
  ggplot(a, aes(.data$year, .data$count)) +
    ggplot2::geom_segment(aes(xend = .data$year, yend = 0), colour = col_main,
                          linewidth = 1) +
    ggplot2::geom_point(colour = col_main, size = 2.6) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0, 0.1)),
                                breaks = whole_breaks, limits = c(0, NA)) +
    ggplot2::scale_x_continuous(breaks = whole_breaks) +
    ggplot2::labs(title = "Years mentioned in the text", x = NULL,
                  y = "Mentions") + theme_docuviz()
}

whole_breaks <- function(l) {
  b <- pretty(l, 6)
  b[b == round(b)]
}

plot_readability <- function(x, top) {
  if (is.null(x$tokens)) return(NULL)
  multi <- length(unique(x$tokens$doc_id)) > 1L
  by <- if (multi) "document" else "section"
  d <- doc_statistics(x$tokens, by = by)
  d <- d[d$words >= 50 & !is.na(d$reading_ease), ]
  if (nrow(d) < 2L) return(NULL)
  if (nrow(d) > 25) d <- d[sort(order(-d$words)[1:25]), ]
  d$label <- short_labels(d[[by]], 34)
  d$label <- factor(d$label, rev(d$label))
  ggplot(d, aes(.data$reading_ease, .data$label)) +
    ggplot2::geom_point(colour = col_main, size = 3) +
    ggplot2::geom_text(aes(label = fmt_num(round(.data$reading_ease))),
                       hjust = -0.7, size = 3, colour = ink2) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0.06, 0.12))) +
    ggplot2::labs(title = "Reading ease",
                  subtitle = "Higher scores are easier to read",
                  x = "Flesch reading ease", y = NULL) + theme_docuviz()
}

plot_similarity <- function(x, top) {
  cmp <- x$comparison
  if (is.null(cmp) || nrow(cmp$similarity) < 3L) return(NULL)
  s <- cmp$similarity
  o <- cmp$tree$order
  if (length(o) > 40) return(NULL)
  s <- s[o, o]
  n <- short_labels(rownames(s), 26)
  d <- data.frame(a = factor(rep(n, length(n)), rev(n)),
                  b = factor(rep(n, each = length(n)), n), v = as.numeric(s))
  d$v[d$a == as.character(d$b)] <- NA
  p <- ggplot(d, aes(.data$b, .data$a, fill = .data$v)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::scale_fill_gradientn(colours = pal_seq, name = "Similarity",
                                  na.value = "#ececec") +
    ggplot2::labs(title = paste("Similarity between", paste0(cmp$by, "s")),
                  subtitle = "Similar items are placed next to each other",
                  x = NULL, y = NULL) +
    theme_docuviz() + tilt_x() + no_grid()
  if (length(n) <= 12) {
    hi <- d$v > mean(range(d$v, na.rm = TRUE))
    d$ink <- ifelse(!is.na(hi) & hi, "white", ink)
    p <- p + ggplot2::geom_text(data = d[!is.na(d$v), ], aes(
      label = sprintf("%.2f", .data$v)), colour = d$ink[!is.na(d$v)],
      size = 2.8)
  }
  p
}

plot_tree <- function(x, top) {
  cmp <- x$comparison
  if (is.null(cmp) || nrow(cmp$similarity) < 3L) return(NULL)
  h <- cmp$tree
  n <- length(h$order)
  if (n > 60) return(NULL)
  pos <- match(seq_len(n), h$order)
  xm <- numeric(n - 1)
  seg <- vector("list", n - 1)
  for (i in seq_len(n - 1)) {
    k <- h$merge[i, ]
    px <- ifelse(k < 0, pos[abs(k)], xm[pmax(k, 1)])
    ph <- ifelse(k < 0, 0, h$height[pmax(k, 1)])
    xm[i] <- mean(px)
    seg[[i]] <- data.frame(y = c(px, px[1]), x = c(ph, h$height[i]),
                           yend = c(px, px[2]),
                           xend = c(rep(h$height[i], 2), h$height[i]))
  }
  lab <- short_labels(h$labels, 34)[h$order]
  ggplot(rbind_all(seg)) +
    ggplot2::geom_segment(aes(.data$x, .data$y, xend = .data$xend,
                              yend = .data$yend), colour = col_main,
                          linewidth = 0.8, lineend = "round") +
    ggplot2::scale_y_continuous(breaks = seq_len(n), labels = lab,
                                expand = ggplot2::expansion(add = 0.6)) +
    ggplot2::labs(title = paste("Grouping of", paste0(cmp$by, "s")),
                  subtitle = "Items that join further left are more alike",
                  x = "Distance (1 - similarity)", y = NULL) +
    theme_docuviz() + no_y_grid()
}

plot_distinctive <- function(x, top) {
  cmp <- x$comparison
  if (is.null(cmp) || is.null(cmp$distinctive)) return(NULL)
  d <- cmp$distinctive[cmp$distinctive$rank <= 6, ]
  g <- cmp$groups
  g <- g$group[sort(order(-g$words)[seq_len(min(6, nrow(g)))])]
  d <- d[d$group %in% g, ]
  facet_bars(d, "g2", paste("Distinctive words of each", cmp$by),
             "Used more often than elsewhere", "Log-likelihood")
}

data_table <- function(x, table) {
  if (is.null(x$data) || table > length(x$data)) return(NULL)
  x$data[[table]]
}

table_subtitle <- function(t) {
  paste0(truncate_text(t$name, 50), ", ", fmt_num(nrow(t$data)), " rows")
}

columns_of <- function(t, type) t$columns$column[t$columns$type == type]

stack_columns <- function(d, cols, convert) {
  rbind_all(lapply(cols, function(cl) {
    v <- convert(d[[cl]])
    data.frame(column = cl, value = v[!is.na(v)], stringsAsFactors = FALSE)
  }))
}

plot_data_numeric <- function(x, top, table = 1L) {
  t <- data_table(x, table)
  if (is.null(t)) return(NULL)
  cols <- utils::head(columns_of(t, "numeric"), 9)
  if (!length(cols)) return(NULL)
  d <- stack_columns(t$data, cols, as.numeric)
  d$column <- factor(d$column, cols, short_labels(cols, 30))
  p <- if (nrow(t$data) >= 15) {
    ggplot(d, aes(.data$value)) +
      ggplot2::geom_histogram(bins = min(25, max(6, ceiling(
        2 * nrow(t$data)^(1 / 3)))), fill = col_main, colour = "white") +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0, 0.05))) +
      ggplot2::labs(y = "Rows")
  } else {
    # A histogram of a handful of values says little, so show them all.
    lab <- names(t$data)[vapply(t$data, column_type, "") %in%
                           c("identifier", "categorical")][1]
    id <- if (is.na(lab)) paste("Row", seq_len(nrow(t$data))) else {
      as.character(t$data[[lab]])
    }
    id[is.na(id)] <- "(missing)"
    id <- make.unique(id)
    d <- rbind_all(lapply(cols, function(cl) {
      data.frame(column = cl, value = as.numeric(t$data[[cl]]), id = id)
    }))
    d <- d[!is.na(d$value), ]
    d$column <- factor(d$column, cols, short_labels(cols, 30))
    d$id <- factor(d$id, rev(id), rev(short_labels(id, 24)))
    ggplot(d, aes(.data$value, .data$id)) +
      ggplot2::geom_col(fill = col_main, width = 0.7) + no_y_grid() +
      ggplot2::labs(y = NULL)
  }
  p + ggplot2::facet_wrap(ggplot2::vars(.data$column), scales = if (
    nrow(t$data) >= 15) "free" else "free_x") +
    ggplot2::labs(title = "Numeric columns", subtitle = table_subtitle(t),
                  x = NULL) + theme_docuviz()
}

plot_data_categories <- function(x, top, table = 1L) {
  t <- data_table(x, table)
  if (is.null(t) || nrow(t$data) < 5L) return(NULL)
  # A column in which every value differs has no frequencies worth drawing.
  repeated <- t$columns$distinct < nrow(t$data) - t$columns$missing
  cols <- intersect(columns_of(t, "categorical"), t$columns$column[repeated])
  cols <- utils::head(cols, 9)
  if (!length(cols)) return(NULL)
  d <- rbind_all(lapply(cols, function(cl) {
    f <- sort(table(as.character(t$data[[cl]])), decreasing = TRUE)
    f <- f[seq_len(min(8, length(f)))]
    data.frame(group = cl, term = truncate_text(names(f), 26),
               count = as.integer(f), stringsAsFactors = FALSE)
  }))
  d <- d[!duplicated(d[c("group", "term")]), ]
  facet_bars(d, "count", "Categorical columns", paste0(
    table_subtitle(t), "; up to eight categories each"), "Rows")
}

plot_data_correlation <- function(x, top, table = 1L) {
  t <- data_table(x, table)
  if (is.null(t) || is.null(t$correlation) || ncol(t$correlation) < 3L) {
    return(NULL)
  }
  m <- t$correlation
  if (ncol(m) > 15) m <- m[1:15, 1:15]
  n <- short_labels(colnames(m), 20)
  d <- data.frame(a = factor(rep(n, length(n)), rev(n)),
                  b = factor(rep(n, each = length(n)), n), r = as.numeric(m))
  d <- d[as.integer(d$b) < length(n) + 1L - as.integer(d$a), ]
  ggplot(d, aes(.data$b, .data$a, fill = .data$r)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(aes(label = ifelse(is.na(.data$r), "", sprintf(
      "%.2f", .data$r))), size = 3, colour = ifelse(
        !is.na(d$r) & abs(d$r) > 0.6, "white", ink)) +
    ggplot2::scale_fill_gradient2(low = col_neg, mid = "#efefef",
                                  high = col_pos, limits = c(-1, 1),
                                  name = "Correlation", na.value = "white") +
    ggplot2::labs(title = "Correlation between numeric columns",
                  subtitle = paste0(table_subtitle(t), "; Pearson"), x = NULL,
                  y = NULL) + theme_docuviz() + tilt_x() + no_grid()
}

plot_data_missing <- function(x, top, table = 1L) {
  t <- data_table(x, table)
  if (is.null(t) || !any(t$columns$missing > 0)) return(NULL)
  d <- t$columns[t$columns$missing > 0, ]
  d <- head_n(d[order(-d$missing), ], 25)
  d$label <- short_labels(d$column, 34)
  d$share <- 100 * d$missing / nrow(t$data)
  bar_plot(d, "label", "share", "Missing values", table_subtitle(t),
           "Share of rows (%)", digits = 1)
}

plot_data_trend <- function(x, top, table = 1L) {
  t <- data_table(x, table)
  if (is.null(t)) return(NULL)
  dt <- columns_of(t, "date")[1]
  num <- utils::head(columns_of(t, "numeric"), 6)
  if (is.na(dt) || !length(num) || nrow(t$data) < 5L) return(NULL)
  d <- rbind_all(lapply(num, function(cl) {
    v <- data.frame(date = as.Date(t$data[[dt]]),
                    value = as.numeric(t$data[[cl]]))
    v <- v[stats::complete.cases(v), ]
    if (nrow(v) < 3L) return(NULL)
    data.frame(column = cl, stats::aggregate(value ~ date, v, mean))
  }))
  if (is.null(d)) return(NULL)
  d$column <- factor(d$column, num, short_labels(num, 30))
  dup <- anyDuplicated(t$data[[dt]]) > 0
  ggplot(d, aes(.data$date, .data$value)) +
    ggplot2::geom_line(colour = col_main, linewidth = 0.7) +
    ggplot2::facet_wrap(ggplot2::vars(.data$column), scales = "free_y") +
    ggplot2::labs(title = paste("Change over time by", dt),
                  subtitle = paste0(table_subtitle(t), if (dup) {
                    "; mean per date"
                  }), x = NULL, y = NULL) + theme_docuviz()
}

plot_builders <- list(
  frequency = plot_frequency, phrases = plot_phrases,
  keywords = plot_keywords, wordcloud = plot_wordcloud,
  comparison_cloud = plot_comparison_cloud, topic_cloud = plot_topic_cloud,
  zipf = plot_zipf, dispersion = plot_dispersion, heatmap = plot_heatmap,
  structure = plot_structure, lengths = plot_lengths,
  readability = plot_readability, topics = plot_topics,
  topic_mix = plot_topic_mix, sentiment = plot_sentiment,
  sentiment_parts = plot_sentiment_parts,
  sentiment_words = plot_sentiment_words, emotions = plot_emotions,
  network = plot_network, timeline = plot_timeline,
  similarity = plot_similarity, tree = plot_tree,
  distinctive = plot_distinctive, data_numeric = plot_data_numeric,
  data_categories = plot_data_categories,
  data_correlation = plot_data_correlation, data_trend = plot_data_trend,
  data_missing = plot_data_missing)

#' Names of the available plots
#'
#' @return A character vector with the plot names that [doc_visualise()]
#'   understands, including plots added with [doc_register()].
#' @export
#' @examples
#' doc_plot_types()
doc_plot_types <- function() c(names(plot_builders), names(registry$plot))

build_plot <- function(x, type, top = 20L, table = 1L) {
  f <- plot_builders[[type]]
  if (is.null(f)) return(registry$plot[[type]](x))
  if (startsWith(type, "data_")) f(x, top, table) else f(x, top)
}

#' Visualise a document
#'
#' Draws every plot that suits a document, or the ones you name.
#'
#' Plots that do not apply are left out: a text without tables has no data
#' plots, and a single short text has no comparison. For documents with
#' several tables, data plots are drawn for the table chosen with `table`.
#'
#' @param x The result of [doc_analyse()], or a file path.
#' @param type `"all"`, or one or more names from [doc_plot_types()].
#' @param top Number of words or phrases to show. The word cloud shows four
#'   times as many.
#' @param table Which table to use for the data plots.
#' @param interactive Convert the plots to interactive ones with the 'plotly'
#'   package? Word clouds use 'wordcloud2' if it is installed.
#'
#' @return For `type = "all"` or several types, a named list of class
#'   `doc_plots`, which draws every plot when printed. For a single type, the
#'   plot itself. Static plots are `ggplot` objects and can be modified.
#' @seealso [doc_save_plots()], [doc_wordcloud()].
#' @export
#' @examples
#' res <- doc_analyse(doc_example("article.docx"), topics = 3)
#' doc_visualise(res, "frequency", top = 10)
#' doc_visualise(res, "network")
#'
#' plots <- doc_visualise(res)
#' names(plots)
#'
#' data <- doc_analyse(doc_example("survey.csv"), topics = FALSE)
#' doc_visualise(data, "data_correlation")
doc_visualise <- function(x, type = "all", top = 20, table = 1,
                          interactive = FALSE) {
  x <- as_docuviz(x)
  top <- check_count(top, "top", 3)
  table <- check_count(table, "table")
  if (check_flag(interactive, "interactive")) {
    need_pkg("plotly", "for interactive plots")
  }
  if (!is.character(type) || !length(type)) {
    stop("`type` must be a character vector.", call. = FALSE)
  }
  all <- identical(type, "all")
  types <- if (all) doc_plot_types() else type
  bad <- setdiff(types, doc_plot_types())
  if (length(bad)) {
    stop("Unknown plot type: ", paste0("\"", bad, "\"", collapse = ", "),
         ". See doc_plot_types().", call. = FALSE)
  }
  plots <- lapply(setNames(types, types), function(t) {
    p <- if (all) {
      tryCatch(build_plot(x, t, top, table), error = function(e) {
        warning("Plot \"", t, "\" failed: ", conditionMessage(e),
                call. = FALSE)
        NULL
      })
    } else {
      build_plot(x, t, top, table)
    }
    if (is.null(p) || !interactive) return(p)
    make_interactive(x, t, p, top)
  })
  if (length(plots) == 1L && !all) {
    if (is.null(plots[[1]])) {
      stop("The plot \"", types, "\" does not apply to this document.",
           call. = FALSE)
    }
    return(plots[[1]])
  }
  structure(plots[!vapply(plots, is.null, NA)], class = "doc_plots")
}

#' @rdname doc_visualise
#' @export
doc_visualize <- doc_visualise

# Layers that plotly cannot translate fall back to the static plot.
make_interactive <- function(x, type, p, top) {
  if (type == "wordcloud" && has_pkg("wordcloud2")) {
    return(doc_wordcloud(x, top = 4 * top, interactive = TRUE))
  }
  if (type %in% c("wordcloud", "comparison_cloud", "topic_cloud") ||
      !inherits(p, "ggplot")) {
    return(p)
  }
  suppressWarnings(plotly::ggplotly(p))
}

#' @export
print.doc_plots <- function(x, ...) {
  for (p in x) print(p)
  invisible(x)
}

#' @export
plot.docuviz <- function(x, type = "frequency", ...) {
  p <- doc_visualise(x, type, ...)
  print(p)
  invisible(p)
}

#' Save plots to files
#'
#' @param plots The result of [doc_visualise()] with `interactive = FALSE`, or
#'   a single plot.
#' @param dir Directory to write to. It is created if needed.
#' @param format `"png"`, `"pdf"`, `"svg"`, `"tiff"` or `"jpeg"`. SVG needs the
#'   'svglite' package.
#' @param width,height Size in inches.
#' @param dpi Resolution of bitmap formats.
#'
#' @return The file paths, invisibly.
#' @export
#' @examples
#' res <- doc_analyse(doc_example("article.docx"), topics = FALSE)
#' plots <- doc_visualise(res, c("frequency", "sentiment"))
#' out <- file.path(tempdir(), "figures")
#' files <- doc_save_plots(plots, out, dpi = 72)
#' basename(files)
#' unlink(out, recursive = TRUE)
doc_save_plots <- function(plots, dir, format = c("png", "pdf", "svg", "tiff",
                                                  "jpeg"),
                           width = 8, height = 5.5, dpi = 300) {
  format <- match.arg(format)
  if (missing(dir)) stop("Choose a directory with `dir`.", call. = FALSE)
  if (inherits(plots, "ggplot")) plots <- list(plot = plots)
  if (!is.list(plots) || !length(plots) ||
      !all(vapply(plots, inherits, NA, "ggplot"))) {
    stop("`plots` must contain static plots from doc_visualise().",
         call. = FALSE)
  }
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  names(plots) <- names(plots) %||% paste0("plot_", seq_along(plots))
  files <- file.path(dir, paste0(names(plots), ".", format))
  for (i in seq_along(plots)) {
    ggplot2::ggsave(files[i], plots[[i]], width = width, height = height,
                    dpi = dpi)
  }
  invisible(files)
}
