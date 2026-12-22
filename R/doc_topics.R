#' Discover topics
#'
#' Finds groups of words that tend to occur together and estimates how much
#' of each part of the text they account for.
#'
#' The text is divided into passages of roughly `passage_words` words that do
#' not cross section boundaries. In long texts the passages are lengthened so
#' that there are about 300 of them, and the 1,200 most frequent words are
#' used. The default method, `"nmf"`, factorises the
#' passage-by-word count matrix with the multiplicative updates of Lee and
#' Seung for the Kullback-Leibler divergence. It needs no other package and
#' keeps the best of several random starts. `"lda"` uses
#' \code{\link[topicmodels]{LDA}} with Gibbs sampling and `"stm"` uses
#' \code{\link[stm]{stm}}; both packages are optional.
#'
#' With `k = "auto"`, NMF models with two to eight topics are compared by the
#' coherence of their top words multiplied by topic diversity, and the best
#' is kept. Treat the number of topics as a starting point for reading, not
#' as a fact about the document. Short texts rarely support more than a few
#' topics.
#'
#' @param x A file path, or the result of [doc_read()], [doc_clean()] or
#'   [doc_analyse()].
#' @param k Number of topics, or `"auto"`.
#' @param method `"nmf"`, `"lda"` or `"stm"`.
#' @param top_terms Number of words to report per topic.
#' @param passage_words Approximate passage length in words, stopwords
#'   included.
#' @param min_count Ignore words that occur fewer times than this.
#' @param seed Seed for the random starts. Your session's random number
#'   stream is not affected.
#' @param ... Passed to [doc_clean()] when `x` has not been cleaned yet.
#'
#' @return An object of class `doc_topics`: a list with the data frames
#'   `terms` (top words with their `weight`, the probability of the word in
#'   the topic), `topics` (label and overall share of each topic) and
#'   `passages` (topic shares per passage), and the settings `k` and
#'   `method`.
#' @references
#' Lee, D. D. and Seung, H. S. (1999). Learning the parts of objects by
#' non-negative matrix factorization. Nature, 401, 788-791.
#' \doi{10.1038/44565}
#'
#' Dieng, A. B., Ruiz, F. J. R. and Blei, D. M. (2020). Topic modeling in
#' embedding spaces. Transactions of the ACL, 8, 439-453.
#' \doi{10.1162/tacl_a_00325}
#' @export
#' @examples
#' topics <- doc_topics(doc_example("article.docx"), k = 3)
#' topics
#' head(topics$passages)
doc_topics <- function(x, k = "auto", method = c("nmf", "lda", "stm"),
                       top_terms = 8, passage_words = 120, min_count = 2,
                       seed = 1, ...) {
  method <- match.arg(method)
  auto <- identical(k, "auto")
  if (!auto) k <- check_count(k, "k", 2)
  top_terms <- check_count(top_terms, "top_terms", 2)
  passage_words <- check_count(passage_words, "passage_words", 10)
  min_count <- check_count(min_count, "min_count")
  tokens <- as_tokens(x, ...)
  pas <- passages(tokens, max(passage_words, nrow(tokens) / 300))
  ct <- !tokens$stopword
  f <- table(tokens$token[ct])
  # Long texts: bound the matrix so that the model stays fast.
  terms <- names(f)[f >= min_count]
  if (length(terms) > 1200L) {
    terms <- sort(terms[order(-f[terms], terms)[1:1200]])
  }
  use <- ct & tokens$token %in% terms
  m <- count_matrix(pas$id[use], tokens$token[use])
  m <- m[rowSums(m) >= 3, , drop = FALSE]
  m <- m[, colSums(m) > 0, drop = FALSE]
  limit <- min(nrow(m) - 1L, ncol(m) - 1L)
  if (limit < 2L) {
    stop("The text is too short for a topic model.", call. = FALSE)
  }
  if (!auto && k > limit) {
    stop("`k` can be at most ", limit, " for this text.", call. = FALSE)
  }
  fit <- with_seed(seed, {
    if (auto) {
      best <- choose_k(m, seq(2L, min(8L, max(2L, nrow(m) %/% 3L), limit)))
      k <- best$k
    }
    switch(method,
           nmf = if (auto) best$fit else fit_nmf(m, k),
           lda = fit_lda(m, k, seed),
           stm = fit_stm(m, k, seed))
  })
  # Order topics by their share of all words.
  size <- as.numeric(rowSums(m) %*% fit$theta) / sum(m)
  o <- order(-size)
  phi <- fit$phi[o, , drop = FALSE]
  theta <- fit$theta[, o, drop = FALSE]
  tt <- lapply(seq_len(k), function(i) {
    j <- order(-phi[i, ], colnames(m))[seq_len(min(top_terms, ncol(m)))]
    data.frame(topic = i, rank = seq_along(j), term = colnames(m)[j],
               weight = round(phi[i, j], 4), stringsAsFactors = FALSE)
  })
  label <- vapply(tt, function(d) paste(d$term[1:min(3, nrow(d))],
                                        collapse = ", "), "")
  info <- pas$info[match(rownames(m), pas$info$passage), ]
  passages <- data.frame(info[rep(seq_len(nrow(m)), k), ],
                         topic = rep(seq_len(k), each = nrow(m)),
                         share = round(as.numeric(theta), 4),
                         stringsAsFactors = FALSE)
  rownames(passages) <- NULL
  structure(list(
    terms = rbind_all(tt),
    topics = data.frame(topic = seq_len(k), label = label,
                        share = round(size[o], 3), stringsAsFactors = FALSE),
    passages = passages, k = k, method = method), class = "doc_topics")
}

# Split tokens into passages that respect section boundaries.
passages <- function(tokens, size) {
  key <- paste(tokens$doc_id, tokens$section, sep = "\r")
  n <- as.integer(table(factor(key, unique(key))))
  part <- unlist(lapply(n, function(l) {
    ceiling(seq_len(l) / l * max(1, round(l / size)))
  }))
  id <- paste(key, part, sep = "\r")
  u <- !duplicated(id)
  lab <- paste0("P", seq_len(sum(u)))
  list(id = lab[match(id, id[u])],
       info = data.frame(passage = lab, doc_id = tokens$doc_id[u],
                         section = tokens$section[u],
                         section_title = tokens$section_title[u],
                         stringsAsFactors = FALSE))
}

# Only the non-zero counts enter the updates, which keeps long texts fast.
fit_nmf <- function(m, k, starts = 3L, max_iter = 300L, tol = 1e-5) {
  best <- NULL
  eps <- 1e-10
  nz <- which(m > 0, arr.ind = TRUE)
  i <- nz[, 1]
  j <- nz[, 2]
  v <- m[nz]
  for (s in seq_len(starts)) {
    w <- matrix(stats::runif(nrow(m) * k, 0.1, 1), nrow(m), k)
    h <- matrix(stats::runif(ncol(m) * k, 0.1, 1), ncol(m), k)
    # Start at the right overall size.
    w <- w * sum(m) / sum(colSums(w) * colSums(h))
    old <- Inf
    for (it in seq_len(max_iter)) {
      wi <- w[i, , drop = FALSE]
      ratio <- v / (rowSums(wi * h[j, , drop = FALSE]) + eps)
      h <- h * rowsum(wi * ratio, j) / rep(colSums(w) + eps, each = nrow(h))
      hj <- h[j, , drop = FALSE]
      fit <- rowSums(wi * hj) + eps
      w <- w * rowsum(hj * (v / fit), i) / rep(colSums(h) + eps,
                                               each = nrow(w))
      if (it %% 10L == 0L || it == max_iter) {
        fit <- rowSums(w[i, , drop = FALSE] * hj) + eps
        loss <- sum(colSums(w) * colSums(h)) - sum(v * log(fit))
        if (abs(old - loss) < tol * abs(loss)) break
        old <- loss
      }
    }
    if (is.null(best) || loss < best$loss) best <- list(w = w, h = h,
                                                        loss = loss)
  }
  scale <- colSums(best$h)
  phi <- t(best$h) / pmax(scale, eps)
  theta <- sweep(best$w, 2, scale, `*`)
  theta <- unname(theta / pmax(rowSums(theta), eps))
  dimnames(phi) <- list(NULL, colnames(m))
  list(phi = phi, theta = theta)
}

# Coherence (NPMI of top-word pairs across passages) times diversity.
topic_quality <- function(phi, m, n = 8L) {
  n <- min(n, ncol(phi))
  top <- apply(phi, 1, function(p) order(-p)[seq_len(n)])
  occ <- m > 0
  d <- nrow(m)
  p <- colSums(occ) / d
  coh <- apply(top, 2, function(j) {
    joint <- crossprod(occ[, j, drop = FALSE]) / d
    i <- which(upper.tri(joint), arr.ind = TRUE)
    pj <- joint[i]
    npmi <- ifelse(pj == 0, -1, ifelse(
      pj == 1, 1, log(pj / (p[j][i[, 1]] * p[j][i[, 2]])) / -log(pj)))
    mean(npmi)
  })
  (mean(coh) + 1) / 2 * length(unique(as.integer(top))) / length(top)
}

choose_k <- function(m, ks) {
  fits <- lapply(ks, function(k) fit_nmf(m, k, starts = 2L, max_iter = 100L))
  q <- vapply(fits, function(f) topic_quality(f$phi, m), 1)
  k <- ks[which.max(q)]
  list(k = k, fit = fit_nmf(m, k))
}

fit_lda <- function(m, k, seed) {
  need_pkg("topicmodels", "for method = \"lda\"")
  s <- which(m > 0, arr.ind = TRUE)
  need_pkg("slam", "for method = \"lda\"")
  dtm <- slam::simple_triplet_matrix(s[, 1], s[, 2], m[s], nrow(m), ncol(m),
                                     dimnames = dimnames(m))
  fit <- topicmodels::LDA(dtm, k, method = "Gibbs", control = list(
    seed = seed %||% 1L, iter = 1000, burnin = 200))
  p <- topicmodels::posterior(fit)
  list(phi = p$terms[, colnames(m), drop = FALSE], theta = unname(p$topics))
}

fit_stm <- function(m, k, seed) {
  need_pkg("stm", "for method = \"stm\"")
  docs <- lapply(seq_len(nrow(m)), function(i) {
    j <- which(m[i, ] > 0)
    rbind(j, m[i, j])
  })
  docs <- lapply(docs, function(d) {
    d <- matrix(as.integer(d), nrow = 2)
    d
  })
  fit <- stm::stm(docs, colnames(m), K = k, init.type = "LDA",
                  seed = seed %||% 1L, verbose = FALSE, max.em.its = 100)
  phi <- exp(fit$beta$logbeta[[1]])
  colnames(phi) <- colnames(m)
  list(phi = phi, theta = fit$theta)
}

#' @export
print.doc_topics <- function(x, ...) {
  cat("<doc_topics> ", x$k, " topics (", x$method, ")\n", sep = "")
  for (i in x$topics$topic) {
    t <- x$terms$term[x$terms$topic == i]
    cat(sprintf("%2d  %3.0f%%  %s\n", i, 100 * x$topics$share[i],
                paste(t, collapse = ", ")))
  }
  invisible(x)
}
