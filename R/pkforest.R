## Feature matrix from standardized residuals.
.pk_features <- function(model, X, L, features) {
  r <- .pk_residuals(model, X, L)
  fc <- (r$ra - r$rt) / sqrt(2)
  Z <- switch(features,
    residual = cbind(r$ra, r$rt),
    fc = fc,
    raw = { X0 <- X; X0[is.na(X0)] <- 0; L0 <- L
            L0[is.na(L0)] <- mean(L, na.rm = TRUE); cbind(X0, L0) })
  list(Z = Z, fc = fc)
}

.pk_inject <- function(X, L, rows, ci, pk_correct, rt_shift) {
  for (i in rows) {
    items <- ci
    hit <- stats::runif(length(items)) < pk_correct
    X[i, items[hit]] <- 1
    L[i, items] <- L[i, items] - rt_shift
  }
  list(X = X, L = L)
}

.pk_weights <- function(fc, s, q) {
  top <- s >= stats::quantile(s, 1 - q)
  if (sum(top) < 2 || sum(!top) < 2) return(rep(0, ncol(fc)))
  v1 <- apply(fc[top, , drop = FALSE], 2, stats::var)
  v0 <- apply(fc[!top, , drop = FALSE], 2, stats::var)
  t <- (colMeans(fc[top, , drop = FALSE]) - colMeans(fc[!top, , drop = FALSE])) /
    sqrt(v1 / sum(top) + v0 / sum(!top) + 1e-12)
  w <- pmax(t, 0)
  if (sum(w) == 0) w <- rep(1, length(w))
  w / sqrt(sum(w^2))
}

.pk_pass <- function(X, L, model, method, features, ci, n_null,
                     num_trees, sample_size, extension_level, synth,
                     n_iter, top_q, n_folds, pk_correct, rt_shift,
                     refit_null = TRUE) {
  n <- nrow(X)
  ft <- .pk_features(model, X, L, features)
  ctr <- colMeans(ft$Z); scl <- apply(ft$Z, 2, stats::sd); scl[scl == 0] <- 1
  stdz <- function(M) sweep(sweep(M, 2, ctr), 2, scl, "/")
  mx <- model$missing$responses; ml <- model$missing$rt
  nulls <- lapply(seq_len(n_null), function(r) {
    s <- .pk_simulate_null(model, model$persons, mx, ml)
    if (refit_null) {
      m2 <- fit_pk_model(s$X, exp(s$L), subset = model$subset)
    } else {
      m2 <- model; m2$persons <- .pk_persons(model, s$X, s$L)
    }
    f <- .pk_features(m2, s$X, s$L, features)
    list(Z = stdz(f$Z), fc = f$fc)
  })
  Zs <- stdz(ft$Z)
  null_Z <- lapply(nulls, `[[`, "Z")
  fold <- NULL; null_fold <- NULL; weights <- NULL; stage1 <- NULL
  if (method %in% c("isolation", "self-training")) {
    f <- eif(Zs, newdata = if (method == "isolation") null_Z else NULL,
             num_trees = num_trees, sample_size = sample_size,
             extension_level = extension_level)
    score <- stage1 <- f$score
    if (method == "isolation") null_score <- unlist(f$newscore)
  }
  if (method == "self-training") {
    fc0 <- ft$fc; nfc <- do.call(rbind, lapply(nulls, `[[`, "fc"))
    fold <- sample(rep(seq_len(n_folds), length.out = n))
    null_fold <- sample(rep(seq_len(n_folds), length.out = nrow(nfc)))
    null_score <- numeric(nrow(nfc))
    weights <- matrix(0, n_folds, ncol(fc0))
    for (it in seq_len(n_iter)) {
      sn <- numeric(n)
      for (k in seq_len(n_folds)) {
        tr <- fold != k
        w <- .pk_weights(fc0[tr, , drop = FALSE], score[tr], top_q)
        weights[k, ] <- w
        sn[!tr] <- as.vector(fc0[!tr, , drop = FALSE] %*% w)
        if (it == n_iter) null_score[null_fold == k] <-
            as.vector(nfc[null_fold == k, , drop = FALSE] %*% w)
      }
      score <- sn
    }
    p <- numeric(n)
    for (k in seq_len(n_folds)) {
      ns <- null_score[null_fold == k]; o <- which(fold == k)
      p[o] <- (1 + vapply(score[o], function(s) sum(ns >= s), numeric(1))) /
        (1 + length(ns))
    }
    colnames(weights) <- colnames(X)
    return(list(score = score, null_score = null_score, p = p, fc = ft$fc,
                stage1 = stage1, weights = weights))
  }
  if (method == "supervised") {
    s <- .pk_simulate_null(model, model$persons, mx, ml)
    lab <- rep(FALSE, n)
    lab[sample.int(n, max(2, round(synth * n)))] <- TRUE
    s <- .pk_inject(s$X, s$L, which(lab), ci, pk_correct, rt_shift)
    m2 <- model; m2$persons <- .pk_persons(model, s$X, s$L)
    Ztr <- stdz(.pk_features(m2, s$X, s$L, features)$Z)
    dat <- data.frame(y = factor(lab, levels = c(FALSE, TRUE)), Ztr)
    rf <- ranger::ranger(y ~ ., data = dat, num.trees = num_trees,
                         probability = TRUE, seed = sample.int(1e6, 1))
    pr <- function(M) {
      df <- as.data.frame(M); names(df) <- names(dat)[-1]
      stats::predict(rf, df)$predictions[, "TRUE"]
    }
    score <- pr(Zs); null_score <- unlist(lapply(null_Z, pr))
  }
  p <- (1 + vapply(score, function(s) sum(null_score >= s), numeric(1))) /
    (1 + length(null_score))
  list(score = score, null_score = null_score, p = p, fc = ft$fc,
       stage1 = stage1, weights = NULL)
}

#' Detect examinees with item preknowledge
#'
#' Scores every examinee for preknowledge with a machine learning model fed
#' with residuals of a two-parameter logistic model for the responses and a
#' lognormal model for the response times, and decides which examinees to
#' flag without labelled data. The cutoff comes from a model-based null: data
#' without preknowledge are simulated from the model fitted to the observed
#' data, scored by the same forest, and every examinee gets an empirical
#' p-value against those null scores. The p-values are adjusted for multiple
#' testing (Benjamini-Hochberg by default).
#'
#' Three learners are available. `"self-training"` (default) starts from
#' isolation forest scores and then learns which items carry the
#' preknowledge: in each of `n_iter` rounds, the examinees in the top
#' `top_q` share of the current scores serve as pseudo-labels, every item
#' gets a weight from how much faster and more accurate those examinees were
#' on it, and each examinee's new score is the weighted sum of their
#' fast-correct indices. Weights are always estimated on the other
#' `n_folds - 1` folds (cross-fitting), so no examinee scores themselves, and
#' the simulated null examinees are scored with the same fold weights. This
#' is a self-training scheme in the spirit of Pan (2022), with a linear
#' learner. `"isolation"` is the isolation forest alone, the learner Smith et
#' al. (2027) used for the same task, but with the null-calibrated cutoff in
#' place of a cutoff tuned on known cheaters. `"supervised"` trains a probability random forest (ranger) on simulated
#' data into which preknowledge was injected, so the labels are synthetic and
#' no real cheaters need to be known; it needs the suspected compromised
#' items (`ci`) and a guess of the effect size. It answers a different
#' question from the other two: which examinees show preknowledge of a known
#' or suspected item set.
#'
#' @param responses Matrix or data frame of 0/1 scores, examinees in rows.
#' @param rt Matrix of response times (seconds), same shape.
#' @param method `"self-training"`, `"isolation"` or `"supervised"`.
#' @param features `"residual"` (accuracy and time residuals, 2 columns per
#'   item), `"fc"` (one fast-correct index per item, the default) or `"raw"`
#'   (scores and log times).
#' @param ci Indices or names of suspected compromised items; needed by
#'   `"supervised"` (to inject synthetic preknowledge) and ignored otherwise.
#' @param pk_correct,rt_shift Assumed preknowledge effect for the synthetic
#'   examinees (`"supervised"` only).
#' @param synth Share of synthetic examinees with preknowledge in the
#'   training data (`"supervised"` only).
#' @param n_iter Number of self-training rounds.
#' @param top_q Share of examinees used as pseudo-labels in each round.
#' @param n_folds Number of cross-fitting folds.
#' @param n_null Number of simulated null data sets (each the size of the
#'   observed data).
#' @param alpha Level for flagging.
#' @param adjust Multiple-testing adjustment passed to [stats::p.adjust()];
#'   `"BH"` controls the false discovery rate, `"none"` the per-examinee
#'   false positive rate.
#' @param purify If `TRUE`, item parameters are re-estimated without the
#'   examinees flagged in a first pass and the analysis is repeated.
#' @param num_trees Number of trees.
#' @param sample_size Subsample size per isolation tree.
#' @param extension_level Extension level of the isolation forest (0 gives
#'   axis-parallel splits, as in Liu et al., 2008).
#' @param seed Optional random seed.
#' @param verbose Print progress.
#' @return An object of class `"pkforest"`: `table` (one row per examinee:
#'   score, p-value, adjusted p-value, flag), `items` (items ranked by how
#'   much faster and more accurate the flagged examinees were on them, with
#'   the mean self-training weight), `model`, `null_score`, `stage1`
#'   (isolation forest scores), `weights` (item weights per fold) and
#'   `settings`.
#' @references See [pk_references()].
#' @examples
#' d <- sim_pk(n = 300, n_items = 20, seed = 4)
#' fit <- pkforest(d$responses, d$rt, n_null = 2, num_trees = 100,
#'                 purify = FALSE, seed = 4, verbose = FALSE)
#' table(flag = fit$table$flag, true = d$ewp)
#' @export
pkforest <- function(responses, rt,
                     method = c("self-training", "isolation", "supervised"),
                     features = c("fc", "residual", "raw"), ci = NULL,
                     pk_correct = 0.9, rt_shift = 0.7,
                     synth = 0.1, n_iter = 3, top_q = 0.1, n_folds = 5,
                     n_null = 10, alpha = 0.05, adjust = "BH",
                     purify = TRUE, num_trees = 200, sample_size = 64,
                     extension_level = 0, seed = NULL, verbose = TRUE) {
  method <- match.arg(method); features <- match.arg(features)
  if (!is.null(seed)) set.seed(seed)
  X <- as.matrix(responses); storage.mode(X) <- "double"
  L <- log(as.matrix(rt)); storage.mode(L) <- "double"
  J <- ncol(X)
  if (is.null(colnames(X))) colnames(X) <- sprintf("item%02d", seq_len(J))
  if (nrow(X) < 50) stop("At least 50 examinees are needed.", call. = FALSE)
  if (is.character(ci)) {
    if (!all(ci %in% colnames(X))) stop("Unknown item names in 'ci'.",
                                        call. = FALSE)
    ci <- match(ci, colnames(X))
  }
  if (method == "self-training" && features != "fc")
    stop("method = 'self-training' needs features = 'fc'.", call. = FALSE)
  if (top_q <= 0 || top_q >= 0.5) stop("'top_q' must be in (0, 0.5).",
                                       call. = FALSE)
  if (method == "supervised") {
    if (is.null(ci))
      stop("method = 'supervised' needs the suspected items in 'ci'.",
           call. = FALSE)
    if (any(ci < 1 | ci > J)) stop("'ci' must index items.", call. = FALSE)
  }
  run <- function(model) .pk_pass(X, L, model, method, features, ci,
                                  n_null, num_trees, sample_size,
                                  extension_level, synth, n_iter, top_q,
                                  n_folds, pk_correct, rt_shift)
  t0 <- proc.time()[["elapsed"]]
  if (verbose) message("Fitting the 2PL and lognormal response-time model...")
  model <- fit_pk_model(X, exp(L))
  if (verbose) message("Scoring examinees and ", n_null, " null data sets...")
  res <- run(model)
  first_flag <- stats::p.adjust(res$p, adjust) <= alpha
  purified <- FALSE
  if (purify && any(first_flag) && sum(!first_flag) >= 50) {
    if (verbose) message("Purifying: refitting items without ",
                         sum(first_flag), " flagged examinees...")
    model <- fit_pk_model(X, exp(L), subset = !first_flag)
    res <- run(model); purified <- TRUE
  }
  p_adj <- stats::p.adjust(res$p, adjust)
  flag <- p_adj <= alpha
  tab <- data.frame(examinee = if (is.null(rownames(X))) seq_len(nrow(X))
                    else rownames(X),
                    score = res$score, p = res$p, p_adj = p_adj, flag = flag,
                    theta = model$persons$theta, tau = model$persons$tau,
                    stringsAsFactors = FALSE)
  structure(list(
    table = tab, items = .pk_item_rank(res$fc, flag, res$score, colnames(X),
                                       res$weights),
    model = model, null_score = res$null_score, first_flag = first_flag,
    stage1 = res$stage1, weights = res$weights,
    settings = list(method = method, features = features, ci = ci,
                    pk_correct = pk_correct, rt_shift = rt_shift,
                    synth = synth, n_iter = n_iter, top_q = top_q,
                    n_folds = n_folds, n_null = n_null, alpha = alpha,
                    adjust = adjust, purify = purify, purified = purified,
                    num_trees = num_trees, sample_size = sample_size,
                    extension_level = extension_level, seed = seed,
                    seconds = proc.time()[["elapsed"]] - t0),
    n = nrow(X), n_items = J), class = "pkforest")
}

.pk_item_rank <- function(fc, flag, score, nm, weights = NULL) {
  grp <- flag
  basis <- "flagged examinees"
  if (sum(grp) < 5) {
    grp <- score >= stats::quantile(score, 0.95)
    basis <- "top 5% anomaly scores (fewer than 5 flagged)"
  }
  m1 <- colMeans(fc[grp, , drop = FALSE]); m0 <- colMeans(fc[!grp, , drop = FALSE])
  v1 <- apply(fc[grp, , drop = FALSE], 2, stats::var)
  v0 <- apply(fc[!grp, , drop = FALSE], 2, stats::var)
  se <- sqrt(v1 / sum(grp) + v0 / sum(!grp))
  t <- (m1 - m0) / se
  out <- data.frame(item = nm, fc_flagged = m1, fc_others = m0,
                    difference = m1 - m0, t = t, stringsAsFactors = FALSE)
  if (!is.null(weights)) out$weight <- colMeans(weights)
  out <- out[order(-out$t), ]
  rownames(out) <- NULL
  attr(out, "basis") <- basis
  out
}
