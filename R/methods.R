#' @export
print.pkforest <- function(x, ...) {
  s <- x$settings; t <- x$table
  cat(sprintf("pkforest (%s): %d examinees, %d items\n", s$method, x$n,
              x$n_items))
  cat(sprintf("Flagged: %d examinees (%s-adjusted p <= %.3g)%s\n",
              sum(t$flag), s$adjust, s$alpha,
              if (s$purified) ", after purification" else ""))
  if (any(t$flag)) {
    o <- t[t$flag, ]; o <- o[order(o$p), ]
    print(utils::head(o[, c("examinee", "score", "p", "p_adj")], 10),
          row.names = FALSE, digits = 3)
    if (nrow(o) > 10) cat(sprintf("... and %d more\n", nrow(o) - 10))
  }
  cat("Items most suspected (", attr(x$items, "basis"), "):\n", sep = "")
  cat("  ", paste(utils::head(x$items$item, min(10, nrow(x$items))),
                  collapse = ", "), "\n", sep = "")
  invisible(x)
}

#' @export
summary.pkforest <- function(object, ...) {
  t <- object$table
  structure(list(n = object$n, n_flag = sum(t$flag),
                 p_quantiles = stats::quantile(t$p, c(.01, .05, .25, .5)),
                 items = utils::head(object$items, 10),
                 settings = object$settings),
            class = "summary.pkforest")
}

#' @export
print.summary.pkforest <- function(x, ...) {
  s <- x$settings
  cat(sprintf("Method: %s; features: %s; null data sets: %d; purified: %s\n",
              s$method, s$features, s$n_null, s$purified))
  cat(sprintf("Flagged %d of %d examinees (%s, alpha = %.3g)\n", x$n_flag,
              x$n, s$adjust, s$alpha))
  cat("Unadjusted p-value quantiles:\n"); print(round(x$p_quantiles, 4))
  cat("Top suspected items:\n")
  print(x$items, row.names = FALSE, digits = 3)
  invisible(x)
}

#' Plot a pkforest result
#'
#' Left: the examinees' scores against the null scores (the line marks the
#' smallest flagged score). Right: the items ranked by the contrast between
#' flagged and other examinees on the fast-correct index.
#'
#' @param x A `"pkforest"` object.
#' @param n_items Number of items shown on the right.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @export
plot.pkforest <- function(x, n_items = 15, ...) {
  op <- graphics::par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
  on.exit(graphics::par(op))
  t <- x$table
  br <- pretty(range(c(t$score, x$null_score)), 40)
  h0 <- graphics::hist(x$null_score, breaks = br, plot = FALSE)
  h1 <- graphics::hist(t$score, breaks = br, plot = FALSE)
  graphics::plot(h0$mids, h0$density, type = "l", lty = 2,
                 ylim = range(0, h0$density, h1$density),
                 xlab = "Score", ylab = "Density",
                 main = "Observed vs. null scores")
  graphics::lines(h1$mids, h1$density, lwd = 2)
  if (any(t$flag)) graphics::abline(v = min(t$score[t$flag]), col = "grey40")
  graphics::legend("topright", c("observed", "null"), lty = c(1, 2),
                   lwd = c(2, 1), bty = "n")
  it <- utils::head(x$items, n_items)
  graphics::dotchart(rev(it$t), labels = rev(it$item), pch = 19,
                     xlab = "Contrast t (fast-correct index)",
                     main = "Suspected items")
  graphics::abline(v = 0, lty = 3)
  invisible(x)
}
