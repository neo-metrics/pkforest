#' Written report of a pkforest analysis
#'
#' Writes a short Markdown report: data and settings, how many examinees
#' were flagged and how the cutoff was set, the suspected items, the limits
#' of the analysis and the sources with their pages and original
#' statements.
#'
#' @param x A `"pkforest"` object.
#' @param file Optional path; when given, the report is written there.
#' @return The report as a character vector of lines (invisibly when `file`
#'   is given).
#' @examples
#' d <- sim_pk(n = 300, n_items = 20, seed = 5)
#' fit <- pkforest(d$responses, d$rt, n_null = 2, purify = FALSE, seed = 5,
#'                 verbose = FALSE)
#' cat(head(pk_report(fit), 15), sep = "\n")
#' @export
pk_report <- function(x, file = NULL) {
  if (!inherits(x, "pkforest")) stop("'x' must be a pkforest object.",
                                     call. = FALSE)
  s <- x$settings; t <- x$table; it <- x$items
  fmt <- function(v) formatC(v, digits = 3, format = "g")
  learner <- switch(s$method,
    "self-training" = sprintf("an isolation forest (Liu et al., 2008) gave starting scores; then, for %d rounds, the top %s%% of examinees served as pseudo-labels, each item got a weight from how much faster and more accurate those examinees were on it, and each examinee was rescored as the weighted sum of their fast-correct indices. Weights came from the other %d folds (cross-fitting; Chernozhukov et al., 2018), so no examinee scored themselves. This follows the self-training idea of Pan (2022, p. 52), who notes that \"there is no labeled data yet in the first iteration.\"", s$n_iter, fmt(100 * s$top_q), s$n_folds - 1),
    "isolation" = "an isolation forest (Liu et al., 2008; Hariri et al., 2021), the learner Smith et al. (2027) used for this task.",
    "supervised" = sprintf("a probability random forest (ranger; Wright & Ziegler, 2017) trained on simulated data with synthetic preknowledge on the %d suspected items (correct with probability %s, log time shorter by %s), so no real cheaters had to be known.", length(s$ci), fmt(s$pk_correct), fmt(s$rt_shift)))
  flagged <- t[t$flag, ]; flagged <- flagged[order(flagged$p), ]
  L <- c(
    "# Item preknowledge report (pkforest)", "",
    "## Data and settings", "",
    sprintf("- Examinees: %d; items: %d.", x$n, x$n_items),
    "- Model: two-parameter logistic for the responses and the lognormal model for log response times (van der Linden, 2006). For each examinee and item, the fast-correct index is the accuracy residual minus the standardized log-time residual, divided by the square root of 2: large values mean faster and more accurate than the model predicts.",
    sprintf("- Learner: %s", learner),
    sprintf("- Cutoff: %d data sets without preknowledge were simulated from the fitted model (examinees at their own estimates, model refitted to each), scored the same way, and every examinee got an empirical p-value against those null scores; p-values were %s-adjusted and examinees with adjusted p <= %s were flagged.", s$n_null, s$adjust, fmt(s$alpha)),
    sprintf("- Purification: %s.", if (s$purified)
      sprintf("item parameters were re-estimated without the %d examinees flagged in a first pass", sum(x$first_flag)) else "not applied"),
    sprintf("- Run time: %.0f s.", s$seconds), "",
    "## Flagged examinees", "",
    sprintf("%d examinees were flagged.", nrow(flagged)))
  if (nrow(flagged)) {
    L <- c(L, "", "| Examinee | Score | p | Adjusted p |", "|---|---|---|---|",
           sprintf("| %s | %s | %s | %s |", utils::head(flagged$examinee, 20),
                   fmt(utils::head(flagged$score, 20)),
                   fmt(utils::head(flagged$p, 20)),
                   fmt(utils::head(flagged$p_adj, 20))))
    if (nrow(flagged) > 20) L <- c(L, "", sprintf("(%d more in `$table`.)",
                                                  nrow(flagged) - 20))
  }
  L <- c(L, "", "## Suspected items", "",
         sprintf("Items ranked by the contrast (Welch t) in the fast-correct index between %s and the rest. This ranking is descriptive: it has no significance test of its own.", attr(it, "basis")),
         "", "| Item | Mean fc, flagged | Mean fc, others | t |", "|---|---|---|---|",
         sprintf("| %s | %s | %s | %s |", utils::head(it$item, 10),
                 fmt(utils::head(it$fc_flagged, 10)),
                 fmt(utils::head(it$fc_others, 10)), fmt(utils::head(it$t, 10))),
         "", "## Limits", "",
         "- A flag is statistical evidence that responses were faster and more accurate than the model predicts on a set of items. It is not proof of misconduct and should lead to review, not to a sanction on its own.",
         "- The cutoff is only as good as the model: if the 2PL or the lognormal model fits the real data poorly, the null may be too clean and the false positive rate may exceed alpha.",
         "- Smith et al. (2027) chose their cutoff from \"the anomaly cutoff score that maximizes the F1 score at a given contamination level\", which needs known cheaters; pkforest's null-based cutoff does not, but it has only been studied in the package's own simulations.",
         "", "## Sources", "")
  refs <- pk_references()
  for (k in unique(refs$key)) {
    rr <- refs[refs$key == k, ]
    L <- c(L, sprintf("- %s", rr$citation[1]))
    for (i in seq_len(nrow(rr))) if (nzchar(rr$quote[i]))
      L <- c(L, sprintf("    - %s: \"%s\" (checked: %s)", rr$page[i],
                        rr$quote[i], rr$checked[i]))
  }
  if (!is.null(file)) { writeLines(L, file); return(invisible(L)) }
  L
}
