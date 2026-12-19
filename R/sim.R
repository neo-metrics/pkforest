#' Simulate item responses and response times with item preknowledge
#'
#' Generates dichotomous responses from a two-parameter logistic model and
#' response times from the lognormal model of van der Linden (2006). A set of
#' compromised items is chosen, and a share of examinees answers those items
#' with preknowledge: they answer correctly with high probability and faster
#' than their speed predicts.
#'
#' @param n Number of examinees.
#' @param n_items Number of items.
#' @param ci Indices of compromised items. Defaults to the first
#'   `round(0.25 * n_items)` items.
#' @param prop_ewp Share of examinees with preknowledge.
#' @param pk_correct Probability that an examinee with preknowledge answers a
#'   compromised item correctly (used when it exceeds the model probability).
#' @param rt_shift Reduction of log response time on compromised items for
#'   examinees with preknowledge (0.7 roughly halves the time).
#' @param rho Correlation between ability and speed.
#' @param tau_sd Standard deviation of speed.
#' @param guess Lower asymptote (guessing) of every item. The default 0 gives
#'   the 2PL; a positive value generates 3PL data, which the 2PL used by
#'   [pkforest()] does not fit (useful to study misfit).
#' @param seed Optional random seed.
#' @return A list with `responses` (0/1 matrix), `rt` (seconds), `ewp`
#'   (logical, true preknowledge status), `ci`, `items` (data frame of
#'   generating item parameters) and `persons` (generating `theta`, `tau`).
#' @examples
#' d <- sim_pk(n = 200, n_items = 20, seed = 1)
#' str(d$responses); mean(d$ewp)
#' @export
sim_pk <- function(n = 1000, n_items = 40, ci = NULL, prop_ewp = 0.1,
                   pk_correct = 0.9, rt_shift = 0.7, rho = 0.3,
                   tau_sd = 0.3, guess = 0, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  if (is.null(ci)) ci <- seq_len(max(1, round(0.25 * n_items)))
  if (any(ci < 1 | ci > n_items)) stop("'ci' must index items.", call. = FALSE)
  a <- exp(stats::rnorm(n_items, 0, 0.25))
  b <- stats::rnorm(n_items, 0, 1)
  beta <- stats::rnorm(n_items, 4, 0.3)
  alpha <- stats::runif(n_items, 1.5, 2.5)
  z1 <- stats::rnorm(n); z2 <- stats::rnorm(n)
  theta <- z1
  tau <- tau_sd * (rho * z1 + sqrt(1 - rho^2) * z2)
  P <- guess + (1 - guess) *
    stats::plogis(outer(theta, b, "-") * rep(a, each = n))
  ewp <- rep(FALSE, n)
  n_ewp <- round(prop_ewp * n)
  if (n_ewp > 0) ewp[sample.int(n, n_ewp)] <- TRUE
  P[ewp, ci] <- pmax(P[ewp, ci], pk_correct)
  X <- matrix(stats::rbinom(n * n_items, 1, P), n, n_items)
  mu <- outer(-tau, beta, "+")
  logT <- mu + matrix(stats::rnorm(n * n_items), n, n_items) /
    rep(alpha, each = n)
  logT[ewp, ci] <- logT[ewp, ci] - rt_shift
  nm <- sprintf("item%02d", seq_len(n_items))
  colnames(X) <- colnames(logT) <- nm
  list(responses = X, rt = exp(logT), ewp = ewp, ci = ci,
       items = data.frame(item = nm, a = a, b = b, beta = beta,
                          alpha = alpha, compromised = seq_len(n_items) %in% ci),
       persons = data.frame(theta = theta, tau = tau))
}
