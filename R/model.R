#' Fit the response and response-time model
#'
#' Fits a two-parameter logistic model to the responses by joint maximum a
#' posteriori estimation (standard normal prior on ability, normal prior on
#' slopes centred at 1) and the lognormal response-time model of van der
#' Linden (2006) by alternating least squares. The fitted model supplies the
#' residual features and generates the no-preknowledge null data.
#'
#' @param responses Matrix or data frame of 0/1 scores (examinees in rows).
#'   Missing values are allowed.
#' @param rt Matrix of response times in seconds, same shape. Missing values
#'   are allowed.
#' @param subset Optional logical or index vector: examinees used to estimate
#'   the item parameters. Person parameters are estimated for everyone.
#' @param max_iter Maximum number of iterations.
#' @param tol Convergence tolerance on the change in parameters.
#' @return An object of class `"pk_model"` with item parameters (`a`, `d`,
#'   `b`, `beta`, `alpha`), person parameters (`theta`, `tau`) and fit
#'   information.
#' @examples
#' d <- sim_pk(n = 300, n_items = 20, seed = 2)
#' m <- fit_pk_model(d$responses, d$rt)
#' cor(m$items$b, d$items$b)
#' @export
fit_pk_model <- function(responses, rt, subset = NULL, max_iter = 100,
                         tol = 1e-4) {
  X <- as.matrix(responses); storage.mode(X) <- "double"
  R0 <- as.matrix(rt)
  if (any(R0 <= 0, na.rm = TRUE) || any(is.infinite(R0)))
    stop("'rt' must be positive (or NA).", call. = FALSE)
  L <- log(R0); storage.mode(L) <- "double"
  if (!identical(dim(X), dim(L)))
    stop("'responses' and 'rt' must have the same dimensions.", call. = FALSE)
  if (any(!is.na(X) & !(X %in% c(0, 1))))
    stop("'responses' must be 0/1 (or NA).", call. = FALSE)
  n <- nrow(X); J <- ncol(X)
  use <- rep(TRUE, n)
  if (!is.null(subset)) {
    use <- rep(FALSE, n); use[subset] <- TRUE
  }
  ## ---- 2PL by joint MAP ----
  Mx <- !is.na(X); X0 <- X; X0[!Mx] <- 0
  pc <- (colSums(X0[use, , drop = FALSE]) + 0.5) /
    (colSums(Mx[use, , drop = FALSE]) + 1)
  d <- stats::qlogis(pc); a <- rep(1, J)
  ps <- (rowSums(X0) + 0.5) / (rowSums(Mx) + 1)
  theta <- as.vector(scale(stats::qlogis(ps))); theta[!is.finite(theta)] <- 0
  conv <- FALSE
  for (it in seq_len(max_iter)) {
    old <- c(a, d, theta)
    for (k in 1:3) {                      # person Newton steps
      P <- stats::plogis(outer(theta, a) + rep(d, each = n))
      R <- (X0 - P) * Mx; W <- P * (1 - P) * Mx
      g <- as.vector(R %*% a) - theta
      h <- -as.vector(W %*% a^2) - 1
      theta <- theta - g / h
    }
    for (k in 1:3) {                      # item Newton steps (2 x 2)
      P <- stats::plogis(outer(theta, a) + rep(d, each = n))
      R <- (X0 - P) * Mx * use; W <- P * (1 - P) * Mx * use
      ga <- colSums(R * theta) - (a - 1) / 0.25
      gd <- colSums(R) - d / 9
      haa <- -colSums(W * theta^2) - 1 / 0.25
      had <- -colSums(W * theta)
      hdd <- -colSums(W) - 1 / 9
      det <- haa * hdd - had^2
      a <- a - (hdd * ga - had * gd) / det
      d <- d - (haa * gd - had * ga) / det
      a <- pmin(pmax(a, 0.1), 5)
    }
    m <- mean(theta[use]); s <- stats::sd(theta[use])
    theta <- (theta - m) / s; d <- d + a * m; a <- a * s
    if (max(abs(c(a, d, theta) - old)) < tol) { conv <- TRUE; break }
  }
  ## ---- lognormal RT ----
  Ml <- !is.na(L); L0 <- L; L0[!Ml] <- 0
  tau <- rep(0, n); alpha <- rep(1, J)
  beta <- colSums(L0[use, , drop = FALSE]) / colSums(Ml[use, , drop = FALSE])
  for (it in seq_len(max_iter)) {
    old <- c(beta, tau, alpha)
    w <- rep(alpha^2, each = n) * Ml
    tau <- rowSums(w * (rep(beta, each = n) - L0)) / rowSums(w)
    tau <- tau - mean(tau[use])
    beta <- colSums(((L0 + tau) * Ml)[use, , drop = FALSE]) /
      colSums(Ml[use, , drop = FALSE])
    E <- (L0 - outer(-tau, beta, "+")) * Ml
    sig <- sqrt(colSums((E^2)[use, , drop = FALSE]) /
                  colSums(Ml[use, , drop = FALSE]))
    alpha <- 1 / pmax(sig, 1e-3)
    if (max(abs(c(beta, tau, alpha) - old)) < tol) break
  }
  nm <- colnames(X); if (is.null(nm)) nm <- sprintf("item%02d", seq_len(J))
  structure(list(
    items = data.frame(item = nm, a = a, d = d, b = -d / a, beta = beta,
                       alpha = alpha, stringsAsFactors = FALSE),
    persons = data.frame(theta = theta, tau = tau),
    n = n, n_items = J, subset = use, converged = conv,
    missing = list(responses = !Mx, rt = !Ml)),
    class = "pk_model")
}

#' @export
print.pk_model <- function(x, ...) {
  cat(sprintf("pk_model: 2PL + lognormal RT, %d examinees, %d items%s\n",
              x$n, x$n_items,
              if (all(x$subset)) "" else
                sprintf(" (items estimated on %d)", sum(x$subset))))
  cat(sprintf("  slopes %.2f-%.2f, time intensities %.2f-%.2f\n",
              min(x$items$a), max(x$items$a), min(x$items$beta),
              max(x$items$beta)))
  invisible(x)
}

## Standardized residuals: accuracy and log time.
.pk_residuals <- function(model, X, L) {
  it <- model$items; th <- model$persons$theta; ta <- model$persons$tau
  n <- nrow(X)
  P <- stats::plogis(outer(th, it$a) + rep(it$d, each = n))
  P <- pmin(pmax(P, 1e-6), 1 - 1e-6)
  zr <- (X - P) / sqrt(P * (1 - P))
  zt <- (L - outer(-ta, it$beta, "+")) * rep(it$alpha, each = n)
  zr[is.na(zr)] <- 0; zt[is.na(zt)] <- 0
  list(ra = zr, rt = zt)
}

## Re-estimate person parameters with item parameters fixed.
.pk_persons <- function(model, X, L, iter = 20) {
  it <- model$items; n <- nrow(X)
  Mx <- !is.na(X); X0 <- X; X0[!Mx] <- 0
  th <- rep(0, n)
  for (k in seq_len(iter)) {
    P <- stats::plogis(outer(th, it$a) + rep(it$d, each = n))
    g <- as.vector(((X0 - P) * Mx) %*% it$a) - th
    h <- -as.vector((P * (1 - P) * Mx) %*% it$a^2) - 1
    th <- th - g / h
  }
  Ml <- !is.na(L); L0 <- L; L0[!Ml] <- 0
  w <- rep(it$alpha^2, each = n) * Ml
  ta <- rowSums(w * (rep(it$beta, each = n) - L0)) / rowSums(w)
  data.frame(theta = th, tau = ta)
}

## Simulate null (no preknowledge) data at given person parameters.
.pk_simulate_null <- function(model, persons, miss_x = NULL, miss_l = NULL) {
  it <- model$items; n <- nrow(persons); J <- nrow(it)
  P <- stats::plogis(outer(persons$theta, it$a) + rep(it$d, each = n))
  X <- matrix(stats::rbinom(n * J, 1, P), n, J)
  L <- outer(-persons$tau, it$beta, "+") +
    matrix(stats::rnorm(n * J), n, J) / rep(it$alpha, each = n)
  if (!is.null(miss_x)) X[miss_x] <- NA
  if (!is.null(miss_l)) L[miss_l] <- NA
  list(X = X, L = L)
}
