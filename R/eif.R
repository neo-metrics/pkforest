## Extended isolation forest (Hariri, Carrasco Kind & Brunner, 2021), written
## in base R so the package needs no compiled isolation-forest dependency.

.c_n <- function(n) {
  out <- numeric(length(n))
  big <- n > 2
  out[big] <- 2 * (log(n[big] - 1) + 0.5772156649) - 2 * (n[big] - 1) / n[big]
  out[n == 2] <- 1
  out
}

.eif_tree <- function(Z, max_depth, ext) {
  p <- ncol(Z)
  k <- min(p, ext + 1)
  cap <- 2^(max_depth + 1)
  left <- right <- size <- integer(cap)
  depth <- integer(cap); leaf <- logical(cap)
  off <- numeric(cap); dims <- vector("list", cap); wts <- vector("list", cap)
  rows <- vector("list", cap)
  rows[[1]] <- seq_len(nrow(Z)); n_nodes <- 1L; stack <- 1L
  while (length(stack)) {
    v <- stack[length(stack)]; stack <- stack[-length(stack)]
    r <- rows[[v]]; size[v] <- length(r)
    if (length(r) <= 1 || depth[v] >= max_depth) { leaf[v] <- TRUE; next }
    dd <- sort(sample.int(p, k)); w <- stats::rnorm(k)
    sub <- Z[r, dd, drop = FALSE]
    lo <- apply(sub, 2, min); hi <- apply(sub, 2, max)
    if (all(hi - lo < 1e-12)) { leaf[v] <- TRUE; next }
    pt <- stats::runif(k, lo, hi)
    proj <- as.vector(sub %*% w); o <- sum(pt * w)
    goL <- proj <= o
    if (all(goL) || !any(goL)) { leaf[v] <- TRUE; next }
    dims[[v]] <- dd; wts[[v]] <- w; off[v] <- o
    lc <- n_nodes + 1L; rc <- n_nodes + 2L; n_nodes <- n_nodes + 2L
    left[v] <- lc; right[v] <- rc
    depth[c(lc, rc)] <- depth[v] + 1L
    rows[[lc]] <- r[goL]; rows[[rc]] <- r[!goL]
    stack <- c(stack, lc, rc)
  }
  i <- seq_len(n_nodes)
  list(left = left[i], right = right[i], size = size[i], depth = depth[i],
       leaf = leaf[i], off = off[i], dims = dims[i], wts = wts[i])
}

.eif_path <- function(tree, Z) {
  node <- rep(1L, nrow(Z))
  repeat {
    act <- which(!tree$leaf[node])
    if (!length(act)) break
    for (v in unique(node[act])) {
      idx <- act[node[act] == v]
      proj <- as.vector(Z[idx, tree$dims[[v]], drop = FALSE] %*% tree$wts[[v]])
      node[idx] <- ifelse(proj <= tree$off[v], tree$left[v], tree$right[v])
    }
  }
  tree$depth[node] + .c_n(tree$size[node])
}

#' Extended isolation forest
#'
#' Grows an extended isolation forest (Hariri et al., 2021) and returns
#' anomaly scores. Each split uses a random hyperplane through
#' `extension_level + 1` randomly chosen features; `extension_level = 0`
#' gives the original isolation forest of Liu et al. (2008).
#'
#' @param Z Numeric matrix (rows are cases).
#' @param newdata Optional matrices to score with the same forest, given as a
#'   list.
#' @param num_trees Number of trees.
#' @param sample_size Subsample size per tree (256 in Liu et al., 2008).
#' @param extension_level Number of extra dimensions per hyperplane.
#' @param seed Optional random seed.
#' @return A list with `score` (anomaly scores of `Z`, in 0-1, higher is more
#'   anomalous), `newscore` (list of scores for `newdata`) and `forest`.
#' @examples
#' set.seed(1)
#' Z <- rbind(matrix(rnorm(400), 200), c(5, 5))
#' s <- eif(Z, num_trees = 50)$score
#' which.max(s)
#' @export
eif <- function(Z, newdata = NULL, num_trees = 200, sample_size = 256,
                extension_level = NULL, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  Z <- as.matrix(Z)
  if (is.null(extension_level)) extension_level <- ncol(Z) - 1
  psi <- min(sample_size, nrow(Z))
  md <- ceiling(log2(psi))
  forest <- lapply(seq_len(num_trees), function(t)
    .eif_tree(Z[sample.int(nrow(Z), psi), , drop = FALSE], md,
              extension_level))
  sc <- function(M) {
    h <- rowMeans(vapply(forest, .eif_path, numeric(nrow(M)), Z = M))
    2^(-h / .c_n(psi))
  }
  list(score = sc(Z),
       newscore = if (is.null(newdata)) NULL else lapply(newdata, function(M)
         sc(as.matrix(M))),
       forest = forest, sample_size = psi)
}
