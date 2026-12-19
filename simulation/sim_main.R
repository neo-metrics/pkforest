## Simulation: false positives and power of pkforest (v0.1.0)
args <- commandArgs(TRUE); reps <- as.integer(args[1]); out <- args[2]
for (f in list.files("/home/user/work/pkforest/R", full.names = TRUE)) source(f)
auc <- function(s, y) { r <- rank(s); (sum(r[y]) - sum(y) * (sum(y) + 1) / 2) / (sum(y) * sum(!y)) }
cond <- expand.grid(n = c(500, 1000), J = c(20, 40), prop = c(0, .05, .10),
                    guess = 0, stringsAsFactors = FALSE)
cond <- rbind(cond, expand.grid(n = 1000, J = 40, prop = c(0, .10), guess = .2))
jobs <- expand.grid(c = seq_len(nrow(cond)), r = seq_len(reps))
one <- function(i) {
  cc <- cond[jobs$c[i], ]; seed <- 1000 * jobs$c[i] + jobs$r[i]
  d <- sim_pk(n = cc$n, n_items = cc$J, prop_ewp = cc$prop, guess = cc$guess, seed = seed)
  k <- length(d$ci)
  res <- list()
  half <- c(d$ci[seq_len(ceiling(k / 2))],
            setdiff(seq_len(cc$J), d$ci)[seq_len(floor(k / 2))])
  for (m in c("self-training", "isolation", "supervised", "supervised_half")) {
    t0 <- proc.time()[[3]]
    fit <- tryCatch(pkforest(d$responses, d$rt, method = sub("_half", "", m),
                             ci = if (m == "supervised") d$ci else if (m == "supervised_half") half,
                             seed = seed, verbose = FALSE), error = function(e) NULL)
    if (is.null(fit)) next
    tb <- fit$table; y <- d$ewp
    res[[m]] <- data.frame(cond = jobs$c[i], rep = jobs$r[i], n = cc$n, J = cc$J,
      prop = cc$prop, guess = cc$guess, method = m,
      flags = sum(tb$flag), tp = sum(tb$flag & y), fp = sum(tb$flag & !y),
      n_ewp = sum(y), honest_p05 = mean(tb$p[!y] < .05),
      auc = if (any(y)) auc(tb$score, y) else NA,
      item_recovery = if (any(y)) mean(head(fit$items$item, k) %in% colnames(d$responses)[d$ci]) else NA,
      sec = proc.time()[[3]] - t0)
  }
  do.call(rbind, res)
}
res <- do.call(rbind, parallel::mclapply(seq_len(nrow(jobs)), one, mc.cores = parallel::detectCores()))
saveRDS(res, out)
cat("done\n")
