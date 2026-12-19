test_that("self-training finds examinees and items with preknowledge", {
  d <- sim_pk(n = 800, n_items = 30, prop_ewp = 0.1, seed = 8)
  fit <- pkforest(d$responses, d$rt, seed = 8, verbose = FALSE)
  expect_s3_class(fit, "pkforest")
  tp <- sum(fit$table$flag & d$ewp); fp <- sum(fit$table$flag & !d$ewp)
  expect_gt(tp, 50)
  expect_lt(fp / max(1, tp + fp), 0.2)
  k <- length(d$ci)
  expect_gte(mean(head(fit$items$item, k) %in% colnames(d$responses)[d$ci]),
             0.8)
  expect_equal(dim(fit$weights), c(5, 30))
  expect_output(print(fit), "Flagged")
  expect_output(print(summary(fit)), "Method")
})

test_that("no preknowledge gives few flags and calibrated p-values", {
  d <- sim_pk(n = 600, n_items = 20, prop_ewp = 0, seed = 9)
  fit <- pkforest(d$responses, d$rt, seed = 9, verbose = FALSE)
  expect_lte(sum(fit$table$flag), 3)
  expect_lt(abs(mean(fit$table$p < 0.1) - 0.1), 0.05)
})

test_that("isolation and supervised methods run", {
  d <- sim_pk(n = 400, n_items = 20, prop_ewp = 0.1, seed = 10)
  a <- pkforest(d$responses, d$rt, method = "isolation", num_trees = 50,
                n_null = 2, purify = FALSE, seed = 10, verbose = FALSE)
  b <- pkforest(d$responses, d$rt, method = "supervised", ci = d$ci,
                num_trees = 100, n_null = 2, purify = FALSE, seed = 10,
                verbose = FALSE)
  for (f in list(a, b)) {
    expect_equal(nrow(f$table), 400)
    expect_true(all(f$table$p > 0 & f$table$p <= 1))
  }
  auc <- function(s, y) { r <- rank(s)
    (sum(r[y]) - sum(y) * (sum(y) + 1) / 2) / (sum(y) * sum(!y)) }
  expect_gt(auc(b$table$score, d$ewp), 0.85)
  ci_names <- colnames(d$responses)[d$ci]
  c2 <- pkforest(d$responses, d$rt, method = "supervised", ci = ci_names,
                 num_trees = 50, n_null = 1, purify = FALSE, seed = 1,
                 verbose = FALSE)
  expect_equal(c2$settings$ci, d$ci)
})

test_that("argument checks", {
  d <- sim_pk(n = 100, n_items = 10, seed = 11)
  expect_error(pkforest(d$responses, d$rt, method = "supervised",
                        verbose = FALSE), "ci")
  expect_error(pkforest(d$responses, d$rt, features = "raw",
                        verbose = FALSE), "fc")
  expect_error(pkforest(d$responses[1:20, ], d$rt[1:20, ], verbose = FALSE),
               "50")
  expect_error(pkforest(d$responses, d$rt, top_q = 0.7, verbose = FALSE),
               "top_q")
  expect_error(pkforest(d$responses, d$rt, method = "supervised",
                        ci = "nope", verbose = FALSE), "Unknown")
})

test_that("report and references", {
  d <- sim_pk(n = 300, n_items = 15, seed = 12)
  fit <- pkforest(d$responses, d$rt, n_null = 2, purify = FALSE, seed = 12,
                  verbose = FALSE)
  rep <- pk_report(fit)
  expect_true(any(grepl("Flagged examinees", rep)))
  expect_true(any(grepl("Smith", rep)))
  f <- tempfile(fileext = ".md"); pk_report(fit, f)
  expect_true(file.exists(f))
  r <- pk_references()
  expect_true(all(c("key", "citation", "page", "quote") %in% names(r)))
  expect_true(all(nzchar(r$citation)))
  expect_equal(unique(pk_references("liu2008")$key), "liu2008")
  pdf(NULL); expect_invisible(plot(fit)); dev.off()
})
