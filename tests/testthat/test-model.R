test_that("fit_pk_model recovers generating parameters", {
  d <- sim_pk(n = 1500, n_items = 20, prop_ewp = 0, seed = 4)
  m <- fit_pk_model(d$responses, d$rt)
  expect_s3_class(m, "pk_model")
  expect_gt(cor(m$items$b, d$items$b), 0.95)
  expect_gt(cor(m$items$a, d$items$a), 0.6)
  expect_gt(cor(m$items$beta, d$items$beta), 0.99)
  expect_gt(cor(m$items$alpha, d$items$alpha), 0.9)
  expect_gt(cor(m$persons$theta, d$persons$theta), 0.85)
  expect_gt(cor(m$persons$tau, d$persons$tau), 0.9)
  expect_output(print(m), "pk_model")
})

test_that("fit_pk_model handles missing values and checks input", {
  d <- sim_pk(n = 300, n_items = 10, seed = 5)
  X <- d$responses; T <- d$rt
  X[sample(length(X), 100)] <- NA; T[sample(length(T), 100)] <- NA
  m <- fit_pk_model(X, T)
  expect_true(all(is.finite(m$persons$theta)))
  expect_true(all(is.finite(m$persons$tau)))
  expect_error(fit_pk_model(X[, -1], T), "same dimensions")
  X2 <- d$responses; X2[1, 1] <- 2
  expect_error(fit_pk_model(X2, d$rt), "0/1")
  T2 <- d$rt; T2[1, 1] <- -1
  expect_error(fit_pk_model(d$responses, T2), "positive")
})
