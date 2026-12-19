test_that("sim_pk returns consistent shapes and truth", {
  d <- sim_pk(n = 200, n_items = 12, prop_ewp = 0.1, seed = 1)
  expect_equal(dim(d$responses), c(200, 12))
  expect_equal(dim(d$rt), c(200, 12))
  expect_true(all(d$responses %in% c(0, 1)))
  expect_true(all(d$rt > 0))
  expect_equal(sum(d$ewp), 20)
  expect_equal(d$ci, 1:3)
  expect_equal(d$items$compromised, (1:12) %in% 1:3)
})

test_that("preknowledge makes compromised items faster and more accurate", {
  d <- sim_pk(n = 2000, n_items = 10, prop_ewp = 0.2, seed = 2)
  ci <- d$ci
  expect_gt(mean(d$responses[d$ewp, ci]), mean(d$responses[!d$ewp, ci]))
  expect_lt(mean(log(d$rt[d$ewp, ci])), mean(log(d$rt[!d$ewp, ci])))
})

test_that("guessing raises the floor", {
  a <- sim_pk(n = 3000, n_items = 10, guess = 0.3, prop_ewp = 0, seed = 3)
  b <- sim_pk(n = 3000, n_items = 10, guess = 0, prop_ewp = 0, seed = 3)
  expect_gt(mean(a$responses), mean(b$responses))
})

test_that("sim_pk checks ci", {
  expect_error(sim_pk(n = 10, n_items = 5, ci = 7), "index")
})
