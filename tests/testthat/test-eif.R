test_that("eif isolates an obvious outlier", {
  set.seed(6)
  Z <- rbind(matrix(rnorm(600), 300), c(6, 6))
  for (ext in c(0, 1)) {
    s <- eif(Z, num_trees = 100, extension_level = ext, seed = 6)$score
    expect_equal(which.max(s), 301)
    expect_true(all(s > 0 & s < 1))
  }
})

test_that("eif scores new data with the same forest", {
  set.seed(7)
  Z <- matrix(rnorm(400), 200)
  f <- eif(Z, newdata = list(matrix(c(0, 0, 8, 8), 2, byrow = TRUE)),
           num_trees = 100, seed = 7)
  expect_length(f$newscore[[1]], 2)
  expect_gt(f$newscore[[1]][2], f$newscore[[1]][1])
})
