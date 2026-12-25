# tests/testthat/test-embedding.R
# classicalMDS() and embeddingDistanceMetrics() (R/utils/clustering.R).
#
# Run this file alone from the project root with:
#   testthat::test_file("tests/testthat/test-embedding.R")
library(testthat)

test_that("classicalMDS() equals cmdscale() on Euclidean distances", {
  set.seed(1)
  x <- matrix(rnorm(300 * 6), 300) %*% diag(6:1)
  a <- classicalMDS(x)
  b <- cmdscale(dist(x), k = 2)
  expect_equal(abs(a), abs(unname(b)), tolerance = 1e-8)
})

test_that("classicalMDS() gives one row per event above 5,000 events", {
  # MDS once ran on 5,000 events and its coordinates were recycled over the rest.
  set.seed(1)
  x <- matrix(rnorm(10000 * 4), 10000)
  m <- classicalMDS(x)
  expect_equal(dim(m), c(10000, 2))
  expect_false(isTRUE(all.equal(m[1:5000, ], m[5001:10000, ])))
  expect_equal(dim(classicalMDS(x[, 1, drop = FALSE])), c(10000, 2))
})

test_that("distance metrics are right and stay cheap for large analyses", {
  set.seed(1)
  x <- scale(matrix(rnorm(400 * 2), 400))
  same <- embeddingDistanceMetrics(x, x)
  expect_equal(same$error, 0)
  expect_equal(same$correlation, 1)
  big <- matrix(rnorm(50000 * 10), 50000)
  took <- system.time(m <- embeddingDistanceMetrics(big, big[, 1:2]))[["elapsed"]]
  expect_true(is.finite(m$error) && m$correlation > 0 && m$correlation < 1)
  expect_lt(took, 5)
})
