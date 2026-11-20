# tests/testthat/test-large-files.R
# Fast FCS block reading (R/utils/hd_loading.R) and clustering every event of
# a file from an analysed sample (labelAllEventsInFile(), R/utils/bonsai_utils.R).
#
# Run this file alone from the project root with:
#   testthat::test_file("tests/testthat/test-large-files.R")
library(testthat)

.source_relative_to_root("R/utils/clustering.R")
.source_relative_to_root("R/utils/hd_loading.R")
.source_relative_to_root("R/utils/preprocessing.R")
.source_relative_to_root("R/utils/bonsai_utils.R")

test_that("readFCSEventBlock returns the same values as read.FCS", {
  skip_if_not_installed("flowCore")
  path <- make_test_fcs(n_events = 3000, n_fluor = 4)
  block <- readFCSEventBlock(path, 1001, 1500)
  ref <- flowCore::exprs(flowCore::read.FCS(path, which.lines = 1001:1500, truncate_max_range = FALSE))
  expect_equal(block, ref, check.attributes = FALSE)
  expect_equal(unname(colnames(block)), unname(colnames(ref)))
})

test_that("readFCSchunked keeps every step-th event of a large file", {
  skip_if_not_installed("flowCore")
  path <- make_test_fcs(n_events = 10000, n_fluor = 4)
  # Small blocks so the block-boundary logic is exercised.
  res <- readFCSchunked(path, max_events = 3000, block_events = 1234)
  expect_true(res$subsampled)
  expect_equal(res$step, 4L)
  full <- flowCore::exprs(flowCore::read.FCS(path, truncate_max_range = FALSE))
  expect_equal(flowCore::exprs(res$ff), full[seq(1, 10000, by = 4), ], check.attributes = FALSE)
  expect_equal(unname(flowCore::colnames(res$ff)), unname(colnames(full)))
})

test_that("labelAllEventsInFile gives every event its nearest analysed event's cluster", {
  skip_if_not_installed("flowCore")
  skip_if_not_installed("FNN")
  path <- make_test_fcs(n_events = 6000, n_fluor = 4)
  markers <- c("FL1-A", "FL2-A", "FL3-A")
  full <- flowCore::exprs(flowCore::read.FCS(path, truncate_max_range = FALSE))

  # An analysed sample, prepared the way preprocessFlowData() does.
  set.seed(5)
  sampled <- transformData(full[sample(6000, 800), ], markers, transform = TRUE, cofactor = 150)
  ref <- scale(sampled)
  ref_clusters <- kmeans(ref, 3)$cluster

  out_csv <- tempfile(fileext = ".csv")
  res <- labelAllEventsInFile(path, markers, TRUE, 150, ref, ref_clusters, out_csv, chunk_size = 2500)
  expect_equal(res$n_events, 6000)
  expect_equal(sum(res$counts), 6000)

  labels <- utils::read.csv(out_csv)
  expect_equal(labels$event, 1:6000)
  all_scaled <- scale(transformData(full, markers, TRUE, 150),
                      center = attr(ref, "scaled:center"), scale = attr(ref, "scaled:scale"))
  expected <- ref_clusters[FNN::get.knnx(ref, all_scaled, k = 1)$nn.index[, 1]]
  expect_equal(labels$cluster, expected)
})

test_that("labelAllEventsInFile needs the scaling of the analysed sample", {
  skip_if_not_installed("flowCore")
  path <- make_test_fcs(n_events = 500, n_fluor = 3)
  expect_error(labelAllEventsInFile(path, c("FL1-A", "FL2-A"), TRUE, 150,
                                    matrix(rnorm(20), 10, dimnames = list(NULL, c("FL1-A", "FL2-A"))),
                                    rep(1, 10), tempfile()),
               "scaling")
})
