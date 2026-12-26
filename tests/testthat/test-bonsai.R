# tests/testthat/test-bonsai.R
# Bonsai tree clustering (R/utils/bonsai_utils.R + python/cytogater_bonsai.py).
# The unit tests run anywhere; the end-to-end tests run Bonsai itself and are
# skipped when CYTOGATER_BONSAI_REPO / CYTOGATER_BONSAI_PYTHON are not set up.
#
# Run this file alone from the project root with:
#   testthat::test_file("tests/testthat/test-bonsai.R")
library(testthat)

.source_relative_to_root("R/utils/clustering.R")
.source_relative_to_root("R/utils/bonsai_utils.R")

skip_if_no_bonsai <- function() {
  problem <- checkBonsaiConfig()
  skip_if(!is.null(problem), paste("Bonsai not set up:", problem))
  skip_if_not_installed("FNN")
}

make_bonsai_blobs <- function(n_per_pop = 250, seed = 3) {
  means <- rbind(
    c(0, 0, 0, 5, 5, 5),
    c(5, 5, 0, 0, 0, 5),
    c(0, 5, 5, 5, 0, 0),
    c(5, 0, 5, 0, 5, 0)
  )
  set.seed(seed)
  truth <- rep(seq_len(nrow(means)), each = n_per_pop)
  data <- means[truth, ] + matrix(rnorm(length(truth) * ncol(means), sd = 0.3), ncol = ncol(means))
  colnames(data) <- paste0("CD", seq_len(ncol(means)), "-FITC")
  list(data = data, truth = truth)
}

ari <- function(a, b) {
  choose2 <- function(x) x * (x - 1) / 2
  counts <- table(a, b)
  sum_cells <- sum(choose2(counts))
  sum_a <- sum(choose2(rowSums(counts)))
  sum_b <- sum(choose2(colSums(counts)))
  expected <- sum_a * sum_b / choose2(length(a))
  (sum_cells - expected) / ((sum_a + sum_b) / 2 - expected)
}

# ---- Unit tests ----

test_that("estimateMarkerNoise is below the spread within a population", {
  skip_if_not_installed("FNN")
  set.seed(1)
  x <- rbind(matrix(rnorm(4000 * 3, 0, 0.2), ncol = 3), matrix(rnorm(4000 * 3, 10, 0.2), ncol = 3))
  noise <- estimateMarkerNoise(x)
  expect_length(noise, 3)
  # Local resolution: positive, and smaller than the within-population SD of 0.2.
  expect_true(all(noise > 0 & noise < 0.2))
})

test_that("estimateMarkerNoise scales with the data and uses a fixed sample", {
  skip_if_not_installed("FNN")
  set.seed(2)
  x <- matrix(rnorm(20000 * 4), ncol = 4)
  noise <- estimateMarkerNoise(x, max_events = 5000, seed = 1)
  expect_equal(estimateMarkerNoise(3 * x, max_events = 5000, seed = 1), 3 * noise)
  expect_equal(estimateMarkerNoise(x, max_events = 5000, seed = 1), noise)
})

test_that("estimateMarkerNoise is positive for a constant marker", {
  skip_if_not_installed("FNN")
  x <- cbind(rnorm(500), 1)
  expect_true(all(estimateMarkerNoise(x) > 0))
})

test_that("writeBonsaiEventInput writes markers as rows and cells as columns", {
  cells <- matrix(1:6, nrow = 3, dimnames = list(c("cell_1", "cell_5", "cell_9"), c("CD3 FITC", "CD4")))
  dir <- tempfile()
  writeBonsaiEventInput(cells, noise = c(0.1, 0.2), data_folder = dir)

  features <- as.matrix(read.table(file.path(dir, "features.txt"), sep = "\t"))
  sds <- as.matrix(read.table(file.path(dir, "standard_deviations.txt"), sep = "\t"))
  expect_equal(dim(features), c(2, 3))
  expect_equal(unname(features), unname(t(cells)))
  expect_equal(unname(sds[, 1]), c(0.1, 0.2))
  expect_equal(readLines(file.path(dir, "cellID.txt")), rownames(cells))
  # Spaces are not allowed in Bonsai's Newick output.
  expect_equal(readLines(file.path(dir, "geneID.txt")), c("CD3_FITC", "CD4"))
})

test_that("toWslPath maps Windows drive paths into /mnt", {
  skip_on_os(c("mac", "linux"))
  expect_equal(toWslPath("C:/Users/Abdo/data"), "/mnt/c/Users/Abdo/data")
  expect_equal(toWslPath("D:\\runs\\x.csv"), "/mnt/d/runs/x.csv")
})

test_that("checkBonsaiConfig names what is missing", {
  expect_match(checkBonsaiConfig(list(repo = "", python = "")), "CYTOGATER_BONSAI_REPO")
  expect_match(checkBonsaiConfig(list(repo = tempdir(), python = "")), "bonsai_main.py")
})

test_that("runBonsaiClustering fails with a warning when Bonsai is not set up", {
  expect_warning(res <- runBonsaiClustering(matrix(rnorm(300), ncol = 3),
                                            config = list(repo = "", python = "", wsl_distro = "", cores = 1)),
                 "Bonsai clustering failed")
  expect_null(res)
})

test_that("estimateBonsaiSeconds grows with the number of cells", {
  # Above BONSAI_DIRECT_MAX the tree is built in parts, which is faster again.
  expect_true(all(diff(estimateBonsaiSeconds(c(100, 500, 1000))) > 0))
  expect_true(all(diff(estimateBonsaiSeconds(c(5000, 20000, 100000), cpus = 16)) > 0))
  expect_lt(estimateBonsaiSeconds(50000, cpus = 32), estimateBonsaiSeconds(50000, cpus = 8))
})

test_that("estimateBonsaiSeconds is shorter with more MPI cores", {
  expect_lt(estimateBonsaiSeconds(1000, cores = 4), estimateBonsaiSeconds(1000, cores = 1))
})

test_that("a tree built in parts holds every sampled cell and the same clusters", {
  skip_if_no_bonsai()
  blobs <- make_bonsai_blobs()
  config <- getBonsaiConfig()
  config$cpus <- 4L
  # More than the 500-cell backbone, so the tree is divided.
  res <- runBonsaiClustering(blobs$data, n_clusters = 4, n_cells = 700, divide = TRUE, config = config)
  expect_false(is.null(res))
  leaves <- res$bonsai$nodes$node_id[res$bonsai$nodes$is_leaf == 1]
  expect_setequal(leaves, res$bonsai$sample_cell_ids)
  expect_equal(sum(res$bonsai$nodes$parent_id == "" | is.na(res$bonsai$nodes$parent_id)), 1)
  expect_gte(ari(res$cluster_ids, blobs$truth), 0.9)
})

test_that("the tree is cut between populations, not inside a big one", {
  skip_if_no_bonsai()
  # 60 cells of one population with a barely visible division (edges of 0.05), and
  # two populations of 6 cells far apart (edges of 2). Bonsai's default score
  # cuts the 60 in half and leaves the two small populations together.
  clump <- function(p, n) paste0("(", paste0(p, seq_len(n), ":1", collapse = ","), ")", p)
  dir <- tempfile("cut")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  writeLines(sprintf("((%s:0.05,%s:0.05)ab:2,(%s:2,%s:2)cd:2)root;",
                     clump("a", 30), clump("b", 30), clump("c", 6), clump("d", 6)),
             file.path(dir, "tree.nwk"))
  config <- getBonsaiConfig()
  use_wsl <- nzchar(config$wsl_distro)
  path_arg <- if (use_wsl) toWslPath else normalizePath
  script <- file.path(dir, "cut.py")
  writeLines(c(
    "import sys",
    "sys.path.insert(0, sys.argv[1])",
    "import cytogater_bonsai as cb",
    "cb.prepare_imports(sys.argv[2])",
    "ids = [p + str(i + 1) for p, n in (('a', 30), ('b', 30), ('c', 6), ('d', 6)) for i in range(n)]",
    "found = cb.cluster_tree(sys.argv[3], ids, 3)",
    "print('CUT ' + ' '.join(str(found[i]) for i in ids))"
  ), script)
  args <- shQuote(c(path_arg(script), path_arg(dirname(bonsaiRunnerScript())), config$repo, path_arg(dir)))
  out <- if (use_wsl) {
    system2("wsl.exe", wslCommand(config$wsl_distro, c(shQuote(config$python), args)), stdout = TRUE)
  } else {
    system2(config$python, args, stdout = TRUE)
  }
  found <- strsplit(sub("^CUT ", "", grep("^CUT ", out, value = TRUE)), " ")[[1]]
  expect_equal(ari(found, rep(c("ab", "c", "d"), c(60, 6, 6))), 1)
})

test_that("formatDuration gives readable run times", {
  expect_equal(formatDuration(45), "45 seconds")
  expect_equal(formatDuration(600), "10 minutes")
  expect_equal(formatDuration(4380), "1 h 13 min")
  expect_equal(formatDuration(7190), "2 h 00 min")
  expect_equal(formatDuration(400000), "4.6 days")
})

test_that("nearestRow finds the nearest reference event at few and many markers", {
  skip_if_not_installed("FNN")
  set.seed(5)
  for (d in c(5, 20)) {  # kd-tree below 13 markers, brute force above
    ref <- matrix(rnorm(2000 * d), ncol = d)
    x <- matrix(rnorm(300 * d), ncol = d)
    brute <- apply(x, 1, function(q) which.min(colSums((t(ref) - q)^2)))
    expect_equal(nearestRow(ref, x), brute)
  }
})

# ---- End to end (runs Bonsai) ----

test_that("Bonsai clusters known populations and every event gets a cluster", {
  skip_if_no_bonsai()
  blobs <- make_bonsai_blobs()
  res <- runClustering(blobs$data, "Bonsai", list(n_clusters = 4, n_cells = 120))
  expect_false(is.null(res))

  ids <- res$cluster_ids
  expect_length(ids, nrow(blobs$data))
  expect_false(anyNA(ids))
  expect_equal(sort(unique(ids)), seq_len(length(unique(ids))))
  expect_equal(nrow(res$centers), length(unique(ids)))
  expect_equal(colnames(res$centers), colnames(blobs$data))
  expect_gte(ari(ids, blobs$truth), 0.9)

  # The tree has one leaf per sampled cell, all laid out.
  b <- res$bonsai
  expect_equal(b$n_cells, 120)
  expect_length(b$sample_index, 120)
  expect_true(all(b$sample_cell_ids %in% b$nodes$node_id[b$nodes$is_leaf == 1]))
  expect_false(anyNA(b$nodes$x))
  expect_equal(ids[b$sample_index], b$sample_cluster)

  # Population identification and the tree plot work on the result.
  pops <- identify_cell_populations(res$centers, colnames(blobs$data))
  expect_equal(pops$Cluster, sort(unique(ids)))
  skip_if_not_installed("plotly")
  p <- plotBonsaiTreePlotly(b, paste("Cluster", b$sample_cluster))
  expect_s3_class(p, "plotly")
  p2 <- plotBonsaiTreePlotly(b, blobs$data[b$sample_index, 1], color_label = "CD1-FITC")
  expect_s3_class(p2, "plotly")
})
