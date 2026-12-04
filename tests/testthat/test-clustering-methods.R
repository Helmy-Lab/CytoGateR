# tests/testthat/test-clustering-methods.R
# L1 — result checks for the 4 clustering methods behind runClustering()
# (K-means, DBSCAN, FlowSOM, Phenograph).
#
# The run*Clustering() functions catch their own errors and return NULL with a
# warning, so "did not throw" says nothing about whether a method worked. These
# tests check the returned object, and whether known populations are recovered.
#
# Run this file alone from the project root with:
#   testthat::test_file("tests/testthat/test-clustering-methods.R")
library(testthat)

.source_relative_to_root("R/utils/clustering.R")

# Packages each method needs. A missing one skips that method's tests by name,
# so a skip here means the method was NOT tested.
METHOD_PACKAGES <- list(
  "K-means"    = character(0),
  "DBSCAN"     = "dbscan",
  "FlowSOM"    = c("FlowSOM", "flowCore"),
  "Phenograph" = c("Rphenograph", "igraph")
)
ALL_METHODS <- names(METHOD_PACKAGES)

# Parameters suited to the 4-population fixture below.
FIXTURE_PARAMS <- list(
  "K-means"    = list(num_clusters = 4),
  "DBSCAN"     = list(eps = 0.5, minPts = 5),
  "FlowSOM"    = list(xdim = 6, ydim = 6, n_metaclusters = 4, rlen = 10),
  "Phenograph" = list(k = 30)
)

skip_if_method_unavailable <- function(method) {
  for (pkg in METHOD_PACKAGES[[method]]) {
    skip_if_not_installed(pkg)
  }
  # runPhenographClustering() calls Rphenograph()/membership() unqualified,
  # so these have to be attached, as the app's async worker does.
  if (method == "Phenograph") {
    suppressPackageStartupMessages({
      library(igraph)
      library(Rphenograph)
    })
  }
}

# Runs a method, keeping any warning so a NULL result can report why it failed.
run_method <- function(data, method, params = list()) {
  warnings_seen <- character(0)
  result <- NULL
  invisible(capture.output(
    result <- withCallingHandlers(
      suppressMessages(runClustering(data, method, params)),
      warning = function(w) {
        warnings_seen <<- c(warnings_seen, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  ))
  list(result = result, warnings = warnings_seen)
}

# Well-separated Gaussian populations with known labels and named markers.
make_blobs <- function(n_per_pop = 500, seed = 42) {
  means <- rbind(
    c(0, 0, 0, 5, 5, 5),
    c(5, 5, 0, 0, 0, 5),
    c(0, 5, 5, 5, 0, 0),
    c(5, 0, 5, 0, 5, 0)
  )
  set.seed(seed)
  truth <- rep(seq_len(nrow(means)), each = n_per_pop)
  data <- means[truth, ] + matrix(rnorm(length(truth) * ncol(means), sd = 0.3),
                                  ncol = ncol(means))
  colnames(data) <- paste0("Marker", seq_len(ncol(means)))
  list(data = data, truth = truth)
}

# Adjusted Rand index: 1 = same partition as truth, ~0 = no better than chance.
adjusted_rand_index <- function(a, b) {
  choose2 <- function(x) x * (x - 1) / 2
  counts <- table(a, b)
  sum_cells <- sum(choose2(counts))
  sum_a <- sum(choose2(rowSums(counts)))
  sum_b <- sum(choose2(colSums(counts)))
  expected <- sum_a * sum_b / choose2(length(a))
  (sum_cells - expected) / ((sum_a + sum_b) / 2 - expected)
}

# The shape the rest of the app relies on (see clustering_module.R and
# identify_cell_populations()).
expect_valid_clustering <- function(run, data, method) {
  label <- paste0("method: ", method, "; warnings: ",
                  paste(run$warnings, collapse = " | "))
  res <- run$result
  expect_false(is.null(res), info = label)
  if (is.null(res)) return(invisible(NULL))

  ids <- as.vector(res$cluster_ids)
  expect_identical(res$method, method, info = label)
  expect_length(ids, nrow(data))
  expect_false(anyNA(ids), info = label)
  expect_true(all(ids >= 1 & ids == round(ids)), info = label)

  # identify_cell_populations() labels rows 1:nrow(centers), so ids must run
  # 1..n with no gaps for its table to line up with the cluster ids.
  expect_equal(sort(unique(ids)), seq_len(length(unique(ids))), info = label)

  expect_equal(nrow(res$centers), length(unique(ids)), info = label)
  expect_equal(colnames(res$centers), colnames(data), info = label)
  clusters <- sort(unique(ids))
  for (i in seq_along(clusters)) {
    expect_equal(unname(res$centers[i, ]),
                 unname(colMeans(as.matrix(data)[ids == clusters[i], , drop = FALSE])),
                 tolerance = 1e-6, info = paste(label, "; cluster", clusters[i]))
  }
}

# Degenerate input: returning NULL with a warning is fine (the module turns it
# into a notification), throwing is not, and anything returned must be valid.
expect_graceful <- function(data, method, params = list()) {
  run <- tryCatch(run_method(data, method, params), error = function(e) e)
  expect_false(inherits(run, "error"),
               info = paste("method:", method, "threw:",
                            if (inherits(run, "error")) conditionMessage(run)))
  if (inherits(run, "error")) return(invisible(NULL))
  if (is.null(run$result)) {
    expect_gt(length(run$warnings), 0)
  } else {
    expect_valid_clustering(run, data, method)
  }
}

# ---- All methods, known populations ----

for (method in ALL_METHODS) {
  local({
    method <- method

    test_that(paste(method, "returns a valid result"), {
      skip_if_method_unavailable(method)
      blobs <- make_blobs()
      run <- run_method(blobs$data, method, FIXTURE_PARAMS[[method]])
      expect_valid_clustering(run, blobs$data, method)
    })

    test_that(paste(method, "recovers known populations"), {
      skip_if_method_unavailable(method)
      blobs <- make_blobs()
      res <- run_method(blobs$data, method, FIXTURE_PARAMS[[method]])$result
      expect_false(is.null(res))
      expect_gte(adjusted_rand_index(res$cluster_ids, blobs$truth), 0.9)
    })

    test_that(paste(method, "is reproducible from the same seed"), {
      skip_if_method_unavailable(method)
      blobs <- make_blobs()
      set.seed(7); first  <- run_method(blobs$data, method, FIXTURE_PARAMS[[method]])$result
      set.seed(7); second <- run_method(blobs$data, method, FIXTURE_PARAMS[[method]])$result
      expect_false(is.null(first))
      expect_equal(as.vector(first$cluster_ids), as.vector(second$cluster_ids))
    })

    test_that(paste(method, "runs with default parameters via the dispatcher"), {
      skip_if_method_unavailable(method)
      blobs <- make_blobs()
      expect_valid_clustering(run_method(blobs$data, method), blobs$data, method)
    })

    test_that(paste(method, "accepts a data.frame"), {
      skip_if_method_unavailable(method)
      df <- as.data.frame(make_blobs()$data)
      run <- run_method(df, method, FIXTURE_PARAMS[[method]])
      expect_valid_clustering(run, df, method)
    })

    test_that(paste(method, "centers work with population identification"), {
      skip_if_method_unavailable(method)
      blobs <- make_blobs()
      res <- run_method(blobs$data, method, FIXTURE_PARAMS[[method]])$result
      expect_false(is.null(res))
      pops <- identify_cell_populations(res$centers, colnames(blobs$data))
      expect_equal(pops$Cluster, sort(unique(as.vector(res$cluster_ids))))
    })

    test_that(paste(method, "survives degenerate input"), {
      skip_if_method_unavailable(method)
      blobs <- make_blobs(n_per_pop = 100)
      params <- FIXTURE_PARAMS[[method]]

      # Too few events for the requested clusters / neighbours.
      expect_graceful(blobs$data[1:3, , drop = FALSE], method, params)
      # A single selected marker.
      expect_graceful(blobs$data[, 1, drop = FALSE], method, params)
      # A marker with no variance (scale() turns it into NaN).
      constant <- blobs$data
      constant[, 1] <- 1
      expect_graceful(constant, method, params)
    })
  })
}

# ---- Method-specific parameters ----

test_that("K-means returns exactly the requested number of clusters", {
  blobs <- make_blobs()
  for (k in c(2, 4, 8)) {
    res <- run_method(blobs$data, "K-means", list(num_clusters = k))$result
    expect_length(unique(res$cluster_ids), k)
  }
})

test_that("K-means with more clusters than events fails with a warning", {
  blobs <- make_blobs()
  run <- run_method(blobs$data[1:3, ], "K-means", list(num_clusters = 8))
  expect_null(run$result)
  expect_match(run$warnings, "K-means clustering failed")
})

test_that("DBSCAN gives noise points a label of their own, never 0", {
  skip_if_method_unavailable("DBSCAN")
  blobs <- make_blobs()
  outliers <- matrix(50 + seq_len(3 * ncol(blobs$data)) * 10,
                     nrow = 3, dimnames = list(NULL, colnames(blobs$data)))
  data <- rbind(blobs$data, outliers)
  res <- run_method(data, "DBSCAN", list(eps = 0.5, minPts = 5))$result
  expect_false(is.null(res))

  n <- nrow(data)
  expect_false(any(res$cluster_ids == 0))
  expect_length(unique(res$cluster_ids[(n - 2):n]), 1)
  expect_false(res$cluster_ids[n] %in% res$cluster_ids[seq_len(nrow(blobs$data))])
})

test_that("DBSCAN with everything as noise returns one cluster", {
  skip_if_method_unavailable("DBSCAN")
  blobs <- make_blobs(n_per_pop = 100)
  res <- run_method(blobs$data, "DBSCAN", list(eps = 0.001, minPts = 5))$result
  expect_false(is.null(res))
  expect_equal(unique(as.vector(res$cluster_ids)), 1)
})

test_that("FlowSOM returns exactly the requested number of metaclusters", {
  skip_if_method_unavailable("FlowSOM")
  blobs <- make_blobs()
  for (n in c(4, 8, 12)) {
    res <- run_method(blobs$data, "FlowSOM",
                      list(xdim = 6, ydim = 6, n_metaclusters = n, rlen = 10))$result
    expect_false(is.null(res))
    expect_length(unique(res$metaclusters), n)
  }
})

test_that("FlowSOM numbers clusters 1..n when some metaclusters are empty", {
  skip_if_method_unavailable("FlowSOM")
  # 12 metaclusters on 4 populations leaves some metaclusters without cells,
  # which used to give cell IDs like 1, 3, 7, 9, 10, 11.
  blobs <- make_blobs()
  set.seed(1)
  res <- run_method(blobs$data, "FlowSOM",
                    list(xdim = 6, ydim = 6, n_metaclusters = 12, rlen = 10))$result
  expect_false(is.null(res))

  ids <- as.vector(res$cluster_ids)
  expect_equal(sort(unique(ids)), seq_len(length(unique(ids))))
  expect_equal(unname(res$metaclusters[res$som_clusters]), ids)
  expect_equal(rownames(res$centers), paste("Cluster", sort(unique(ids))))

  # Population labels must attach to the cluster whose centre they describe.
  pops <- identify_cell_populations(res$centers, colnames(blobs$data))
  expect_equal(pops$Cluster, sort(unique(ids)))
})

test_that("FlowSOM honours the SOM grid size", {
  skip_if_method_unavailable("FlowSOM")
  blobs <- make_blobs()
  res <- run_method(blobs$data, "FlowSOM",
                    list(xdim = 3, ydim = 4, n_metaclusters = 4, rlen = 10))$result
  expect_false(is.null(res))
  expect_equal(nrow(res$som_object$map$codes), 12)
  expect_true(all(res$som_clusters %in% 1:12))
})

test_that("FlowSOM with more metaclusters than SOM nodes fails with a warning", {
  skip_if_method_unavailable("FlowSOM")
  blobs <- make_blobs()
  run <- run_method(blobs$data, "FlowSOM",
                    list(xdim = 2, ydim = 2, n_metaclusters = 12, rlen = 10))
  expect_null(run$result)
  expect_match(run$warnings, "FlowSOM clustering failed")
})

test_that("Phenograph k changes the result", {
  skip_if_method_unavailable("Phenograph")
  blobs <- make_blobs()
  set.seed(1); small_k <- run_method(blobs$data, "Phenograph", list(k = 5))$result
  set.seed(1); large_k <- run_method(blobs$data, "Phenograph", list(k = 100))$result
  expect_false(is.null(small_k))
  expect_false(is.null(large_k))
  expect_false(identical(as.vector(small_k$cluster_ids), as.vector(large_k$cluster_ids)))
})

test_that("Phenograph with k above the event count fails with a warning", {
  skip_if_method_unavailable("Phenograph")
  blobs <- make_blobs(n_per_pop = 5)
  run <- run_method(blobs$data, "Phenograph", list(k = 50))
  expect_null(run$result)
  expect_gt(length(run$warnings), 0)
})

# ---- Dispatcher ----

test_that("runClustering rejects an unknown method", {
  expect_error(runClustering(make_blobs()$data, "Not-a-method"),
               "Unsupported clustering method")
})

test_that("the dispatcher forwards parameters instead of using defaults", {
  blobs <- make_blobs()
  res <- run_method(blobs$data, "K-means", list(num_clusters = 3))$result
  expect_length(unique(res$cluster_ids), 3)  # default would be 8
})

# ---- Real data: the bundled PBMC file ----

for (method in ALL_METHODS) {
  local({
    method <- method

    test_that(paste(method, "runs on the bundled PBMC FCS file"), {
      skip_if_method_unavailable(method)
      skip_if_not_installed("flowCore")
      path <- test_path("test_PBMC_10k_v2.fcs")
      skip_if_not(file.exists(path), "test_PBMC_10k_v2.fcs not found")

      exprs_data <- flowCore::exprs(flowCore::read.FCS(path, truncate_max_range = FALSE))
      markers <- grep("^(CD|CCR)", colnames(exprs_data), value = TRUE)
      expect_gt(length(markers), 1)

      set.seed(1)
      keep <- sample(nrow(exprs_data), min(3000, nrow(exprs_data)))
      data <- scale(asinh(exprs_data[keep, markers, drop = FALSE] / 150))

      run <- run_method(data, method, FIXTURE_PARAMS[[method]])
      expect_valid_clustering(run, data, method)
    })
  })
}
