# Bonsai tree clustering.
#
# Bonsai (de Groot et al., Nature Biotechnology 2026) reconstructs the
# maximum-likelihood tree with one leaf per cell, given each cell's feature
# values and their measurement error. The paper's figures show that tree in
# Bonsai-scout's equal-daylight layout, coloured by cell type.
#   Paper: https://www.nature.com/articles/s41587-026-03220-2
#   Code:  https://doi.org/10.5281/zenodo.20370956 (Python, CC-BY-NC-4.0)
#
# What CytoGateR does:
#   1. Picks a random sample of events (Bonsai's runtime grows faster than
#      linearly with the number of cells, so it cannot take a whole FCS file).
#   2. Gives Bonsai each sampled cell's scaled marker values, with a
#      per-marker measurement error estimated from nearest-neighbour
#      differences (estimateMarkerNoise()).
#   3. Runs python/cytogater_bonsai.py, which runs Bonsai, lays the tree out
#      with Bonsai-scout's own layout code and cuts it into clusters with
#      Bonsai's tree-based clustering.
#   4. Gives every other event the cluster of its nearest sampled cell.
#
# Setup (once per machine, see BONSAI_USER_SETUP_INSTRUCTIONS.md): a Python
# environment with the Bonsai repository's requirements.txt, and in ~/.Renviron
#   CYTOGATER_BONSAI_REPO   = folder containing bonsai/ and bonsai_scout/
#   CYTOGATER_BONSAI_PYTHON = python executable of that environment
# To run Bonsai inside WSL (Linux on Windows), which allows MPI on several
# cores and is not affected by Windows Smart App Control, also set
#   CYTOGATER_BONSAI_WSL_DISTRO = e.g. Ubuntu-24.04
# and give REPO and PYTHON as Linux paths inside that distribution.
#   CYTOGATER_BONSAI_CORES      = MPI processes (WSL/Linux only; default 1)
# Checked only when Bonsai is run, so the app starts without it.

# ---- Configuration ----
getBonsaiConfig <- function() {
  setting <- function(name) getOption(paste0("cytogater.", tolower(name)), Sys.getenv(paste0("CYTOGATER_", name), ""))
  list(
    repo       = setting("BONSAI_REPO"),
    python     = setting("BONSAI_PYTHON"),
    wsl_distro = setting("BONSAI_WSL_DISTRO"),
    cores      = max(1L, suppressWarnings(as.integer(setting("BONSAI_CORES"))), na.rm = TRUE)
  )
}

# "C:/Users/x" -> "/mnt/c/Users/x", the same folder as seen from WSL.
toWslPath <- function(path) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  sub("^([A-Za-z]):", "/mnt/\\L\\1", path, perl = TRUE)
}

# Runs a command inside the WSL distribution as root (a distribution
# installed with `wsl --install --no-launch` has no other user).
wslCommand <- function(distro, args) {
  c("-d", distro, "-u", "root", "--", args)
}

.bonsai_check_cache <- new.env()

# Returns NULL when Bonsai can run, otherwise a message saying what is missing.
# WSL checks start a Linux process, so a passing result is cached per session.
checkBonsaiConfig <- function(config = getBonsaiConfig()) {
  if (!nzchar(config$wsl_distro %||% "")) {
    if (!nzchar(config$repo) || !dir.exists(config$repo)) {
      return(paste0("CYTOGATER_BONSAI_REPO is not set or does not exist: '", config$repo, "'"))
    }
    if (!file.exists(file.path(config$repo, "bonsai", "bonsai_main.py"))) {
      return(paste0("No bonsai/bonsai_main.py in CYTOGATER_BONSAI_REPO: '", config$repo, "'"))
    }
    if (!nzchar(config$python) || !file.exists(config$python)) {
      return(paste0("CYTOGATER_BONSAI_PYTHON is not set or does not exist: '", config$python, "'"))
    }
    return(NULL)
  }

  key <- paste(config$wsl_distro, config$repo, config$python, sep = "|")
  if (isTRUE(.bonsai_check_cache[[key]])) return(NULL)
  if (!nzchar(Sys.which("wsl.exe"))) return("CYTOGATER_BONSAI_WSL_DISTRO is set but wsl.exe was not found")
  if (!nzchar(config$repo) || !nzchar(config$python)) {
    return("Set CYTOGATER_BONSAI_REPO and CYTOGATER_BONSAI_PYTHON to Linux paths inside the WSL distribution")
  }
  status <- suppressWarnings(system2(
    "wsl.exe",
    wslCommand(config$wsl_distro, c("test", "-x", shQuote(config$python), "-a",
                                    "-f", shQuote(paste0(config$repo, "/bonsai/bonsai_main.py")))),
    stdout = FALSE, stderr = FALSE))
  if (!identical(as.integer(status), 0L)) {
    return(paste0("In WSL distribution '", config$wsl_distro, "', '", config$python,
                  "' or '", config$repo, "/bonsai/bonsai_main.py' was not found"))
  }
  .bonsai_check_cache[[key]] <- TRUE
  NULL
}

bonsaiRunnerScript <- function() {
  candidates <- c(file.path("python", "cytogater_bonsai.py"),
                  file.path("..", "..", "python", "cytogater_bonsai.py"))
  found <- candidates[file.exists(candidates)]
  if (length(found) == 0) stop("python/cytogater_bonsai.py not found; run from the CytoGateR folder")
  normalizePath(found[1])
}

# ---- Error bar per marker ----
# Bonsai needs, for every cell and marker, the standard deviation of the
# measurement noise on that value (for scRNA-seq the paper gets it from
# Sanity). Flow cytometry reports no per-cell error, and technical noise
# cannot be separated from biological spread using the data alone. This uses
# the data's local resolution instead: per marker, the median absolute
# difference between each event and its nearest neighbour, converted to a
# standard deviation as if the difference were Gaussian noise
# (median |d| = qnorm(0.75) * sqrt(2) * sigma). Nearest neighbours are close
# by construction, so this is smaller than the spread within a population:
# Bonsai treats differences of about this size as noise and resolves
# structure above it.
# It is computed on a fixed sample of up to max_events events, so it is the
# same however many cells are later sent to Bonsai.
estimateMarkerNoise <- function(marker_data, max_events = 5000, seed = 1) {
  x <- as.matrix(marker_data)
  if (nrow(x) > max_events) {
    set.seed(seed)
    x <- x[sample(nrow(x), max_events), , drop = FALSE]
  }
  nn <- FNN::get.knn(x, k = 1)$nn.index[, 1]
  noise <- apply(abs(x - x[nn, , drop = FALSE]), 2, stats::median) / (stats::qnorm(0.75) * sqrt(2))
  # Bonsai divides by the error, so it must be strictly positive.
  pmax(noise, 1e-3)
}

# ---- Bonsai input files ----
# Bonsai's general-data input (README, "Running Bonsai on other data-types"):
# tab-separated, features as rows, objects (cells) as columns, no header.
writeBonsaiEventInput <- function(cells, noise, data_folder) {
  dir.create(data_folder, recursive = TRUE, showWarnings = FALSE)
  sds <- matrix(rep(noise, each = nrow(cells)), nrow = nrow(cells))
  utils::write.table(t(cells), file.path(data_folder, "features.txt"),
                     sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE)
  utils::write.table(t(sds), file.path(data_folder, "standard_deviations.txt"),
                     sep = "\t", quote = FALSE, row.names = FALSE, col.names = FALSE)
  writeLines(rownames(cells), file.path(data_folder, "cellID.txt"))
  # Marker names can contain characters Bonsai's Newick writer rejects.
  writeLines(gsub("[^A-Za-z0-9_.-]", "_", colnames(cells)), file.path(data_folder, "geneID.txt"))
  invisible(data_folder)
}

# ---- Runtime estimate ----
# Fitted to Bonsai runs on the 7-marker PBMC test file with CytoGateR's
# settings, one core each: 71 s for 250 cells, 166 s for 500, 488 s for 1000,
# 1554 s for 2000. Shown in the UI (and as a red notification) before a run.
estimateBonsaiSeconds <- function(n_cells, full_refinement = TRUE, backbone_cells = 0, cores = 1) {
  direct <- function(n, full) {
    t <- 10 + 0.0054 * n^1.65
    # Skipping the final reordering stage saved about a third (50 of 151 s at
    # 500 cells, in WSL).
    t <- if (full) t else 10 + 0.67 * (t - 10)
    # MPI, 1,000 cells: 496 s on 1 process, 353 s on 4 (1.4x); 8 was no faster.
    # Bonsai's adding of cells in backbone mode runs on one CPU regardless.
    speedup <- if (cores >= 4) 1.4 else if (cores >= 2) 1.2 else 1
    10 + (t - 10) / speedup
  }
  if (backbone_cells > 0 && backbone_cells < n_cells) {
    # Backbone: a fully refined tree on backbone_cells cells, then adding the
    # rest. Measured from a 500-cell tree (WSL, one core): 2,000 cells in
    # 437 s, 5,000 cells in ~30 min; the cost per added cell grows with the
    # final tree size (0.18 s at 2,000, 0.35 s at 5,000).
    return(round(direct(backbone_cells, TRUE) +
                   0.00075 * n_cells^0.723 * (n_cells - backbone_cells)))
  }
  round(direct(n_cells, full_refinement))
}

# Up to BONSAI_DIRECT_MAX cells, Bonsai builds the tree on all of them. Above
# that it builds a tree on BONSAI_BACKBONE_CELLS cells and adds the rest
# (backbone mode): 2,000 cells took 7.3 min this way against ~17 min directly.
BONSAI_DIRECT_MAX     <- 1000L
BONSAI_BACKBONE_CELLS <- 500L
bonsaiBackboneCells <- function(n_cells) {
  if (n_cells > BONSAI_DIRECT_MAX) BONSAI_BACKBONE_CELLS else 0L
}

# 95 -> "95 seconds", 4380 -> "1 h 13 min", 400000 -> "4.6 days"
formatDuration <- function(secs) {
  if (secs < 90) return(paste(round(secs), "seconds"))
  if (secs < 3600) return(paste(round(secs / 60), "minutes"))
  if (secs < 48 * 3600) {
    mins <- round(secs / 60)
    return(sprintf("%d h %02d min", as.integer(mins %/% 60), as.integer(mins %% 60)))
  }
  paste(round(secs / 86400, 1), "days")
}

# ---- Run Bonsai clustering ----
#' @param marker_data events x markers (the scaled matrix passed to runClustering())
#' @param n_clusters number of clusters to cut the Bonsai tree into
#' @param n_cells number of events Bonsai builds the tree from
#' @param config getBonsaiConfig() result; pass it in from the main Shiny
#'   session, since options() are not copied to future workers
#' @return list(cluster_ids, centers, method = "Bonsai", bonsai = tree data), or
#'   NULL with a warning on failure, like the other run*Clustering() functions.
#' @param full_refinement FALSE stops Bonsai after its SPR stage and skips the
#'   final next-to-nearest-neighbour reordering (~1/3 faster; clusters matched
#'   the fully refined tree's, see python/cytogater_bonsai.py)
#' @param backbone_cells when smaller than n_cells, Bonsai builds a full tree
#'   on this many cells and adds the rest (the paper's backbone mode); 0 = off
runBonsaiClustering <- function(marker_data, n_clusters = 8, n_cells = 500,
                                use_knn = 5, nnn_n_randommoves = 100,
                                full_refinement = FALSE, backbone_cells = 0,
                                config = getBonsaiConfig(),
                                seed = 1, work_dir = tempfile("bonsai_")) {
  tryCatch({
    problem <- checkBonsaiConfig(config)
    if (!is.null(problem)) stop(problem)
    use_wsl <- nzchar(config$wsl_distro %||% "")
    # MPI needs Linux: bonsai/mpi_wrapper.py switches it off on Windows.
    n_procs <- if (use_wsl) max(1L, as.integer(config$cores %||% 1L)) else 1L

    x <- as.matrix(marker_data)
    if (is.null(colnames(x))) colnames(x) <- paste0("Marker", seq_len(ncol(x)))
    n_cells <- min(as.integer(n_cells), nrow(x))
    if (n_cells < 3) stop("Bonsai needs at least 3 events")
    n_clusters <- max(1L, min(as.integer(n_clusters), n_cells))

    set.seed(seed)
    sample_index <- sort(sample(nrow(x), n_cells))
    cells <- x[sample_index, , drop = FALSE]
    rownames(cells) <- paste0("cell_", sample_index)

    noise <- estimateMarkerNoise(x, seed = seed)
    data_folder    <- file.path(work_dir, "data")
    results_folder <- file.path(work_dir, "results")
    writeBonsaiEventInput(cells, noise, data_folder)

    t0 <- Sys.time()
    log_file <- file.path(work_dir, "runner_log.txt")
    path_arg <- if (use_wsl) toWslPath else function(p) normalizePath(p, mustWork = FALSE)
    runner_args <- c(shQuote(path_arg(bonsaiRunnerScript())),
                     "--bonsai_repo", shQuote(if (use_wsl) config$repo else normalizePath(config$repo)),
                     "--data_folder", shQuote(path_arg(data_folder)),
                     "--results_folder", shQuote(path_arg(results_folder)),
                     "--n_clusters", n_clusters,
                     "--use_knn", use_knn,
                     "--nnn_n_randommoves", nnn_n_randommoves,
                     "--n_procs", n_procs,
                     "--stop_after_spr", as.integer(!isTRUE(full_refinement)),
                     "--backbone_cells", as.integer(backbone_cells))
    status <- if (use_wsl) {
      system2("wsl.exe", wslCommand(config$wsl_distro, c(shQuote(config$python), runner_args)),
              stdout = log_file, stderr = log_file)
    } else {
      system2(config$python, runner_args, stdout = log_file, stderr = log_file)
    }
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    out_dir <- file.path(results_folder, "cytogater")
    if (status != 0 || !file.exists(file.path(out_dir, "clusters.csv"))) {
      log_tail <- tail(readLines(log_file, warn = FALSE), 5)
      stop("Bonsai run failed (status ", status, "): ", paste(log_tail, collapse = " | "))
    }

    nodes <- utils::read.csv(file.path(out_dir, "nodes.csv"), stringsAsFactors = FALSE,
                             colClasses = c(node_id = "character", parent_id = "character"))
    sample_clusters <- utils::read.csv(file.path(out_dir, "clusters.csv"), stringsAsFactors = FALSE)
    sample_cluster <- sample_clusters$cluster[match(rownames(cells), sample_clusters$cell_id)]
    if (anyNA(sample_cluster)) stop("Bonsai did not assign every sampled cell to a cluster")

    # Every other event takes the cluster of its nearest sampled cell.
    nearest <- FNN::get.knnx(cells, x, k = 1)$nn.index[, 1]
    cluster_ids <- sample_cluster[nearest]
    cluster_ids[sample_index] <- sample_cluster
    # Number clusters 1..n by size, matching what identify_cell_populations() expects.
    sizes <- sort(table(cluster_ids), decreasing = TRUE)
    relabel <- stats::setNames(seq_along(sizes), names(sizes))
    cluster_ids <- unname(relabel[as.character(cluster_ids)])
    sample_cluster <- unname(relabel[as.character(sample_cluster)])

    centers <- t(sapply(seq_along(sizes), function(cl) {
      colMeans(x[cluster_ids == cl, , drop = FALSE])
    }))
    if (ncol(x) == 1) centers <- t(centers)
    colnames(centers) <- colnames(x)
    rownames(centers) <- paste("Cluster", seq_along(sizes))

    timing <- jsonlite::fromJSON(file.path(out_dir, "timing.json"))
    unlink(work_dir, recursive = TRUE)

    list(
      cluster_ids = cluster_ids,
      centers = centers,
      method = "Bonsai",
      bonsai = list(
        nodes = nodes,
        sample_index = sample_index,
        sample_cell_ids = rownames(cells),
        sample_cluster = sample_cluster,
        noise = noise,
        n_cells = n_cells,
        seconds = c(timing, total = elapsed)
      )
    )
  }, error = function(e) {
    warning("Bonsai clustering failed: ", conditionMessage(e))
    NULL
  })
}

# ---- Cluster every event in a large file ----
# The analysis runs on a sample of at most 500,000 events. This gives every
# event in the original FCS file (millions are fine) the cluster of its nearest
# analysed event. It reads the file in chunks, so memory stays at about one
# chunk, and applies the same marker selection, arcsinh transform and scaling
# as the analysed sample. QC and gating are not reapplied.
#' @param fcs_path path to the original FCS file
#' @param markers marker channel names used for clustering
#' @param transform,cofactor as used in preprocessing (transformData())
#' @param ref_scaled the analysed events, scaled (processedData()$scaled_data);
#'   its "scaled:center"/"scaled:scale" attributes are reused
#' @param ref_clusters cluster id for each row of ref_scaled
#' @param out_csv where to write one row per event: event (1-based), cluster
#' @param progress optional function(done, total) called after each chunk
#' @return list(n_events, counts = table of events per cluster, seconds)
labelAllEventsInFile <- function(fcs_path, markers, transform, cofactor,
                                 ref_scaled, ref_clusters, out_csv,
                                 chunk_size = 500000, progress = NULL) {
  t0 <- Sys.time()
  ref <- as.matrix(ref_scaled)[, markers, drop = FALSE]
  center <- attr(ref_scaled, "scaled:center")
  scale_by <- attr(ref_scaled, "scaled:scale")
  if (is.null(center) || is.null(scale_by)) {
    stop("The analysed data carries no scaling information; rerun the analysis with scaling on")
  }
  center <- center[markers]
  scale_by <- scale_by[markers]

  n_total <- fcsEventCount(fcs_path)
  layout <- fcsDataLayout(fcs_path)
  counts <- integer(0)
  if (file.exists(out_csv)) file.remove(out_csv)
  starts <- seq(1L, n_total, by = chunk_size)
  for (start in starts) {
    end <- min(start + chunk_size - 1L, n_total)
    ff <- if (!is.null(layout)) {
      readFCSEventBlock(fcs_path, start, end, layout)
    } else {
      flowCore::read.FCS(fcs_path, which.lines = start:end, transformation = FALSE,
                         truncate_max_range = FALSE)
    }
    x <- transformData(ff, markers, transform = transform, cofactor = cofactor)
    x <- sweep(sweep(x, 2, center, "-"), 2, scale_by, "/")
    nearest <- FNN::get.knnx(ref, x, k = 1)$nn.index[, 1]
    cl <- ref_clusters[nearest]
    data.table::fwrite(data.frame(event = start:end, cluster = cl), out_csv,
                       append = start > 1L, col.names = start == 1L)
    chunk_counts <- table(cl)
    counts[names(chunk_counts)] <- ifelse(is.na(counts[names(chunk_counts)]), 0L,
                                          counts[names(chunk_counts)]) + as.integer(chunk_counts)
    rm(ff, x, nearest, cl)
    if (!is.null(progress)) progress(end, n_total)
  }
  counts <- counts[order(as.integer(names(counts)))]
  list(n_events = n_total, counts = counts,
       seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

# ---- Plot the Bonsai tree ----
# Every sampled cell is a dot at its leaf position in Bonsai-scout's
# equal-daylight layout; edges are drawn in grey, as in the paper's figures.
#' @param bonsai the $bonsai element of a runBonsaiClustering() result
#' @param color_values one value per sampled cell (in bonsai$sample_cell_ids order)
#' @param color_label legend title
plotBonsaiTreePlotly <- function(bonsai, color_values, color_label = "Cluster",
                                 point_size = 6, font_size = 12) {
  nodes <- bonsai$nodes
  parent_row <- match(nodes$parent_id, nodes$node_id)
  has_parent <- !is.na(parent_row)
  # One trace for all edges: segments separated by NA breaks.
  edge_x <- as.vector(rbind(nodes$x[parent_row[has_parent]], nodes$x[has_parent], NA))
  edge_y <- as.vector(rbind(nodes$y[parent_row[has_parent]], nodes$y[has_parent], NA))

  leaf_row <- match(bonsai$sample_cell_ids, nodes$node_id)
  leaves <- data.frame(
    x = nodes$x[leaf_row],
    y = nodes$y[leaf_row],
    value = color_values,
    cell = bonsai$sample_cell_ids,
    stringsAsFactors = FALSE
  )
  discrete <- !is.numeric(color_values)
  if (discrete) leaves$value <- factor(leaves$value, levels = sort(unique(leaves$value)))

  hover <- if (discrete) {
    paste0(leaves$cell, "<br>", color_label, ": ", leaves$value)
  } else {
    paste0(leaves$cell, "<br>", color_label, ": ", signif(leaves$value, 3))
  }

  p <- plotly::plot_ly(x = edge_x, y = edge_y, type = "scattergl", mode = "lines",
                       line = list(color = "rgba(150,150,150,0.6)", width = 1),
                       hoverinfo = "skip", showlegend = FALSE)

  if (discrete) {
    palette <- grDevices::hcl.colors(max(3, nlevels(leaves$value)), "Dark 3")[seq_len(nlevels(leaves$value))]
    p <- p %>% plotly::add_trace(data = leaves, x = ~x, y = ~y, color = ~value, colors = palette,
                                 type = "scattergl", mode = "markers", text = hover, hoverinfo = "text",
                                 marker = list(size = point_size), inherit = FALSE)
  } else {
    p <- p %>% plotly::add_trace(data = leaves, x = ~x, y = ~y, type = "scattergl", mode = "markers",
                                 text = hover, hoverinfo = "text", inherit = FALSE,
                                 marker = list(size = point_size, color = ~value, colorscale = "Viridis",
                                               showscale = TRUE, colorbar = list(title = color_label)))
  }

  axis <- list(visible = FALSE, scaleanchor = "x", scaleratio = 1)
  p %>% plotly::layout(
    title = list(text = paste0("Bonsai tree (", bonsai$n_cells, " cells)"), font = list(size = font_size * 1.2)),
    xaxis = list(visible = FALSE),
    yaxis = axis,
    legend = list(title = list(text = color_label), font = list(size = font_size)),
    plot_bgcolor = "white", paper_bgcolor = "white"
  )
}
