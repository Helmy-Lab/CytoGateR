# Clustering utility functions for Flow Cytometry Analysis

# Function to run K-means clustering
runKmeansClustering <- function(marker_data, num_clusters = 8) {
  set.seed(123)  # For reproducibility
  
  tryCatch({
    # Run K-means
    km <- kmeans(marker_data, centers = num_clusters, nstart = 10)
    cluster_ids <- km$cluster
    
    # Store cluster centers for intensity profiles
    centers <- km$centers
    colnames(centers) <- colnames(marker_data)
    
    # Create results object
    results <- list(
      cluster_ids = cluster_ids,
      centers = centers,
      method = "K-means"
    )
    
    return(results)
  }, error = function(e) {
    warning("K-means clustering failed: ", e$message)
    return(NULL)
  })
}

# ---- DBSCAN Clustering ----
runDbscanClustering <- function(marker_data, eps = 0.5, minPts = 5) {
  tryCatch({
    # Scale data for DBSCAN
    scaled_markers <- scale(marker_data)
    
    # Run DBSCAN
    dbscan_result <- dbscan::dbscan(scaled_markers, eps = eps, minPts = minPts)
    cluster_ids <- dbscan_result$cluster
    
    # Handle noise points (cluster 0)
    if (any(cluster_ids == 0)) {
      max_cluster <- max(cluster_ids)
      cluster_ids[cluster_ids == 0] <- max_cluster + 1
    }
    
    # Calculate cluster centers (mean of each cluster)
    unique_clusters <- sort(unique(cluster_ids))
    centers <- t(sapply(unique_clusters, function(cl) {
      colMeans(marker_data[cluster_ids == cl, , drop = FALSE])
    }))
    
    colnames(centers) <- colnames(marker_data)
    rownames(centers) <- paste("Cluster", unique_clusters)
    
    # Create results object
    results <- list(
      cluster_ids = cluster_ids,
      centers = centers,
      method = "DBSCAN"
    )
    
    return(results)
  }, error = function(e) {
    warning("DBSCAN clustering failed: ", e$message)
    return(NULL)
  })
}

# ---- FlowSOM Clustering ----
runFlowSomClustering <- function(marker_data, xdim = 6, ydim = 6, n_metaclusters = 12, rlen = 10) {
  tryCatch({
    # Create a flowFrame from the matrix with proper marker names
    marker_matrix <- as.matrix(marker_data)
    colnames(marker_matrix) <- colnames(marker_data)
    fcs_data <- flowCore::flowFrame(marker_matrix)
    
    # Set proper column names in the flowFrame parameters
    params <- flowCore::parameters(fcs_data)
    params$name <- colnames(marker_data)
    params$desc <- colnames(marker_data)
    flowCore::parameters(fcs_data) <- params
    
    # Use ReadInput to properly prepare the data for FlowSOM
    fsom_input <- FlowSOM::ReadInput(fcs_data, transform = FALSE, scale = FALSE)
    
    # Build the SOM with validated parameters
    fsom <- FlowSOM::BuildSOM(
      fsom_input, 
      colsToUse = NULL,  # Use all columns
      xdim = xdim,       # Validated x dimension
      ydim = ydim,       # Validated y dimension
      rlen = rlen,       # Training iterations
      silent = FALSE     # Show progress
    )
    
    # Get metaclusters
    # Computed directly via hierarchical clustering + cutree instead of
    # FlowSOM::MetaClustering()'s auto-selecting wrapper -- that wrapper
    # (a) auto-picks the "best" k up to `max` via its own stability
    # criterion and can silently return fewer groups than requested
    # (confirmed: returned 3 instead of 12), and (b) in this installed
    # FlowSOM version has no `min` parameter to pin the search down
    # (confirmed: "unused argument (min = 12)"). cutree(..., k = ) always
    # returns exactly k groups, independent of FlowSOM's internal API.
    som_dist    <- stats::dist(fsom$map$codes)
    som_hclust  <- stats::hclust(som_dist, method = "average")
    metacl      <- stats::cutree(som_hclust, k = n_metaclusters)


    # Get cluster IDs for each cell
    # First map to SOM clusters
    cell_som_clusters <- fsom$map$mapping[,1]

    # Renumber so metaclusters holding cells are 1..n and empty ones come
    # after. Some metaclusters can contain only empty SOM nodes, which left
    # gaps in the cell IDs (e.g. 1, 3, 7, ...). identify_cell_populations()
    # numbers its rows 1..nrow(centers), so gaps put population labels on
    # the wrong clusters.
    populated   <- sort(unique(metacl[cell_som_clusters]))
    label_order <- c(populated, setdiff(seq_len(n_metaclusters), populated))
    metacl      <- match(metacl, label_order)

    # Then map to metaclusters
    cell_metaclusters <- metacl[cell_som_clusters]
    
    # Calculate metacluster centers (mean of each cluster)
    unique_clusters <- sort(unique(cell_metaclusters))
    centers <- t(sapply(unique_clusters, function(cl) {
      colMeans(marker_data[cell_metaclusters == cl, , drop = FALSE])
    }))
    
    colnames(centers) <- colnames(marker_data)
    rownames(centers) <- paste("Cluster", unique_clusters)
    
    # Create results object
    results <- list(
      cluster_ids = cell_metaclusters,
      centers = centers,
      som_object = fsom,
      som_clusters = cell_som_clusters,
      metaclusters = metacl,
      method = "FlowSOM"
    )
    
    return(results)
  }, error = function(e) {
    warning("FlowSOM clustering failed: ", e$message)
    return(NULL)
  })
}

# ---- Phenograph Clustering ----
runPhenographClustering <- function(marker_data, k = 30) {
  tryCatch({
    # Run Phenograph
    pheno_result <- Rphenograph(as.matrix(marker_data), k = k)
    
    # Get cluster IDs
    cluster_ids <- as.numeric(membership(pheno_result[[2]]))
    
    # Calculate cluster centers (mean of each cluster)
    unique_clusters <- sort(unique(cluster_ids))
    centers <- t(sapply(unique_clusters, function(cl) {
      colMeans(marker_data[cluster_ids == cl, , drop = FALSE])
    }))
    
    colnames(centers) <- colnames(marker_data)
    rownames(centers) <- paste("Cluster", unique_clusters)
    
    # Create results object
    results <- list(
      cluster_ids = cluster_ids,
      centers = centers,
      pheno_object = pheno_result,
      method = "Phenograph"
    )
    
    return(results)
  }, error = function(e) {
    warning("Phenograph clustering failed: ", e$message)
    return(NULL)
  })
}

# ---- Unified Dispatcher ----
`%||%` <- function(a, b) if (!is.null(a)) a else b

runClustering <- function(marker_data, method, params = list()) {
  # Same data and settings give the same clusters on every run (FlowSOM's
  # SOM and Phenograph's neighbour search start from random draws).
  set.seed(params$seed %||% 123)
  switch(method,
         "K-means" = runKmeansClustering(marker_data, params$num_clusters %||% 8),
         "DBSCAN"  = runDbscanClustering(marker_data, params$eps %||% 0.5, params$minPts %||% 5),
         "FlowSOM" = runFlowSomClustering(marker_data,
                                          xdim = params$xdim %||% 6,
                                          ydim = params$ydim %||% 6,
                                          n_metaclusters = params$n_metaclusters %||% 12,
                                          rlen = params$rlen %||% 10),
         "Phenograph" = runPhenographClustering(marker_data, params$k %||% 30),
         # Defined in R/utils/bonsai_utils.R
         "Bonsai" = runBonsaiClustering(marker_data,
                                        n_clusters = params$n_clusters %||% 8,
                                        n_cells = params$n_cells %||% 500,
                                        full_refinement = isTRUE(params$full_refinement),
                                        config = params$bonsai_config %||% getBonsaiConfig()),
         stop("Unsupported clustering method"))
}

# ---- Cell Type Identification ----

# Marker means and SDs of every live event (before the 04 gate), for
# identify_cell_populations(reference = ). Without it, a cluster counts as
# positive or negative only relative to the other clusters, so after a CD3+
# gate the dimmer half of the CD3+ clusters would count as "CD3 low".
#' @param transformed events x markers before gating (transformed, not scaled)
populationReference <- function(transformed) {
  transformed <- as.matrix(transformed)
  list(mean = colMeans(transformed, na.rm = TRUE),
       sd   = apply(transformed, 2, stats::sd, na.rm = TRUE))
}

# Puts a populationReference() on the scale of a scale()d matrix, so it is in
# the units of the cluster centres computed from that matrix.
scaleReference <- function(reference, scaled) {
  if (is.null(reference)) return(NULL)
  center <- attr(scaled, "scaled:center")
  scale_by <- attr(scaled, "scaled:scale")
  if (is.null(center) || is.null(scale_by)) return(reference)
  m <- names(center)
  list(mean = (reference$mean[m] - center) / scale_by,
       sd   = reference$sd[m] / scale_by)
}

# The marker a channel label names, e.g. "CD3 FITC FITC-A" -> "CD3",
# "FL11-A - MHC II AF647" -> "MHCII", "CD45RA-PE-Cy7" -> "CD45RA". Labels that
# name no marker used by the templates, or more than one, come back unmapped
# (upper case), so they match no template.
canonicalMarker <- function(label) {
  patterns <- c(CD3 = "CD3", CD4 = "CD4", CD8 = "CD8A?", CD14 = "CD14", CD19 = "CD19",
                CD45RA = "CD45RA", CCR7 = "CCR7", CXCR3 = "CXCR3", CXCR5 = "CXCR5",
                BCL6 = "BCL[- ]?6", FOXP3 = "FOXP3", KI67 = "KI[- ]?67",
                MHCII = "MHC[- ]?(CLASS[- ]?)?II", LIVEDEAD = "LIVE.?DEAD|L/?D|VIABILITY")
  label <- toupper(trimws(label))
  hit <- vapply(patterns, function(p)
    grepl(paste0("(^|[^A-Z0-9])(", p, ")([^A-Z0-9]|$)"), label), logical(1))
  if (sum(hit) == 1) names(patterns)[hit] else label
}

# The file's own marker description ($PnS) for each channel, "" where the file
# has none (always for CSV/TSV data).
markerDescriptions <- function(flow_data, channels) {
  if (!methods::is(flow_data, "flowFrame")) return(rep("", length(channels)))
  p <- flowCore::pData(flowCore::parameters(flow_data))
  desc <- as.character(p$desc)[match(channels, p$name)]
  ifelse(is.na(desc), "", desc)
}

# Classical MDS on Euclidean distances. It gives the same coordinates as PCA
# without scaling (up to sign), so no distance matrix is needed:
# cmdscale(dist(x)) took almost 2 minutes and n^2 memory at 5,000 events.
classicalMDS <- function(x) {
  scores <- stats::prcomp(as.matrix(x), center = TRUE, scale. = FALSE)$x
  if (ncol(scores) < 2) scores <- cbind(scores, 0)
  unname(scores[, 1:2, drop = FALSE])
}

# How well a 2-D embedding keeps the distances between events: mean squared
# error and correlation of the distances (each scaled to a maximum of 1). Uses
# at most max_points evenly spaced events: it runs in the main Shiny process, and
# all pairs of 50,000 events would need more memory than the server has.
embeddingDistanceMetrics <- function(data, embedding, max_points = 2000) {
  data <- as.matrix(data)
  embedding <- as.matrix(embedding)
  if (nrow(data) > max_points) {
    keep <- round(seq(1, nrow(data), length.out = max_points))
    data <- data[keep, , drop = FALSE]
    embedding <- embedding[keep, , drop = FALSE]
  }
  a <- as.vector(stats::dist(scale(data)))
  b <- as.vector(stats::dist(embedding))
  a <- a / max(a)
  b <- b / max(b)
  list(error = mean((a - b)^2), correlation = stats::cor(a, b))
}

#' @param reference NULL to score each marker relative to the clusters (mean
#'   and SD of the cluster centres), or list(mean, sd) named by marker, in the
#'   units of cluster_centers (populationReference() + scaleReference()), to
#'   score it relative to that population.
#' @param descriptions what each entry of marker_names measures, from the file
#'   (markerDescriptions()); NULL or empty entries fall back to marker_names.
identify_cell_populations <- function(cluster_centers, marker_names,
                                      high_threshold = 0.5,
                                      low_threshold = -0.4,
                                      min_confidence = 0.3,
                                      reference = NULL, descriptions = NULL) {

  # Create results dataframe
  results <- data.frame(
    Cluster = 1:nrow(cluster_centers),
    Population = rep("Unknown", nrow(cluster_centers)),
    Confidence = rep(0, nrow(cluster_centers)),
    MatchDetails = rep("", nrow(cluster_centers)),
    stringsAsFactors = FALSE
  )

  # Define cell population templates based on this panel
  cell_population_templates <- list(
    "Total T cells" = list(
      high = c("CD3"),
      medium = c(),
      low = c("MHCII")
    ),
    "CD4+ T cells" = list(
      high = c("CD3", "CD4"),
      medium = c(),
      low = c()
    ),
    "CD8+ T cells" = list(
      high = c("CD3"),
      medium = c(),
      low = c("CD4")
    ),
    "T helper 1 (TH1)" = list(
      high = c("CD3", "CD4", "CXCR3"),
      medium = c(),
      low = c("FOXP3")
    ),
    "T regulatory (Treg)" = list(
      high = c("CD3", "CD4", "FOXP3"),
      medium = c(),
      low = c("CXCR3")
    ),
    "T follicular helper (TFH)" = list(
      high = c("CD3", "CD4", "CXCR5", "BCL6"),
      medium = c(),
      low = c()
    ),
    "B cells" = list(
      high = c("MHCII"),
      medium = c(),
      low = c("CD3")
    ),

    # -- PBMC memory/lineage panel additions (CD3/CD4/CD8/CD19/CD14/CD45RA/CCR7) --
    # B cells and monocytes called directly off their defining markers,
    # since this panel has them (the original template above proxies B
    # cells off MHCII because its panel lacks CD19).
    "B cells (CD19+)" = list(
      high = c("CD19"),
      medium = c(),
      low = c("CD3", "CD14")
    ),
    "Monocytes" = list(
      high = c("CD14"),
      medium = c(),
      low = c("CD3", "CD19")
    ),

    # CD4+ T cell memory/naive subsets (Sallusto scheme: CD45RA x CCR7)
    "Naive CD4+ T cells" = list(
      high = c("CD3", "CD4", "CD45RA", "CCR7"),
      medium = c(),
      low = c()
    ),
    "Central Memory CD4+ T cells" = list(
      high = c("CD3", "CD4", "CCR7"),
      medium = c(),
      low = c("CD45RA")
    ),
    "Effector Memory CD4+ T cells" = list(
      high = c("CD3", "CD4"),
      medium = c(),
      low = c("CD45RA", "CCR7")
    ),
    "TEMRA CD4+ T cells" = list(
      high = c("CD3", "CD4", "CD45RA"),
      medium = c(),
      low = c("CCR7")
    ),

    # CD8+ T cell memory/naive subsets (same scheme, called off the real
    # CD8 marker this panel has -- more specific than the existing
    # "CD8+ T cells" template above, which proxies off low CD4 for a
    # panel that lacks CD8 entirely)
    "Naive CD8+ T cells" = list(
      high = c("CD3", "CD8", "CD45RA", "CCR7"),
      medium = c(),
      low = c()
    ),
    "Central Memory CD8+ T cells" = list(
      high = c("CD3", "CD8", "CCR7"),
      medium = c(),
      low = c("CD45RA")
    ),
    "Effector Memory CD8+ T cells" = list(
      high = c("CD3", "CD8"),
      medium = c(),
      low = c("CD45RA", "CCR7")
    ),
    "TEMRA CD8+ T cells" = list(
      high = c("CD3", "CD8", "CD45RA"),
      medium = c(),
      low = c("CCR7")
    )
  )

  # Which marker each channel measures: the file's description when it has one,
  # else the channel name. Channel numbers are never used: FL5-A is CD3 in one
  # panel and something else in the next.
  labels <- as.character(marker_names)
  if (!is.null(descriptions)) {
    described <- !is.na(descriptions) & nzchar(trimws(descriptions))
    labels[described] <- as.character(descriptions)[described]
  }
  mapped_markers <- vapply(labels, canonicalMarker, character(1), USE.NAMES = FALSE)

  # z-scores of each marker: against the reference population when given,
  # else across the clusters
  cluster_centers <- as.matrix(cluster_centers)
  z_scores <- sapply(seq_len(ncol(cluster_centers)), function(j) {
    x <- cluster_centers[, j]
    m <- colnames(cluster_centers)[j]
    if (!is.null(reference) && !is.null(m) && m %in% names(reference$mean) &&
        is.finite(reference$sd[[m]])) {
      if (reference$sd[[m]] == 0) return(rep(0, length(x)))
      return((x - reference$mean[[m]]) / reference$sd[[m]])
    }
    s <- sd(x, na.rm = TRUE)
    if (is.na(s) || s == 0) rep(0, length(x)) else (x - mean(x, na.rm = TRUE)) / s
  })
  z_scores <- matrix(z_scores, nrow = nrow(cluster_centers))

  # Add column names back to z-scores matrix
  colnames(z_scores) <- colnames(cluster_centers)

  # For each cluster, compare expression profile to templates
  for (i in 1:nrow(cluster_centers)) {
    best_match <- "Unknown"
    best_score <- 0
    best_weight <- 0  # track specificity so more-specific templates win ties
    best_details <- ""

    # Compare with each reference profile
    for (pop_name in names(cell_population_templates)) {
      template <- cell_population_templates[[pop_name]]
      # A population is defined by its positive markers: if the panel lacks
      # one, the template cannot be checked (otherwise "Monocytes" would match
      # any CD3-CD19- cluster in a panel without CD14).
      if (!all(template$high %in% mapped_markers)) next
      score <- 0
      total_weight <- 0
      match_details <- c()

      # Check for high-expression markers. Every one must be positive: a
      # CD3-negative cluster is not a T cell however well its negative markers
      # fit (the low and medium markers only grade the confidence).
      all_high <- TRUE
      for (marker in template$high) {
        idx <- which(mapped_markers == marker)
        if (length(idx)) {
          z <- z_scores[i, idx[1]]
          total_weight <- total_weight + 1
          if (!is.na(z) && z > high_threshold) {
            score <- score + 1
            match_details <- c(match_details, paste0(marker_names[idx[1]], "(+)"))
          } else {
            all_high <- FALSE
          }
        }
      }
      if (!all_high) next

      # Check for medium-expression markers
      for (marker in template$medium) {
        idx <- which(mapped_markers == marker)
        if (length(idx)) {
          z <- z_scores[i, idx[1]]
          total_weight <- total_weight + 0.7
          if (!is.na(z) && z > -0.2 && z < 0.7) {
            score <- score + 0.7
            match_details <- c(match_details, paste0(marker_names[idx[1]], "(~)"))
          }
        } else {
          total_weight <- total_weight + 0.7  # not measured: counts against
        }
      }

      # Check for low-expression markers
      for (marker in template$low) {
        idx <- which(mapped_markers == marker)
        if (length(idx)) {
          z <- z_scores[i, idx[1]]
          total_weight <- total_weight + 0.5
          if (!is.na(z) && z < low_threshold) {
            score <- score + 0.5
            match_details <- c(match_details, paste0(marker_names[idx[1]], "(-)"))
          }
        } else {
          # Not measured: counts against the template, so e.g. "Effector Memory
          # CD8+" (CD45RA- CCR7-) does not beat "CD8+ T cells" in a panel
          # without CD45RA and CCR7.
          total_weight <- total_weight + 0.5
        }
      }

      # Calculate weighted confidence score
      if (total_weight > 0) {
        confidence <- score / total_weight
        # Prefer higher confidence; break ties in favour of more-specific
        # templates (higher total_weight) so e.g. "Naive CD4+ T cells"
        # (weight 4) beats the generic "CD4+ T cells" (weight 2) when both
        # score 100%.
        is_better <- confidence > min_confidence &&
          (confidence > best_score ||
             (isTRUE(all.equal(confidence, best_score)) && total_weight > best_weight))
        if (is_better) {
          best_score  <- confidence
          best_weight <- total_weight
          best_match  <- pop_name
          best_details <- paste(match_details, collapse = ", ")
        }
      }
    }

    # Assign the best matching population
    results$Population[i] <- best_match
    results$Confidence[i] <- round(best_score * 100, 1)
    results$MatchDetails[i] <- best_details
  }

  return(results)
}