# R/utils/hd_loading.R
# ---------------------------------------------------------------------------
# Framework §2.4 — High-dimensional panel support: metadata-first inspection
# and memory-bounded (strided) event loading for large FCS files.
# Auto-sourced by global.R (list.files("R/utils")).
# ---------------------------------------------------------------------------

#' Read ONLY FCS metadata (parameters + keywords), not the full event matrix.
#' which.lines = 1 parses the full parameter block and all keywords while
#' reading just one event -- enough to present the channel list before a full
#' load (§2.4 [H1]).
#' @return a flowFrame with 1 event; use parameters(), colnames(), keyword().
readFCSmetadata <- function(datapath) {
  flowCore::read.FCS(datapath, which.lines = 1, transformation = FALSE)
}

#' Total events recorded in an FCS file, from the $TOT keyword (no full read).
#' Keywords are parsed from the header, so $TOT is the TRUE total even when the
#' frame was read with which.lines = 1.
#' @param x a datapath (character) or an already-read flowFrame.
fcsEventCount <- function(x) {
  meta <- if (methods::is(x, "flowFrame")) x else readFCSmetadata(x)
  tot  <- suppressWarnings(as.numeric(flowCore::keyword(meta, "$TOT")[[1]]))
  if (length(tot) == 0 || is.na(tot)) nrow(meta) else as.integer(tot)
}

#' Where and how an FCS file stores its event matrix, for readFCSEventBlock().
#' Supports list-mode files whose events are 32/64-bit floats (DATATYPE F/D),
#' or integers of one width (DATATYPE I with every $PnB 16 or 32); returns
#' NULL for anything else, and callers fall back to flowCore::read.FCS().
fcsDataLayout <- function(datapath) {
  kw <- flowCore::read.FCSheader(datapath)[[1]]
  names(kw) <- toupper(names(kw))
  n_par <- as.integer(kw[["$PAR"]])
  n_tot <- as.integer(kw[["$TOT"]])
  type  <- toupper(kw[["$DATATYPE"]])
  widths <- as.integer(kw[paste0("$P", seq_len(n_par), "B")])
  if (!identical(toupper(kw[["$MODE"]] %||% "L"), "L") || anyNA(widths) || length(unique(widths)) != 1) return(NULL)
  bytes <- switch(type, F = 4L, D = 8L, I = if (widths[1] %in% c(16L, 32L)) widths[1] %/% 8L else NA_integer_, NA_integer_)
  if (is.na(bytes)) return(NULL)

  # The HEADER (bytes 27-34) gives the data offset; files over 99,999,999
  # bytes put 0 there and the real value in the $BEGINDATA keyword.
  con <- file(datapath, "rb")
  header <- rawToChar(readBin(con, "raw", 58))
  close(con)
  begin <- as.numeric(trimws(substr(header, 27, 34)))
  if (is.na(begin) || begin == 0) begin <- as.numeric(kw[["$BEGINDATA"]])

  list(begin = begin, n_par = n_par, n_tot = n_tot, bytes = bytes,
       what = if (type == "I") "integer" else "double",
       endian = if (startsWith(gsub(" ", "", kw[["$BYTEORD"]]), "4,3,2,1") ||
                    startsWith(gsub(" ", "", kw[["$BYTEORD"]]), "2,1")) "big" else "little",
       signed = type != "I" || bytes == 4L,
       channels = as.character(kw[paste0("$P", seq_len(n_par), "N")]))
}

#' Read events start..end (1-based) straight from the FCS data segment.
#' read.FCS(which.lines = ...) seeks once per event, which took ~5 s per
#' 20,000 events; this reads one contiguous block (~1 s for 2,000,000).
#' @return numeric matrix, events x channels, raw (untransformed) values
readFCSEventBlock <- function(datapath, start, end, layout = fcsDataLayout(datapath)) {
  n <- end - start + 1L
  con <- file(datapath, "rb")
  on.exit(close(con))
  seek(con, layout$begin + (start - 1) * layout$n_par * layout$bytes)
  values <- readBin(con, layout$what, n = n * layout$n_par, size = layout$bytes,
                    signed = layout$signed, endian = layout$endian)
  if (layout$what == "integer" && !layout$signed) values <- as.numeric(values)
  m <- matrix(as.numeric(values), ncol = layout$n_par, byrow = TRUE)
  colnames(m) <- layout$channels
  m
}

#' Load an FCS file with a hard cap on events held in memory.
#' If the file has more than `max_events`, every step-th event is kept so
#' ~max_events evenly spaced events are loaded (§2.4 [H2]); otherwise the file
#' is read in full. Large files are read block by block with
#' readFCSEventBlock(), so memory stays at one block plus the kept events.
#' @return list(ff, n_total, n_loaded, subsampled, step)
readFCSchunked <- function(datapath, max_events = 500000, transformation = FALSE,
                           block_events = 1000000) {
  n_total <- fcsEventCount(datapath)
  if (is.na(n_total) || n_total <= max_events) {
    ff <- flowCore::read.FCS(datapath, transformation = transformation)
    return(list(ff = ff, n_total = n_total, n_loaded = nrow(ff),
                subsampled = FALSE, step = 1L))
  }
  step  <- as.integer(ceiling(n_total / max_events))
  lines <- seq(1L, n_total, by = step)
  layout <- if (isFALSE(transformation)) fcsDataLayout(datapath) else NULL
  if (is.null(layout)) {
    ff <- flowCore::read.FCS(datapath, which.lines = lines,
                             transformation = transformation)
  } else {
    meta <- readFCSmetadata(datapath)
    kept <- lapply(seq(1L, n_total, by = block_events), function(start) {
      end <- min(start + block_events - 1L, n_total)
      block <- readFCSEventBlock(datapath, start, end, layout)
      block[lines[lines >= start & lines <= end] - start + 1L, , drop = FALSE]
    })
    ff <- flowCore::flowFrame(do.call(rbind, kept), flowCore::parameters(meta),
                              flowCore::keyword(meta))
  }
  list(ff = ff, n_total = n_total, n_loaded = nrow(ff),
       subsampled = TRUE, step = step)
}
