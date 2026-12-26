# CytoGateR — Project Memory for Posit Assistant

## Project Overview

**Repository:** AbdoDawod6/CytoGateR @ branch `AbdoD`  
**Type:** Shiny app for flow cytometry clustering & gating analysis  
**Language:** R (Shiny framework)  
**Status:** In active development (honours thesis submission in progress)

## Core Architecture

### Key Modules (in `R/modules/`)
- `raw_data_module.R` — data loading, preprocessing, visualization (3000+ lines)
- `clustering_module.R` — 5 clustering methods (K-means, DBSCAN, FlowSOM, Phenograph, Bonsai) with async execution
- `batch_analysis_module.R` — batch processing (marked for restructuring §4)
- `gating_module.R` — interactive gating / population identification
- Other helpers: settings, normalization, qc, advanced gating

### Async Pattern (Framework 2.1)
All heavy computation (clustering, dimensionality reduction, Bonsai tree) uses `future_promise()`:
- Captures all inputs as locals before entering worker
- Session-closed guard prevents writing to dead reactives
- Error handler catches subprocess failures
- Pattern is consistent across all async operations

### Data Pipeline
1. Load FCS file → parse metadata, extract events × markers matrix
2. QC filtering (optional)
3. Data normalization (arcsinh, log, none)
4. Marker scaling (z-score or custom thresholds)
5. **Clustering** (user chooses method + parameters)
6. **Optional: Population identification** (heuristic-based on marker thresholds)
7. **Optional: Dimensionality reduction** (t-SNE, UMAP, PCA, MDS)
8. **Visualization & export**

## Recent Work: Bonsai Integration

### Current design (2026-11-06, replaces the 2026-09-23 cluster-centroid tree)

"Bonsai" is a clustering method in `runClustering()`, run per cell as in the paper:
1. Random sample of events (`n_cells`, default 500; no upper limit since 2026-11-25, Dr. Helmy's
   request; a red notification shows the estimated run time). Above 1,000 cells the tree is
   built in parts on all CPUs and joined (`python/bonsai_parallel.py`, 2026-12-23, our own
   approximation, Bonsai unmodified). Fits as well as full Bonsai but clusters agree only partly
   (ARI 0.62 at 4 clusters, 0.77 at 8, 1,000 cells).
2. Bonsai input: scaled marker values per cell; error bar per marker = local resolution from
   nearest-neighbour differences (`estimateMarkerNoise()`, fixed 5,000-event sample).
3. `python/cytogater_bonsai.py` runs `bonsai/bonsai_main.py`, lays the tree out with
   Bonsai-scout's equal-angle/equal-daylight code, and cuts it into `n_clusters` with
   Bonsai's `get_min_pdists_clustering_from_nwk_str(footfall=True)`. The default score split big
   populations on large trees (2026-12-25, measurements in `docs/bonsai.md`). Raising the noise
   estimate was tried and rejected: it damaged the tree.
4. Other events take the cluster of their nearest sampled cell (FNN).
The result has the usual `cluster_ids`/`centers`/`method` plus `$bonsai` (tree nodes + layout,
sampled cells). The "Bonsai Tree" tab plots it with `plotBonsaiTreePlotly()`.

The old centroid tree (SEM error bars on 8-30 cluster centres, `ape` fan plot, "Build Cluster
Tree" button, `cluster_tree()` reactive) was removed: it is not what the paper does.

**Setup:** see `BONSAI_USER_SETUP_INSTRUCTIONS.md`. On this machine Bonsai runs in WSL
(Ubuntu-24.04, `/opt/bonsai`, `/opt/bonsai-env`) because Windows Smart App Control blocks the
Windows Python build (since ~2026-11-20). `CYTOGATER_BONSAI_WSL_DISTRO` switches
`runBonsaiClustering()` to call `wsl.exe -u root`. Tested with Bonsai v1.0.0 (commit 08a2f2f).

**Speed:** default stops Bonsai after its SPR stage (clusters matched the full tree's, ARI
0.96-1.00); "Full refinement" checkbox runs everything. MPI (`CYTOGATER_BONSAI_CORES`) = 4: 1.4x at
1,000 cells, 8 no faster, `CYTOGATER_BONSAI_CPUS` (default all) applies above 1,000. Tried and rejected:
k-means pre-merging (changed clusters), `--growth_before_cleanup 3` (no gain).
`estimateBonsaiSeconds(cores=)` drives the UI estimate; the setup doc has measured times and
the comparison with the paper (CytoGateR 2-5x faster than the paper's formula at 500-10,000 cells).

**Large files:** analysis still samples <= 500k events. "Cluster all N events" in the Bonsai
Tree tab runs `labelAllEventsInFile()`: reads the FCS in 500k-event blocks with
`readFCSEventBlock()` (direct readBin; `read.FCS(which.lines=)` seeks per event and is ~1000x
slower), same transform + the sample's scaling, nearest analysed event's cluster, CSV out.
2M events: 7.7 s, 444 MB. `readFCSchunked()` uses the same block reader for its stride sample.

**Open decisions for Dr. Helmy:** CC-BY-NC-4.0 dependency; Bonsai now makes 5 methods, but
`settings_module.R` line 24 still says 4 (that line is on the never-modify list).

**Docs:** `docs/bonsai.md` (user guide page, open decisions) and `BONSAI_USER_SETUP_INSTRUCTIONS.md`
(setup, timings). The nine old centroid-design files (START_HERE.md, BONSAI_SPEC_REVIEW_FOR_DR_HELMY.md,
IMPLEMENTATION_SUMMARY.md, ...) were deleted on 2026-12-16; they are in git history before that date.

## Code Organization Notes

### Packages
- `dependencies.R` is the one list of R packages (CRAN / Bioconductor / GitHub / test).
  `install_packages.R` installs it, `global.R` stops with the missing names, and
  `test-dependencies.R` fails if the code and the list disagree. Add new packages there.
- Cloud VM (AWS EC2, UofS account, 2026-12-17): `deploy/aws/setup_vm.sh` sets up Ubuntu 24.04
  x86_64 (r2u binaries, systemd service on 127.0.0.1:3838, SSH tunnel); guide `docs/aws-vm.md`.
  `CYTOGATER_WORKERS` sets the future worker count; Bonsai uses MPI on native Linux too.
- `manifest.json` (rsconnect, R 4.4.3) is out of date; regenerate with
  `rsconnect::writeManifest()` before deploying to Posit Connect.

### R/utils/ (Auto-sourced by global.R)
- `clustering.R` — runClustering dispatch, utility fns
- `bonsai_utils.R` — Bonsai clustering (`runBonsaiClustering()`) and tree plot
- Others: gating helpers, plotting, preprocessing, QC, etc.

### Key Reactives (raw_data_module)
- `processedData()` — cleaned, scaled matrix (events × markers)
- `clustering_results$clustering_results()` — list(cluster_ids, centers, method)
- `clustering_results$populations()` — identified populations (heuristic)
- `clustering_results$clustering_results()$bonsai` — Bonsai tree layout + sampled cells (Bonsai method only)
- `mergeHistory()` — user-modified cluster assignments + population mapping

## Known Technical Debt

1. **Batch module duplication** — `batch_analysis_module.R` duplicates UI/logic from clustering_module, marked for deletion in §4 restructure
2. **License clarity** — CytoGateR's own license not yet pinned (CC-BY, CC-BY-SA, MIT, etc.)
3. **renv.lock** — currently only tracks `renv` itself, not live dependencies
4. **Docker packaging** — done 2026-12-23: `Dockerfile` (r2u base; `test` target runs the suite), `deploy/docker/run.sh`. Images are in ECR (`cytogater`, semver tags, first 0.1.0): `deploy/docker/push_ecr.sh VERSION`, then `deploy/aws/cytogater.sh update VERSION`. Steps: `docs/release-runbook.md`. An ALB (`cytogater`, <https://cytogater.servicehosting.ca>, open to the internet, public data only) forwards to port 3838. Bonsai venv is in the image, its code is mounted at `/opt/bonsai`; Bonsai needs `/opt/data` writable

## Data Formats

### Input
- FCS 3.0 files (parsed by flowCore)
- Supports 5–50k markers per event (practical range: 5–40 for typical cytometry)
- 50k–1M events per file

### Output
- Bonsai tree (plotly, Bonsai-scout layout) and per-event cluster CSV for whole files
- CSV/XLSX exports of cluster assignments, population calls, statistics

## Reviewer Comments (from manuscript)

**Comment 2:** "Missing modern unsupervised approaches"  
→ Bonsai tree reconstruction may address this as a new "tree visualization" capability (separate framing from clustering methods)

## Important Constraints

1. **Async execution:** All heavy work must run in `future_promise()` to prevent server disconnection (90s timeout)
2. **Session closure guard:** Every async handler must check `isSessionClosedGuard(session_closed)` before writing to reactives
3. **Bonsai runs on a sample of events:** run time is superlinear in cells. `n_cells` is uncapped (limited only by the analysed events) but the UI warns with the estimated run time; built in parts above 1000.

## Testing Approach

0. **Suite** — `tests/testthat/helper-app.R` loads the whole app (global.R) once with
   sequential futures; `test-module-wiring.R` drives every tab's server with testServer and
   `run_promises()` (see docs/testing.md). Keep every test file runnable alone.
1. **Unit tests** — standalone R, not Shiny (test-clustering-methods.R, test-population-labels.R, ...)
2. **Integration tests** — full Shiny flow with toy FCS data
3. **Edge cases** — <3 clusters, missing config, session closure, subprocess failure

## Contact & Approvals

- **Dr. Helmy** — open decisions listed in docs/bonsai.md (licence, Python dependency, method count)
- **Bonsai Authors** — pinned commit b16ef6f0a164610327022c7d0b92de82b3596aad; no changes to their code
- **Paper** — https://www.nature.com/articles/s41587-026-03220-2

## Files Never to Modify

- `settings_module.R` line 24 ("4 clustering methods") — keep as-is
- `renv.lock` — not live tracking, skip for now
- Bonsai source code — external dependency, never baked into CytoGateR

## Next Steps

1. ✅ Code implementation complete
2. ⏳ Dr. Helmy decides the open points in docs/bonsai.md
3. ⏳ Run §7 verification tests (toy data, real FCS)
4. ⏳ Merge to main, tag release
5. ✅ Docker image built and tested locally (2026-12-23); ✅ running on the UofS AWS account (`deploy/aws/terraform`, helper `deploy/aws/cytogater.sh`; Session Manager access works off campus, SSH only from campus)
