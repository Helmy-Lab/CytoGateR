# Bonsai tree clustering: setup and use

CytoGateR's **Bonsai** clustering method runs *Bonsai* (de Groot et al., *Nature Biotechnology* 2026,
<https://www.nature.com/articles/s41587-026-03220-2>) on a sample of individual events. Bonsai
reconstructs the maximum-likelihood tree with one leaf per cell. CytoGateR shows that tree in
Bonsai-scout's equal-daylight layout, as in the paper's figures, and cuts it into clusters with
Bonsai's own tree-based clustering. Every other event, up to the millions in a large FCS file,
then gets the cluster of its nearest analysed event.

Bonsai is Python, licensed CC-BY-NC-4.0 (non-commercial). It is not bundled with CytoGateR.

## One-time setup (per machine)

Bonsai can run either inside **WSL** (Linux on Windows; recommended on Windows) or with a
**Windows Python**. Windows Smart App Control blocks unsigned Python builds and some of SciPy's
compiled files; when it is on, use WSL. WSL is also the only option where Bonsai can use MPI.

### Option A: WSL (recommended on Windows)

1. Install a Linux distribution without its interactive first-run setup (needs WSL enabled;
   about 0.5-1 GB download):

   ```powershell
   wsl --install -d Ubuntu-24.04 --no-launch
   ```

2. Install Python, Open MPI and Bonsai inside it, as root:

   ```powershell
   wsl -d Ubuntu-24.04 -u root -- bash -c "apt-get update && apt-get install -y python3-venv python3-dev build-essential openmpi-bin libopenmpi-dev"
   wsl -d Ubuntu-24.04 -u root -- bash -c "cp -r '/mnt/c/<path to>/Bonsai-data-representation' /opt/bonsai && python3 -m venv /opt/bonsai-env && /opt/bonsai-env/bin/pip install -r /opt/bonsai/requirements.txt mpi4py==4.0.0"
   ```

   Get the Bonsai code from Zenodo (<https://doi.org/10.5281/zenodo.20370956>). Tested with
   v1.0.0 (commit `08a2f2f`).

3. Add to your user `.Renviron` (`file.edit("~/.Renviron")` in R; on Windows this is usually
   `Documents\.Renviron`), then restart R:

   ```
   CYTOGATER_BONSAI_WSL_DISTRO=Ubuntu-24.04
   CYTOGATER_BONSAI_REPO=/opt/bonsai
   CYTOGATER_BONSAI_PYTHON=/opt/bonsai-env/bin/python
   CYTOGATER_BONSAI_CORES=4
   ```

   Optional: `CYTOGATER_BONSAI_CPUS`, the CPU cores used above 1,000 cells (default: all).

   `CYTOGATER_BONSAI_CORES` is the number of MPI processes. 4 is the best measured setting: at
   1,000 cells a full run took 496 s on 1 process and 353 s on 4 (1.4x); 8 was no faster, and
   on 500 cells extra processes barely help (154 s on 1, 144 s on 4, 178 s on 8). Trees from 4
   and 8 processes gave the same clusters (adjusted Rand index 0.95-0.98). Above
   1,000 cells `CYTOGATER_BONSAI_CPUS` applies instead.

### Option B: Windows Python

1. Unzip the Bonsai code somewhere stable, outside the CytoGateR folder.
2. Create a Python 3.11 environment with its requirements, for example with
   [uv](https://docs.astral.sh/uv/):

   ```powershell
   uv python install 3.11
   uv venv $HOME\.cytogater\bonsai-env --python 3.11
   uv pip install --python $HOME\.cytogater\bonsai-env\Scripts\python.exe -r <BONSAI_FOLDER>\requirements.txt
   ```

3. In `.Renviron`:

   ```
   CYTOGATER_BONSAI_REPO=C:/path/to/Bonsai-data-representation
   CYTOGATER_BONSAI_PYTHON=C:/Users/<you>/.cytogater/bonsai-env/Scripts/python.exe
   ```

   Bonsai switches MPI off on Windows, so it always runs on one core here.

`checkBonsaiConfig()` returns `NULL` when everything is found. Otherwise the app shows what is
missing when you pick Bonsai.

## Using it

1. Load a file and run the analysis as usual.
2. In **Clustering Options**, choose **Bonsai**. Set the number of clusters and the number of
   cells used to build the tree. There is no upper limit other than the number of analysed
   events. The panel shows the estimated run time, and a red notification repeats it each time
   Bonsai, the cell count or **Full refinement** changes. Large trees take hours to days (see
   [Run time](#run-time)).
3. Click **Run Clustering**. When it finishes, open the **Bonsai Tree** tab. It shows one dot per
   tree cell, coloured by Bonsai cluster, identified population or any marker.
4. **Large files:** the analysis itself uses at most 500,000 events. In the **Bonsai Tree** tab,
   **Cluster all N events** gives every event in the original FCS file the cluster of its
   nearest analysed event, and **Download** saves one row per event (event number, cluster).
   It reads the file in chunks, so memory stays bounded.

All other tabs (profiles, statistics, populations, merging) work with Bonsai clusters as with
the other methods.

## What CytoGateR feeds Bonsai

- **Cells:** a random sample of events (`Cells used to build the tree`, default 500).
- **Features:** the scaled marker values the other methods use.
- **Error bars:** Bonsai needs each value's measurement error. Flow cytometry reports none, so
  CytoGateR uses one value per marker: the data's local resolution, estimated from
  nearest-neighbour differences on a fixed sample of up to 5,000 events
  (`estimateMarkerNoise()`). Differences of about that size are treated as noise.
- **Settings:** `zscore_cutoff: -1` (keep every marker), `use_knn: 5` and
  `nnn_n_randommoves: 100` (faster than Bonsai's defaults of 10 and 1000).
- **Clusters:** cut from the tree with Bonsai's footfall score, not its default score (reasons and
  measurements in [`docs/bonsai.md`](docs/bonsai.md#how-well-it-works)). The comparisons of
  stages below used the default score.

## Making it faster

- **Stop after SPR (default).** Bonsai refines its tree in stages and saves it after each.
  CytoGateR stops after the SPR stage and skips the final next-to-nearest-neighbour
  reordering, about a third of the run time. Clusters from the SPR-stage tree matched the
  final tree's: adjusted Rand index 1.00 at 4, 8 and 12 clusters on 500 PBMC cells (two runs),
  and 1.00 / 0.98 / 0.96 on 1,000. Tick **Full refinement** to run every stage.
- **Tree built in parts (above 1,000 cells).** This is CytoGateR's own method, not the paper's.
  Bonsai builds a tree on 500 cells, every other cell is assigned to its most likely place on it,
  and the tree is cut into parts of about 200 cells. Unmodified Bonsai solves the parts at the
  same time, one per CPU, with stand-in cells for the rest of the tree, and the parts are joined
  (`python/bonsai_parallel.py`). It replaced the paper's backbone mode, which adds cells one by
  one on a single CPU. Cells never move between parts afterwards, so the tree is approximate.
- **MPI:** 4 processes by default (see setup above).
- **Large files:** labelling every event reads the FCS data block directly
  (`readFCSEventBlock()`), not with `read.FCS(which.lines = ...)`, which seeks once per event.

Tried and not adopted:

- **Re-optimising less often while adding cells** (`--growth_before_cleanup 3` instead of the
  default 0.5): 2,000 cells took 493 s against 503 s, no real gain.
- **Pre-merging similar cells** (the paper uses Cellstates for this on scRNA-seq): grouping cells
  by k-means before Bonsai made the greedy stage much faster but changed the clusters, so it
  was removed.
- **More than 4 MPI processes:** no faster (above).

## Run time

Measured on this project's 7-marker PBMC test file, in WSL:

| Cells in the tree | How | Time |
|---|---|---|
| 500 | direct, stop after SPR (default), 1 core | ~2 min (118 s from R, ~2 min in the app) |
| 500 | direct, full refinement, 1 core | ~2.6 min (154 s) |
| 1,000 | direct, full refinement | ~8 min (496 s) on 1 core; ~6 min (353 s) on 4 |
| 1,500 | backbone from 300 cells | ~4 min (1.5 min tree + 2.4 min adding) |
| 2,000 | backbone from 500 cells (default above 1,000) | ~7.3 min (437 s); ~17 min directly |
| 5,000 | backbone from 500 cells | ~30 min; ~2 h directly (extrapolated) |

The backbone rows are the old method. Built in parts, on 16 vCPUs (AWS m7i.4xlarge, 8 markers):

| Cells in the tree | Time |
|---|---|
| 3,000 | ~2 min (117 s) |
| 50,000 | ~9 min (553 s) |

Agreement with full Bonsai on 1,000 PBMC cells (8 markers), adjusted Rand index, 1 = same clusters.
Measured with Bonsai's default cut, which CytoGateR used until 2026-12-25:

| Clusters | Full Bonsai, cells reordered | Tree built in parts | Old backbone mode (one run) |
|---|---|---|---|
| 4 | 1.00 | 0.74 | 0.65 |
| 6 | 1.00 | 0.66 | 0.53 |
| 8 | 1.00 | 0.49 | 0.34 |
| 12 | 1.00 | 0.40 | 0.28 |

With the footfall cut used now, a tree built in parts agreed with unmodified Bonsai at 0.62, 0.85,
0.77 and 0.74 for 4, 6, 8 and 12 clusters (one run).

The likelihood of the tree built in parts was as good as full Bonsai's (0.90-0.96 per cell against
0.91-0.92), so the trees fit equally well but are cut into different clusters. For clusters that
must match full Bonsai, use at most 1,000 cells.

### Compared with the paper

The paper (Fig. 3a) gives standard Bonsai's run time on 10 CPUs as about 0.035 x C^1.45 seconds
for C cells, on scRNA-seq data with thousands of genes per cell:

| Cells | Paper, 10 CPUs (formula) | CytoGateR (this machine) |
|---|---|---|
| 500 | ~5 min (287 s) | ~2 min (1 core, stop after SPR) |
| 1,000 | ~13 min (783 s) | ~6 min (4 cores, full refinement) |
| 2,000 | ~36 min (2,142 s) | ~7-8 min (old backbone mode) |
| 5,000 | ~2.2 h | ~30 min (old backbone mode) |

CytoGateR is 2-5x faster at every size. The comparison is not like for like: flow data has
7-40 markers per cell instead of thousands of genes, and above 1,000 cells CytoGateR
builds the tree in parts and skips the final whole-tree refinement. The paper also uses backbone mode
for its largest datasets (it scales as about C^1.15) and reports about a week for a million
cells, with the final refinement.

Clustering every event of a 2,000,000-event file from the analysed sample took 8 s (444 MB),
and the 500,000-event working sample of that file loads in about 1 s.

Use 300-500 cells for exploring and more for a final figure. Rare populations (under ~1% of
events) may have no cells in a small sample.

## Files

- `R/utils/bonsai_utils.R`: sampling, error bars, input files, `runBonsaiClustering()`,
  `labelAllEventsInFile()`, `plotBonsaiTreePlotly()`
- `R/utils/hd_loading.R`: `fcsDataLayout()`, `readFCSEventBlock()`, `readFCSchunked()`
- `python/cytogater_bonsai.py`: runs Bonsai (whole or in parts), the Bonsai-scout layout and
  tree clustering
- `python/bonsai_parallel.py`: divides large trees, joins the parts, simple layout above 5,000 cells
- `tests/testthat/test-bonsai.R`, `tests/testthat/test-large-files.R`
