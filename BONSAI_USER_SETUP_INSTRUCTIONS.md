# Bonsai tree clustering: setup and use

CytoGateR's **Bonsai** clustering method runs *Bonsai* (de Groot et al., *Nature Biotechnology* 2026,
<https://www.nature.com/articles/s41587-026-03220-2>) on a sample of individual events. Bonsai
reconstructs the maximum-likelihood tree with one leaf per cell. CytoGateR shows that tree in
Bonsai-scout's equal-daylight layout, as in the paper's figures, and cuts it into clusters with
Bonsai's own tree-based clustering.

Bonsai is Python, licensed CC-BY-NC-4.0 (non-commercial). It is not bundled with CytoGateR.

## One-time setup (per machine)

1. **Get the Bonsai code** from Zenodo (<https://doi.org/10.5281/zenodo.20370956>) and unzip it
   somewhere stable, outside the CytoGateR folder. The folder must contain `bonsai/`,
   `bonsai_scout/` and `requirements.txt`. Tested with v1.0.0 (commit `08a2f2f`).

2. **Create a Python environment with Bonsai's requirements.** Python 3.9-3.11 works with the
   pinned `numpy==1.26.4`. With [uv](https://docs.astral.sh/uv/):

   ```powershell
   uv python install 3.11
   uv venv $HOME\.cytogater\bonsai-env --python 3.11
   uv pip install --python $HOME\.cytogater\bonsai-env\Scripts\python.exe -r <BONSAI_FOLDER>\requirements.txt
   ```

   Or with conda: `conda create -n bonsai python=3.11 -y`, then
   `pip install -r <BONSAI_FOLDER>/requirements.txt` in that environment.
   `mpi4py` is not needed: Bonsai skips MPI on Windows and runs on one core.

3. **Tell CytoGateR where both are.** Add to your user `.Renviron`
   (`file.edit("~/.Renviron")` in R; on Windows this is usually `Documents\.Renviron`):

   ```
   CYTOGATER_BONSAI_REPO=C:/path/to/Bonsai-data-representation
   CYTOGATER_BONSAI_PYTHON=C:/Users/<you>/.cytogater/bonsai-env/Scripts/python.exe
   ```

   Restart R. `checkBonsaiConfig()` returns `NULL` when both are found. Otherwise the app shows
   what is missing when you pick Bonsai.

## Using it

1. Load a file and run the analysis as usual.
2. In **Clustering Options**, choose **Bonsai**. Set the number of clusters and the number of
   cells used to build the tree. The panel shows an estimated run time.
3. Click **Run Clustering**. When it finishes, open the **Bonsai Tree** tab. It shows one dot per
   sampled cell, coloured by Bonsai cluster, identified population or any marker.

All other tabs (profiles, statistics, populations, merging) work with Bonsai clusters as with
the other methods.

## What CytoGateR feeds Bonsai

- **Cells:** a random sample of events (`Cells used to build the tree`, default 500). Every other
  event joins the cluster of its nearest sampled cell.
- **Features:** the scaled marker values the other methods use.
- **Error bars:** Bonsai needs each value's measurement error. Flow cytometry reports none, so
  CytoGateR uses one value per marker: the data's local resolution, estimated from
  nearest-neighbour differences on a fixed sample of up to 5,000 events
  (`estimateMarkerNoise()`). Differences of about that size are treated as noise.
- **Settings:** `zscore_cutoff: -1` (keep every marker), `use_knn: 5` and
  `nnn_n_randommoves: 100` (faster than Bonsai's defaults of 10 and 1000).

## Run time

Bonsai's run time grows faster than linearly with the number of cells (roughly cells^1.65).
Measured on this project's 7-marker PBMC test file, on one core:

| Cells | Time |
|---|---|
| 120 | ~40 s |
| 250 | ~70 s |
| 500 | ~2.8 min |
| 1,000 | ~8 min |
| 2,000 | ~26 min |

Use 300-500 cells for exploring and 1,000-2,000 for a final figure. Rare populations
(under ~1% of events) may have no cells in a small sample.

## Files

- `R/utils/bonsai_utils.R`: sampling, error bars, input files, `runBonsaiClustering()`,
  `plotBonsaiTreePlotly()`
- `python/cytogater_bonsai.py`: runs Bonsai, the Bonsai-scout layout and tree clustering
- `tests/testthat/test-bonsai.R`: unit tests, plus an end-to-end run when Bonsai is set up
