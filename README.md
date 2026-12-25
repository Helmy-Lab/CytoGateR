**CytoGateR** is an R Shiny application for flow cytometry analysis, from quality control and compensation to gating, clustering and export. It runs in a web browser and is meant to make flow cytometry analysis accessible to researchers at all levels.

## Key Features

- **One fixed analysis order** in every tab: quality control (flowAI) → compensation (the Compensation tab's matrix, else the file's own `$SPILL`) → live/dead filter and transformation → gate from the Interactive Gating tab → scaling → clustering
- **Spillover compensation**: upload, edit or use the file's matrix
- **Interactive gating**: polygon, rectangle, ellipse, interval, threshold and quadrant gates in a hierarchy; any gate can be the population that is clustered
- **Five clustering methods**: K-means, DBSCAN, FlowSOM, Phenograph and [Bonsai](docs/bonsai.md) (a tree of individual cells, de Groot et al., *Nature Biotechnology* 2026), with automatic population labels, cluster merging and reset
- **Dimensionality reduction**: t-SNE, UMAP, PCA and MDS
- **Batch analysis**: several samples with the same settings, optional gaussNorm normalisation, group comparisons
- **Large files**: uploads up to 500 MB; the analysis uses up to 500,000 events and "Cluster all N events" labels every event of a larger file (tested with 2,000,000)
- **Results & Export**: statistics, fold change and plots from exported results; CSV/XLSX exports

## Tabs

| Tab | What it does |
|---|---|
| Data Upload & QC | Load an FCS/CSV/TSV file, QC, preprocessing, dimensionality reduction and clustering of one sample, Bonsai tree |
| Compensation | Upload or edit a spillover matrix |
| Interactive Gating | Draw gates; they are shared with the analysis tabs |
| Analysis | Batch analysis of several samples |
| Results & Export | Statistics and plots from exported results |
| Settings | Plot size, fonts, colours |

## Quick Start

### Prerequisites

- R 4.4 or later (tested with R 4.6.2)
- RStudio (recommended)
- A modern web browser
- Optional, for Bonsai only: Python 3.11 with Bonsai's requirements (see [`BONSAI_USER_SETUP_INSTRUCTIONS.md`](BONSAI_USER_SETUP_INSTRUCTIONS.md))

### Installation

1. **Clone the repository**:

   ```bash
   git clone https://github.com/Helmy-Lab/CytoGateR.git
   cd CytoGateR
   ```

2. **Install the R packages** (CRAN, Bioconductor and Rphenograph from GitHub; already installed packages are skipped):

   ```bash
   Rscript install_packages.R
   ```

   Add `--tests` to also install what the tests need. The package list is in [`dependencies.R`](dependencies.R). If a package is missing when the app starts, it stops and names it.

3. **Launch the application** from the CytoGateR folder:

   ```r
   shiny::runApp()
   ```

To run it in Docker: `docker build -t cytogater .`, then `docker run -p 127.0.0.1:3838:3838 cytogater` and open <http://localhost:3838>. For a cloud VM with more CPUs and memory, see [docs/aws-vm.md](docs/aws-vm.md). Set `CYTOGATER_WORKERS` to change the number of background R workers (default 2; in Docker, half the CPUs).

## Project Structure

```
CytoGateR/
├── app.R                      # UI (tabs) and server
├── global.R                   # Loads packages, R/utils and R/modules
├── dependencies.R             # The R packages CytoGateR needs
├── install_packages.R         # Installs them
├── R/
│   ├── modules/               # One Shiny module per tab
│   │   ├── raw_data_module.R          # Data Upload & QC, Bonsai Tree tab
│   │   ├── clustering_module.R        # Clustering options, populations, merging
│   │   ├── compensation_module.R      # Compensation
│   │   ├── gating_module.R            # Interactive Gating
│   │   ├── batch_analysis_module.R    # Analysis (batch)
│   │   ├── processed_data_module.R    # Results & Export
│   │   └── settings_module.R          # Settings
│   └── utils/                 # Shared functions
│       ├── pipeline_utils.R           # The fixed analysis order
│       ├── preprocessing.R            # QC, compensation, transformation, scaling
│       ├── clustering.R               # The clustering methods, population labels
│       ├── bonsai_utils.R             # Bonsai, labelling every event of a file
│       ├── hd_loading.R               # Reading large FCS files in blocks
│       └── ...                        # Gating, plotting, QC, normalisation, sessions
├── python/cytogater_bonsai.py # Runs Bonsai
├── www/                       # CSS, JavaScript, logos
├── tests/                     # testthat suite and large-file benchmarks
├── tools/demo_video/          # Scripted demo video of the app (Node.js)
└── docs/                      # User guide (GitHub Pages)
```

## Testing

```bash
Rscript -e "source('renv/activate.R'); testthat::test_dir('tests/testthat')"
```

The suite loads the whole app and drives every tab from upload to result. See [`docs/testing.md`](docs/testing.md) for what each file covers, the large-file benchmarks, and the Bonsai end-to-end test.

## Technology

- **Flow cytometry (Bioconductor)**: flowCore, flowWorkspace, flowStats, flowAI, flowDensity, flowClust, openCyto, ggcyto, flowMatch, FlowSOM
- **Interface**: shiny, shinydashboard, shinyjs, shinycssloaders, shinythemes, shinyWidgets, DT
- **Background jobs**: future, promises (long steps run outside the app's session so it stays responsive)
- **Plots**: ggplot2, plotly, ggpointdensity, scattermore, gridExtra, viridis, RColorBrewer
- **Data**: data.table, dplyr, tidyr, readr, openxlsx
- **Analysis**: Rtsne, uwot, dbscan, Rphenograph, igraph, cluster, FNN, MASS
- **Bonsai** (optional): Python, run as an external program; licensed CC-BY-NC-4.0 and not included

## Documentation

The user guide is at [helmy-lab.github.io/CytoGateR](https://helmy-lab.github.io/CytoGateR/):

- **[Getting Started](https://helmy-lab.github.io/CytoGateR/getting-started.html)**: set up CytoGateR and learn the basics
- **[Settings](https://helmy-lab.github.io/CytoGateR/settings.html)**: global plot preferences
- **[Spillover Compensation](https://helmy-lab.github.io/CytoGateR/compensation.html)**: remove fluorophore spillover
- **[Interactive Gating](https://helmy-lab.github.io/CytoGateR/gating.html)**: define cell populations
- **[Data Upload & QC](https://helmy-lab.github.io/CytoGateR/raw-data.html)**: load, check and analyse one sample
- **[Analysis (Batch)](https://helmy-lab.github.io/CytoGateR/batch-analysis.html)**: several samples at once
- **[Bonsai](https://helmy-lab.github.io/CytoGateR/bonsai.html)**: the cell tree and its clusters
- **[Results & Export](https://helmy-lab.github.io/CytoGateR/processed-data.html)**: statistics and plots from exported results
- **[Troubleshooting](https://helmy-lab.github.io/CytoGateR/troubleshooting.html)** and **[FAQ](https://helmy-lab.github.io/CytoGateR/faq.html)**
- **[Testing](https://helmy-lab.github.io/CytoGateR/testing.html)**: the test suite and benchmarks
