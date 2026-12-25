---
layout: default
title: Bonsai
nav_order: 7.5
---

<link rel="stylesheet" href="custom.css">

# Bonsai
{: .no_toc }

## Table of contents
{: .no_toc .text-delta }

1. TOC
{:toc}

---

## What it does

**Bonsai** is the fifth clustering method in the Data Upload & QC tab. It runs *Bonsai*
([de Groot et al., *Nature Biotechnology* 2026](https://www.nature.com/articles/s41587-026-03220-2))
on individual events, as in the paper:

1. A random sample of events is taken ("Cells used to build the tree", default 500).
2. Bonsai reconstructs the maximum-likelihood tree with one leaf per cell, from the scaled
   marker values. Each marker's error bar is the data's local resolution, estimated from
   nearest-neighbour differences.
3. The tree is laid out with Bonsai-scout's equal-daylight layout, as in the paper's figures, and
   cut into the requested number of clusters with Bonsai's own tree-based clustering.
4. Every other event gets the cluster of its nearest sampled cell.

The **Bonsai Tree** tab shows the tree, one dot per cell, coloured by cluster, identified
population or any marker. Every other tab (profiles, statistics, populations, merging) works
with Bonsai clusters as with the other methods.

## Setup

Bonsai is Python and is not bundled with CytoGateR. It needs a one-time setup on each machine:
see [`BONSAI_USER_SETUP_INSTRUCTIONS.md`](https://github.com/Helmy-Lab/CytoGateR/blob/main/BONSAI_USER_SETUP_INSTRUCTIONS.md).
On Windows it runs inside WSL (recommended, and the only way to use several cores) or with a
Windows Python. Until it is set up, choosing Bonsai shows what is missing.

## Run time

Run time grows faster than the number of cells. The panel shows an estimate, and a red
notification repeats it whenever the settings change. Measured on a 7-marker PBMC file:

| Cells in the tree | Time |
|---|---|
| 500 | about 2 minutes |
| 1,000 | about 6 minutes (4 cores) |
| 3,000 | about 2 minutes (built in parts, 16-CPU server) |
| 50,000 | about 9 minutes (built in parts, 16-CPU server) |

To keep it practical:

- **Stop after SPR (default)**: skips Bonsai's last refinement stage, about a third of the run
  time. Clusters matched the fully refined tree's in tests. Tick **Full refinement** to run it.
- **Built in parts (above 1,000 cells)**: Bonsai solves parts of the tree at the same time on all
  CPU cores and CytoGateR joins them. This is not the paper's method, and the result is approximate.
  On 1,000 cells its clusters agreed only partly with full Bonsai's (adjusted Rand index 0.74 at 4
  clusters, 0.49 at 8), while full Bonsai repeated itself exactly. Keep to 1,000 cells or fewer when
  the clusters must be full Bonsai's.
- Use 300-500 cells to explore and more for a final figure. Populations under about 1% of
  events may have no cells in a small sample.

## Large files

The analysis uses at most 500,000 events. After clustering, **Cluster all N events** in the
Bonsai Tree tab reads the original FCS file in blocks, applies the same compensation, live/dead
filter, gate, transformation and scaling, and gives every event the cluster of its nearest
analysed event. **Download** saves one row per event (event number, cluster). A 2,000,000-event
file took about 8 seconds.

## Open decisions

- **Trees above 1,000 cells** are built in parts, which is CytoGateR's own approximation of Bonsai
  (see Run time). Is that acceptable for published results?

For Dr. Helmy:

- **Licence**: Bonsai is licensed CC-BY-NC-4.0 (non-commercial). CytoGateR calls it as an
  external program and does not include its code.
- **Python dependency**: Bonsai is the only part of CytoGateR that needs Python. The Docker image
  (planned) will need the Bonsai environment built in.
- **Method count**: Bonsai makes five clustering methods; the comparison table in the Settings tab still says 4 (K-means, DBSCAN, FlowSOM, PhenoGraph).

The first design (a tree of 8-30 cluster centres, drawn as a fan) was replaced by this per-cell
design in November 2026, because the paper builds its trees from individual cells.
