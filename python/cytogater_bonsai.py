"""Run Bonsai on one CytoGateR event sample and post-process the tree.

Called from R (R/utils/bonsai_utils.R, runBonsaiClustering()) with the
Python interpreter of a Bonsai environment. Steps:

  1. Write a Bonsai YAML config for the data folder R prepared
     (features.txt, standard_deviations.txt, cellID.txt, geneID.txt).
  2. Run bonsai/bonsai_main.py from the Bonsai repository (de Groot et al.,
     Nature Biotechnology 2026; code: Zenodo 10.5281/zenodo.20370956).
  3. Lay the final tree out with Bonsai-scout's own equal-angle +
     equal-daylight algorithm (bonsai_scout/my_tree_layout.py), the layout
     used for the figures in the paper.
  4. Cut the tree into n_clusters with Bonsai's tree-based clustering
     (downstream_analyses/get_clusters_max_diameter.py,
     get_min_pdists_clustering_from_nwk_str) and its footfall score, as offered
     in Bonsai-scout.

Writes, under <results_folder>/cytogater/:
  nodes.csv     node_id, x, y, is_leaf, parent_id, edge_length (one row per tree node)
  clusters.csv  cell_id, cluster (1-based)
  timing.json   seconds spent in each step
"""
import argparse
import csv
import glob
import json
import logging
import os
import shutil
import subprocess
import sys
import tempfile
import time


def parse_args():
    p = argparse.ArgumentParser()
    p.add_argument("--bonsai_repo", required=True)
    p.add_argument("--data_folder", required=True)
    p.add_argument("--results_folder", required=True)
    p.add_argument("--n_clusters", type=int, required=True)
    # Faster than Bonsai's defaults (10 / 1000): use_knn 5 cut the first greedy
    # merge by ~35% on PBMC samples. See runBonsaiClustering() in R.
    p.add_argument("--use_knn", type=int, default=5)
    p.add_argument("--nnn_n_randommoves", type=int, default=100)
    p.add_argument("--equal_daylight", type=int, default=1)
    # More than 1 runs Bonsai under MPI (mpi4py + Open MPI; Linux/WSL only:
    # bonsai/mpi_wrapper.py switches MPI off on Windows).
    p.add_argument("--n_procs", type=int, default=1)
    p.add_argument("--stop_after_spr", type=int, default=1)
    # > 0: backbone mode for large samples. Bonsai builds a tree on this many
    # cells, then adds the rest with backbone_based_bonsai/bonsai_add_cells.py.
    p.add_argument("--backbone_cells", type=int, default=0)
    # > 0: divide the tree over this many CPU cores (bonsai_parallel.py). Used
    # instead of backbone mode for samples above --parallel_part * 1.5 cells.
    p.add_argument("--parallel_cpus", type=int, default=0)
    p.add_argument("--parallel_backbone", type=int, default=500)
    p.add_argument("--parallel_part", type=int, default=200)
    return p.parse_args()


def posix(path):
    return os.path.abspath(path).replace("\\", "/")


def write_config(args, config_path, data_folder, bonsai_results, rescale_by_var=True):
    # Field names match bonsai/config_template_do_not_change/config_template.yaml.
    # zscore_cutoff -1 keeps every marker: a cytometry panel is a curated set
    # of 5-40 markers, not thousands of mostly-noise genes.
    lines = [
        "dataset: cytogater_events",
        "data_folder: '{}'".format(posix(data_folder)),
        "filenames_data: features.txt,standard_deviations.txt",
        "results_folder: '{}'".format(posix(bonsai_results)),
        "verbose: false",
        "input_is_sanity_output: false",
        "zscore_cutoff: -1",
        "rescale_by_var: {}".format(str(rescale_by_var).lower()),
        "nnn_n_randommoves: {}".format(args.nnn_n_randommoves),
        # Bonsai builds the random trees in parallel, one per MPI process, so
        # matching the process count costs no extra time (README).
        "nnn_n_randomtrees: {}".format(max(1, args.n_procs)),
        "use_knn: {}".format(args.use_knn),
        "UB_ellipsoid_size: 1.0",
        "spr_strategy: large_tree",
        "pickup_intermediate: false",
        "tmp_folder: ''",
    ]
    with open(config_path, "w") as f:
        f.write("\n".join(lines) + "\n")


def run_bonsai(args, config_path, bonsai_results, log_path):
    # Bonsai works on small matrices (cells x markers), where multi-threaded
    # BLAS costs more in thread start-up than it saves: one thread was ~8%
    # faster on 250 PBMC cells.
    env = dict(os.environ, OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1")
    cmd = [sys.executable, os.path.join("bonsai", "bonsai_main.py"),
           "--config_filepath", config_path, "--step", "all"]
    if args.n_procs > 1:
        # Unbound: otherwise runs at the same time can all be pinned to the same cores.
        mpi = ["mpiexec", "--use-hwthread-cpus", "--bind-to", "none", "-n", str(args.n_procs)]
        if hasattr(os, "geteuid") and os.geteuid() == 0:
            # WSL distributions installed without a user run as root.
            mpi.insert(1, "--allow-run-as-root")
        cmd = mpi + [sys.executable, "-m", "mpi4py"] + cmd[1:]
    # Bonsai saves the tree after each stage. With --stop_after_spr, use the
    # tree saved after the SPR moves and skip the next-to-nearest-neighbour
    # reordering that follows (about a third of the run time). Clusters from
    # that tree matched the final tree's: adjusted Rand index 1.00 at 4, 8 and
    # 12 clusters on 500 PBMC cells (two runs), and 1.00 / 0.98 / 0.96 on 1000.
    # Trees from the stages before SPR did not (ARI 0.3-0.8).
    # With a start tree (tmp_folder) Bonsai appends "_tmpStart<folder>" to the name.
    spr_prefix = os.path.join(bonsai_results, "intermediate_bonsai_redoStarry_optTimes_sprMoves")
    tree_files = ["edgeInfo.txt", "vertInfo.txt", "tree.nwk", "metadata.json"]

    def saved_spr_folder():
        for folder in glob.glob(spr_prefix + "*"):
            if "nnnReorder" in folder or not all(os.path.exists(os.path.join(folder, f)) for f in tree_files):
                continue
            with open(os.path.join(folder, "tree.nwk")) as f:  # written last
                if f.read().rstrip().endswith(";"):
                    return folder
        return None

    with open(log_path, "a") as log:
        proc = subprocess.Popen(cmd, cwd=args.bonsai_repo, stdout=log, stderr=subprocess.STDOUT, env=env,
                                **({} if sys.platform == "win32" else {"start_new_session": True}))
        while proc.poll() is None:
            spr_folder = saved_spr_folder() if args.stop_after_spr else None
            if spr_folder:
                kill_process_tree(proc)
                return spr_folder
            time.sleep(0.2)
    if proc.returncode != 0:
        raise RuntimeError("bonsai_main.py exited with status {} -- see {}".format(proc.returncode, log_path))
    finals = sorted(glob.glob(os.path.join(bonsai_results, "final_bonsai*")))
    if not finals:
        raise RuntimeError("Bonsai finished without a final_bonsai* folder -- see {}".format(log_path))
    return finals[-1]


def kill_process_tree(proc):
    if sys.platform == "win32":
        subprocess.run(["taskkill", "/F", "/T", "/PID", str(proc.pid)], capture_output=True)
    else:
        import signal
        os.killpg(os.getpgid(proc.pid), signal.SIGTERM)
    proc.wait()


def run_backbone(args, config_path, bonsai_results, log_path, n_cells):
    """Backbone-based Bonsai, the paper's route to datasets of millions of cells.

    backbone_based_bonsai.py builds a full Bonsai tree on backbone_cells cells,
    adds the remaining cells with bonsai_add_cells.py (re-optimising after
    every 50% growth), and then refines the whole tree with another full Bonsai
    run. That last run is the expensive one (the paper reports about a week for
    1M+ cells on a cluster), so this stops once the tree with all cells added
    is saved in results/non_refined_tree and uses that tree.
    """
    env = dict(os.environ, OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1")
    growth = n_cells // args.backbone_cells + 1  # add every remaining cell in one round
    cmd = [sys.executable, os.path.join("backbone_based_bonsai", "backbone_based_bonsai.py"),
           "--config_filepath", config_path,
           "--n_initial_cells", str(args.backbone_cells),
           "--growth_factor_guide", str(growth)]
    added_folder = os.path.join(bonsai_results, "non_refined_tree")
    tree_files = ["edgeInfo.txt", "vertInfo.txt", "tree.nwk"]
    popen_kwargs = {} if sys.platform == "win32" else {"start_new_session": True}
    with open(log_path, "w") as log:
        proc = subprocess.Popen(cmd, cwd=args.bonsai_repo, stdout=log, stderr=subprocess.STDOUT,
                                env=env, **popen_kwargs)
        while proc.poll() is None:
            # bonsai_add_cells.py writes the tree files into non_refined_tree only
            # once every cell is added (batches go to non_refined_tree/tmp_added).
            if all(os.path.exists(os.path.join(added_folder, f)) for f in tree_files):
                time.sleep(2)
                kill_process_tree(proc)
                return added_folder
            time.sleep(2)
    if all(os.path.exists(os.path.join(added_folder, f)) for f in tree_files):
        return added_folder
    raise RuntimeError("Backbone Bonsai stopped (status {}) before all cells were added -- see {}"
                       .format(proc.returncode, log_path))


def run_parallel(args, data_folder, scratch, cell_ids):
    """Bonsai on parts of the tree at the same time. Returns the tree and its folder."""
    import numpy as np
    from scipy.optimize import minimize_scalar
    import bonsai_parallel as bp
    x = np.loadtxt(os.path.join(data_folder, "features.txt"), delimiter="\t", ndmin=2).T
    sd = np.loadtxt(os.path.join(data_folder, "standard_deviations.txt"), delimiter="\t", ndmin=2).T

    # As Bonsai does with rescale_by_var: divide each marker by its true standard
    # deviation (measurement noise taken out). Done once for all cells, so that
    # every part uses the same scale.
    def true_variance(m, v):
        def cost(log_g):
            w = 1 / (v + np.exp(log_g))
            return (-np.log(w) + w * (m - (w * m).sum() / w.sum()) ** 2).sum()
        top = np.log(m.var() + 1e-12)
        return np.exp(minimize_scalar(cost, bounds=(top - 14, top + 2), method="bounded").x)
    scale = np.sqrt([true_variance(x[:, g], sd[:, g] ** 2) for g in range(x.shape[1])])

    def one_run(folder, n_procs):
        run_args = argparse.Namespace(**vars(args))
        run_args.n_procs = n_procs
        config, results = os.path.join(folder, "config.yaml"), os.path.join(folder, "results")
        write_config(run_args, config, os.path.join(folder, "data"), results, rescale_by_var=False)
        log = os.path.join(folder, "log.txt")
        try:
            return run_bonsai(run_args, config, results, log)
        except Exception:
            shutil.copy(log, os.path.join(scratch, "bonsai_log.txt"))
            raise

    tree = bp.ParallelBonsai(x / scale, sd / scale, os.path.join(scratch, "parts"), one_run,
                             args.parallel_cpus, args.parallel_part, args.parallel_backbone).build()
    final_folder = os.path.join(scratch, "final_parallel")
    names = bp.write_tree(tree, cell_ids, final_folder)
    return tree, names, final_folder


# Bonsai-scout's equal-daylight layout is used up to this many cells.
MAX_DAYLIGHT_CELLS = 5000


def read_final_tree(final_folder):
    """Build a Layout_Tree from Bonsai's edgeInfo.txt / vertInfo.txt.

    vertInd (0..nVerts-1) is used as the node index. reconstructTreeFromEdgeVertInfo()
    in my_tree_layout.py uses the nodeInd column instead, which is -1 for the root.
    """
    from bonsai_scout.my_tree_layout import Layout_Tree, Layout_TreeNode

    with open(os.path.join(final_folder, "vertInfo.txt")) as f:
        reader = csv.reader(f, delimiter="\t")
        next(reader)
        names = {int(row[0]): row[2] for row in reader}
    with open(os.path.join(final_folder, "edgeInfo.txt")) as f:
        edges = [(int(r[0]), int(r[1]), float(r[2])) for r in csv.reader(f, delimiter="\t")]

    root_ind = edges[0][0]
    nodes = {root_ind: Layout_TreeNode(vert_ind=root_ind, isRoot=True, nodeId=names[root_ind])}
    pending = edges
    while pending:
        remaining = []
        for a, b, length in pending:
            if a in nodes or b in nodes:
                parent, child = (a, b) if a in nodes else (b, a)
                node = Layout_TreeNode(vert_ind=child, isLeaf=True, tParent=length, nodeId=names[child])
                nodes[parent].childNodes.append(node)
                nodes[parent].isLeaf = False
                nodes[child] = node
            else:
                remaining.append((a, b, length))
        if len(remaining) == len(pending):
            raise RuntimeError("edgeInfo.txt in {} does not describe a connected tree".format(final_folder))
        pending = remaining

    tree = Layout_Tree()
    tree.root = nodes[root_ind]
    tree.nNodes = len(nodes)
    return tree


def layout_tree(final_folder, equal_daylight):
    from bonsai_scout.my_tree_layout import getLayout
    logging.getLogger("myapp").setLevel(logging.WARNING)

    tree = read_final_tree(final_folder)
    try:
        ly_tree, _ = getLayout(tree, eq_daylight=equal_daylight, dendrogram=False, verbose=False)
    except UnboundLocalError:
        # equalDaylightAll() reverts to `old_tree` when a step removes all daylight,
        # but `old_tree` only exists after one successful step. Keep the
        # equal-angle layout, which equal-daylight would only have refined.
        ly_tree, _ = getLayout(tree, eq_daylight=False, dendrogram=False, verbose=False)

    rows = []

    def visit(node, parent):
        rows.append({
            "node_id": node.nodeId,
            "x": float(ly_tree.coords[node.vert_ind, 0]),
            "y": float(ly_tree.coords[node.vert_ind, 1]),
            "is_leaf": int(node.isLeaf),
            "parent_id": "" if parent is None else parent.nodeId,
            "edge_length": 0.0 if node.tParent is None else float(node.tParent),
        })
        for child in node.childNodes:
            visit(child, node)

    visit(ly_tree.root, None)
    return rows


def cluster_tree(final_folder, cell_ids, n_clusters):
    from downstream_analyses.get_clusters_max_diameter import get_min_pdists_clustering_from_nwk_str

    with open(os.path.join(final_folder, "tree.nwk")) as f:
        nwk_str = f.read().strip()
    if n_clusters < 2:
        return {cid: 1 for cid in cell_ids}
    # footfall=True cuts the edge with the largest (cells on one side) * (cells on
    # the other) * (edge length). The default score adds the distances within each
    # side, which on large trees splits a big population before separating two
    # small ones: seven simulated cell types, 500,000 cells, 7 clusters gave an
    # adjusted Rand index of 0.77 with the default score and 1.00 with footfall.
    # On PBMC, clusters from separate samples agreed better too (docs/bonsai.md).
    all_clusterings, _ = get_min_pdists_clustering_from_nwk_str(
        tree_nwk_str=nwk_str, n_clusters=n_clusters, cell_ids=cell_ids, verbose=False, footfall=True)
    # The last entry is the clustering with the most clusters reached.
    clusters = list(all_clusterings.values())[-1]
    # Number clusters by size, largest first, so labels are stable across runs.
    clusters = sorted(clusters, key=len, reverse=True)
    return {cid: ind + 1 for ind, members in enumerate(clusters) for cid in members}


def prepare_imports(bonsai_repo):
    sys.path.insert(0, bonsai_repo)
    sys.setrecursionlimit(100000)
    if sys.platform == "win32" and "resource" not in sys.modules:
        # bonsai/bonsai_helpers.py imports the Unix-only `resource` module.
        # Same stub as bonsai/bonsai_main.py uses on Windows.
        import types
        m = types.ModuleType("resource")
        m.RLIMIT_AS = 0
        m.RUSAGE_SELF = 0
        m.getrusage = lambda x: types.SimpleNamespace(ru_maxrss=0, ru_utime=0, ru_stime=0)
        m.setrlimit = lambda x, y: None
        sys.modules["resource"] = m


def main():
    args = parse_args()
    prepare_imports(args.bonsai_repo)
    out_dir = os.path.join(args.results_folder, "cytogater")
    os.makedirs(out_dir, exist_ok=True)
    timing = {}

    # Bonsai writes many intermediate files. Keep them on the local disk of
    # whichever system runs Python: under WSL, writing them through /mnt/c
    # (the Windows drive) is much slower. Only the outputs below go to
    # results_folder.
    scratch = tempfile.mkdtemp(prefix="cytogater_bonsai_")
    try:
        data_folder = os.path.join(scratch, "data")
        shutil.copytree(args.data_folder, data_folder)
        bonsai_results = os.path.join(scratch, "results")
        log_path = os.path.join(scratch, "bonsai_log.txt")

        t0 = time.time()
        config_path = os.path.join(scratch, "cytogater_config.yaml")
        with open(os.path.join(data_folder, "cellID.txt")) as f:
            cell_ids = [line.strip() for line in f if line.strip()]
        n_cells = len(cell_ids)
        write_config(args, config_path, data_folder, bonsai_results)
        rows = None
        try:
            if args.parallel_cpus > 0 and n_cells > 1.5 * args.parallel_part and n_cells > args.parallel_backbone:
                tree, names, final_folder = run_parallel(args, data_folder, scratch, cell_ids)
                if n_cells > MAX_DAYLIGHT_CELLS:
                    from bonsai_parallel import equal_angle_rows
                    rows = equal_angle_rows(tree, names)
            elif 0 < args.backbone_cells < n_cells:
                final_folder = run_backbone(args, config_path, bonsai_results, log_path, n_cells)
            else:
                final_folder = run_bonsai(args, config_path, bonsai_results, log_path)
        finally:
            if os.path.exists(log_path):
                shutil.copy(log_path, os.path.join(args.results_folder, "bonsai_log.txt"))
        timing["bonsai"] = time.time() - t0
        postprocess(args, final_folder, out_dir, timing, rows)
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def postprocess(args, final_folder, out_dir, timing, rows=None):
    with open(os.path.join(args.data_folder, "cellID.txt")) as f:
        cell_ids = [line.strip() for line in f if line.strip()]

    t0 = time.time()
    if rows is None:
        rows = layout_tree(final_folder, bool(args.equal_daylight))
    timing["layout"] = time.time() - t0
    with open(os.path.join(out_dir, "nodes.csv"), "w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)

    t0 = time.time()
    assignment = cluster_tree(final_folder, cell_ids, args.n_clusters)
    timing["clustering"] = time.time() - t0
    with open(os.path.join(out_dir, "clusters.csv"), "w", newline="") as f:
        writer = csv.writer(f)
        writer.writerow(["cell_id", "cluster"])
        for cid in cell_ids:
            writer.writerow([cid, assignment.get(cid, "")])

    with open(os.path.join(out_dir, "timing.json"), "w") as f:
        json.dump(timing, f)


if __name__ == "__main__":
    main()
