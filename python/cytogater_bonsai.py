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
     get_min_pdists_clustering_from_nwk_str), as offered in Bonsai-scout.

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
import subprocess
import sys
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
    p.add_argument("--nnn_n_randomtrees", type=int, default=1)
    p.add_argument("--equal_daylight", type=int, default=1)
    return p.parse_args()


def posix(path):
    return os.path.abspath(path).replace("\\", "/")


def write_config(args, config_path):
    # Field names match bonsai/config_template_do_not_change/config_template.yaml.
    # zscore_cutoff -1 keeps every marker: a cytometry panel is a curated set
    # of 5-40 markers, not thousands of mostly-noise genes.
    lines = [
        "dataset: cytogater_events",
        "data_folder: '{}'".format(posix(args.data_folder)),
        "filenames_data: features.txt,standard_deviations.txt",
        "results_folder: '{}'".format(posix(args.results_folder)),
        "verbose: false",
        "input_is_sanity_output: false",
        "zscore_cutoff: -1",
        "rescale_by_var: true",
        "nnn_n_randommoves: {}".format(args.nnn_n_randommoves),
        "nnn_n_randomtrees: {}".format(args.nnn_n_randomtrees),
        "use_knn: {}".format(args.use_knn),
        "UB_ellipsoid_size: 1.0",
        "spr_strategy: large_tree",
        "pickup_intermediate: false",
        "tmp_folder: ''",
    ]
    with open(config_path, "w") as f:
        f.write("\n".join(lines) + "\n")


def run_bonsai(args, config_path, log_path):
    # Bonsai works on small matrices (cells x markers), where multi-threaded
    # BLAS costs more in thread start-up than it saves: one thread was ~8%
    # faster on 250 PBMC cells.
    env = dict(os.environ, OMP_NUM_THREADS="1", OPENBLAS_NUM_THREADS="1", MKL_NUM_THREADS="1")
    with open(log_path, "w") as log:
        proc = subprocess.run(
            [sys.executable, os.path.join("bonsai", "bonsai_main.py"),
             "--config_filepath", config_path, "--step", "all"],
            cwd=args.bonsai_repo, stdout=log, stderr=subprocess.STDOUT, env=env)
    if proc.returncode != 0:
        raise RuntimeError("bonsai_main.py exited with status {} -- see {}".format(proc.returncode, log_path))
    finals = sorted(glob.glob(os.path.join(args.results_folder, "final_bonsai*")))
    if not finals:
        raise RuntimeError("Bonsai finished without a final_bonsai* folder -- see {}".format(log_path))
    return finals[-1]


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
    all_clusterings, _ = get_min_pdists_clustering_from_nwk_str(
        tree_nwk_str=nwk_str, n_clusters=n_clusters, cell_ids=cell_ids, verbose=False)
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

    t0 = time.time()
    config_path = os.path.join(args.results_folder, "cytogater_config.yaml")
    write_config(args, config_path)
    final_folder = run_bonsai(args, config_path, os.path.join(args.results_folder, "bonsai_log.txt"))
    timing["bonsai"] = time.time() - t0

    with open(os.path.join(args.data_folder, "cellID.txt")) as f:
        cell_ids = [line.strip() for line in f if line.strip()]

    t0 = time.time()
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
