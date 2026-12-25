"""Bonsai on many cells, split over many CPU cores.

Bonsai adds cells to a backbone tree one at a time on one core, which takes about a
day for 50,000 cells. This divides the tree instead (Bonsai's code is unchanged):

  1. Bonsai builds a backbone tree on a random sample of the cells.
  2. Every other cell goes to the backbone node where attaching it has the highest
     likelihood, and the backbone is cut into parts of at most ~max_part cells.
  3. Bonsai builds the tree of every part, one part per core. Each part also has one
     pseudo-cell per cut edge: the position (mean and variance) the rest of the
     backbone gives at that edge. In Bonsai's Gaussian model this message is
     all a part can know about the rest of the tree. Parts that are still too large
     are split again the same way.
  4. Parts are joined where their pseudo-cells attached, and the length of each
     joining edge is set to its maximum-likelihood value.

Trees are undirected: {node: {neighbour: edge length}}. Lengths are variances in the
units of the scaled data. Cells are integers (rows of the data), internal nodes
strings, pseudo-cells tuples ("cut", id, side).
"""
import csv
import json
import os
import shutil
import threading
import time
from concurrent.futures import ThreadPoolExecutor

import numpy as np
from scipy.optimize import minimize_scalar


# ---- Gaussian messages on a tree ----
def rooted_order(tree, root):
    """Parent of every node, and the nodes ordered root first."""
    parent, order = {root: None}, [root]
    for node in order:
        for nb in tree[node]:
            if nb != parent[node]:
                parent[nb] = node
                order.append(nb)
    return parent, order


def combine(means, variances):
    """Product of Gaussians: mean, variance and log of the normalising integral."""
    w = 1.0 / variances
    total = w.sum(axis=0)
    mean = (w * means).sum(axis=0) / total
    k = len(means)
    log_int = 0.5 * (np.log(w).sum() - np.log(total).sum()
                     - (w * (means - mean) ** 2).sum() - (k - 1) * means.shape[1] * np.log(2 * np.pi))
    return mean, 1.0 / total, log_int


def upward(tree, root, mean, var):
    """Per node, what the leaves below it say about its position; and the tree's log-likelihood."""
    parent, order = rooted_order(tree, root)
    up, loglik = {}, 0.0
    for node in reversed(order):
        ms = [up[nb][0] for nb in tree[node] if nb != parent[node]]
        vs = [up[nb][1] + tree[node][nb] for nb in tree[node] if nb != parent[node]]
        if node in mean:
            ms.append(mean[node])
            vs.append(var[node])
        m, v, li = combine(np.array(ms), np.array(vs))
        up[node] = (m, v)
        loglik += li
    return up, parent, order, loglik


def node_beliefs(tree, root, mean, var):
    """Upward messages, downward messages (parent's side of each edge) and node beliefs."""
    up, parent, order, _ = upward(tree, root, mean, var)
    belief, down = {root: up[root]}, {}
    for node in order[1:]:
        par, t = parent[node], tree[node][parent[node]]
        # The parent's belief without this node's own contribution.
        pw, w = 1 / belief[par][1], 1 / (up[node][1] + t)
        rest = np.maximum(pw - w, 1e-12)
        down[node] = ((pw * belief[par][0] - w * up[node][0]) / rest, 1 / rest)
        belief[node] = combine(np.array([up[node][0], down[node][0]]),
                               np.array([up[node][1], down[node][1] + t]))[:2]
    return belief, up, down, parent, order


def tree_loglik(tree, x, v):
    cells = [n for n in tree if isinstance(n, int)]
    root = next(n for n in tree if not isinstance(n, int))
    return upward(tree, root, {c: x[c] for c in cells}, {c: v[c] for c in cells})[3]


def best_length(m1, v1, m2, v2):
    d2, s = (m1 - m2) ** 2, v1 + v2

    def cost(log_t):
        tot = s + np.exp(log_t)
        return (np.log(tot) + d2 / tot).sum()
    res = minimize_scalar(cost, bounds=(np.log(1e-8), np.log(d2.max() + 1e-6)), method="bounded")
    return float(np.exp(res.x)) if res.fun < (np.log(s) + d2 / s).sum() else 0.0


def assign_cells(x, v, belief, n_threads=1, chunk=500):
    """Index of the node where attaching each cell has the highest likelihood."""
    nodes = list(belief)
    bm = np.array([belief[n][0] for n in nodes], dtype=np.float32)
    bv = np.array([belief[n][1] for n in nodes], dtype=np.float32)
    x, v = x.astype(np.float32), v.astype(np.float32)
    out = np.empty(len(x), dtype=int)
    grid = np.concatenate([[0.0], np.geomspace(1e-4, 10, 12)]).astype(np.float32)

    def one_chunk(a):
        xs, vs = x[a:a + chunk], v[a:a + chunk]
        d2 = (xs[:, None, :] - bm[None]) ** 2
        base = vs[:, None, :] + bv[None]
        best = np.full(d2.shape[:2], np.inf, dtype=np.float32)
        for t in grid:
            tot = base + t
            np.minimum(best, (np.log(tot) + d2 / tot).sum(axis=2), out=best)
        out[a:a + chunk] = best.argmin(axis=1)
    with ThreadPoolExecutor(n_threads) as pool:  # numpy releases the GIL here
        list(pool.map(one_chunk, range(0, len(x), chunk)))
    return nodes, out


def split_nodes(tree, order, parent, weight, max_part):
    """Cut edges (as child nodes) so that parts weigh about max_part or less."""
    total, cuts = {}, []
    children = {n: [c for c in tree[n] if c != parent[n]] for n in order}
    for node in reversed(order):
        kids = sorted(children[node], key=lambda c: -total[c])
        w = weight.get(node, 0) + sum(total[c] for c in kids)
        for c in kids:
            if w <= max_part:
                break
            # Small pieces are not worth a Bonsai run of their own.
            if total[c] >= max_part / 8:
                cuts.append(c)
                w -= total[c]
        total[node] = w
    return cuts


# ---- The divide-and-conquer build ----
class ParallelBonsai:
    """run_bonsai(folder, n_procs) must run Bonsai on folder/data and return the tree folder."""

    def __init__(self, x, sd, work_dir, run_bonsai, n_cpus, max_part=300, backbone=500, seed=1):
        self.x, self.v = x, sd ** 2
        self.work_dir, self.run_bonsai = work_dir, run_bonsai
        self.n_cpus, self.max_part, self.backbone = n_cpus, max_part, backbone
        self.rng = np.random.default_rng(seed)
        self.lock = threading.Lock()
        self.counter = 0
        self.runs = []

    def next_id(self):
        with self.lock:
            self.counter += 1
            return self.counter

    def bonsai(self, cells, pseudo, n_procs=1):
        """Bonsai's tree on these cells and pseudo-cells ({name: (mean, variance)})."""
        run_id = self.next_id()
        names = list(cells) + list(pseudo)
        x = np.vstack([self.x[cells]] + [pseudo[p][0][None] for p in pseudo])
        v = np.vstack([self.v[cells]] + [pseudo[p][1][None] for p in pseudo])
        if len(names) <= 3:
            hub = "r%d_hub" % run_id
            m = combine(x, v)[:2]
            tree = {hub: {}}
            for i, n in enumerate(names):
                t = best_length(m[0], m[1], x[i], v[i]) if len(names) > 1 else 0.0
                tree[hub][n], tree[n] = t, {hub: t}
            return tree
        folder = os.path.join(self.work_dir, "run_%d" % run_id)
        data = os.path.join(folder, "data")
        os.makedirs(data)
        np.savetxt(os.path.join(data, "features.txt"), x.T, delimiter="\t", fmt="%.8g")
        np.savetxt(os.path.join(data, "standard_deviations.txt"), np.sqrt(v).T, delimiter="\t", fmt="%.8g")
        with open(os.path.join(data, "cellID.txt"), "w") as f:
            f.write("".join("c%d\n" % i for i in range(len(names))))
        with open(os.path.join(data, "geneID.txt"), "w") as f:
            f.write("".join("m%d\n" % i for i in range(x.shape[1])))
        t0 = time.time()
        tree = self.read_tree(self.run_bonsai(folder, n_procs), names, run_id)
        self.runs.append((len(names), time.time() - t0))
        shutil.rmtree(folder, ignore_errors=True)
        return tree

    @staticmethod
    def read_tree(folder, names, run_id):
        with open(os.path.join(folder, "metadata.json")) as f:
            scale = json.load(f)["geneDiffusionScaling"]  # Bonsai divided the data by sqrt(scale)
        with open(os.path.join(folder, "vertInfo.txt")) as f:
            rows = list(csv.reader(f, delimiter="\t"))[1:]
        cell = {"c%d" % i: n for i, n in enumerate(names)}
        label = {r[0]: cell.get(r[2], "r%d_%s" % (run_id, r[0])) for r in rows}
        tree = {n: {} for n in label.values()}
        with open(os.path.join(folder, "edgeInfo.txt")) as f:
            for a, b, t in csv.reader(f, delimiter="\t"):
                a, b, t = label[a], label[b], float(t) * float(scale)
                tree[a][b] = tree[b][a] = t
        missing = [n for n in names if n not in tree]
        if missing:
            raise RuntimeError("Bonsai's tree lacks %d of %d cells" % (len(missing), len(names)))
        return tree

    def divide(self, cells, pseudo, n_procs, first):
        """Backbone tree on a sample, cut into parts: [(cells, pseudo-cells)]."""
        pick = self.rng.permutation(len(cells))
        # The first backbone has the whole sample to describe, later ones only a part.
        size = self.backbone if first else self.max_part
        core, rest = cells[pick[:size]], cells[pick[size:]]
        tree = self.bonsai([int(c) for c in core], pseudo, n_procs)
        mean = {int(c): self.x[c] for c in core}
        var = {int(c): self.v[c] for c in core}
        for p, (m, v) in pseudo.items():
            mean[p], var[p] = m, v
        root = next(n for n in tree if isinstance(n, str))
        belief, up, down, parent, order = node_beliefs(tree, root, mean, var)
        nodes, where = assign_cells(self.x[rest], self.v[rest], belief,
                                    self.n_cpus if first else 1)
        weight = {n: 1 for n in mean}
        extra = {}
        for c, w in zip(rest, where):
            extra.setdefault(nodes[w], []).append(int(c))
        for n, cs in extra.items():
            weight[n] = weight.get(n, 0) + len(cs)
        cuts = set(split_nodes(tree, order, parent, weight, self.max_part))
        # Every node belongs to the part of its nearest cut edge above it.
        part_of, parts = {}, {}
        for node in order:
            part_of[node] = node if (node in cuts or parent[node] is None) else part_of[parent[node]]
            pc, pp = parts.setdefault(part_of[node], ([], {}))
            if isinstance(node, int):
                pc.append(node)
            elif isinstance(node, tuple):
                pp[node] = pseudo[node]
            pc.extend(extra.get(node, []))
        for node in cuts:
            cut, t = self.next_id(), tree[node][parent[node]]
            parts[part_of[node]][1][("cut", cut, 0)] = down[node]
            parts[part_of[parent[node]]][1][("cut", cut, 1)] = up[node]
        return list(parts.values())

    def build(self):
        """The tree of all cells. Every waiting part is solved as soon as a core is free."""
        done, errors, pending = [], [], [0]
        finished = threading.Event()

        def submit(cells, pseudo, level):
            with self.lock:
                pending[0] += 1
            pool.submit(work, cells, pseudo, level)

        def work(cells, pseudo, level):
            try:
                if errors:
                    return
                if len(cells) <= self.max_part * 1.5 or (level == 0 and len(cells) <= self.backbone):
                    done.append(self.bonsai([int(c) for c in cells], pseudo))
                else:
                    parts = self.divide(np.array(cells), pseudo, min(4, self.n_cpus) if level == 0 else 1, level == 0)
                    # Largest first, so that no long run is left for the end.
                    for pc, pp in sorted(parts, key=lambda p: -len(p[0])):
                        submit(pc, pp, level + 1)
            except Exception as e:  # reported by build()
                errors.append(e)
            finally:
                with self.lock:
                    pending[0] -= 1
                    if pending[0] == 0:
                        finished.set()

        with ThreadPoolExecutor(self.n_cpus) as pool:
            submit(np.arange(len(self.x)), {}, 0)
            finished.wait()
        if errors:
            raise errors[0]
        return self.join(done)

    def join(self, trees):
        tree = {}
        for t in trees:
            tree.update(t)
        ends = {}
        for n in [n for n in tree if isinstance(n, tuple)]:
            (hub, t), = tree.pop(n).items()
            del tree[hub][n]
            ends.setdefault(n[1], []).append((hub, t))
        for (a, ta), (b, tb) in ends.values():
            tree[a][b] = tree[b][a] = min(ta, tb)
        joined = {frozenset((a, b)) for (a, _), (b, _) in ends.values()}
        # Re-optimise the joining edges, given everything on either side of them.
        cells = {n: self.x[n] for n in tree if isinstance(n, int)}
        var = {n: self.v[n] for n in cells}
        root = next(n for n in tree if isinstance(n, str))
        _, up, down, parent, order = node_beliefs(tree, root, cells, var)
        for n in order[1:]:
            if frozenset((n, parent[n])) in joined:
                t = best_length(up[n][0], up[n][1], down[n][0], down[n][1])
                tree[n][parent[n]] = tree[parent[n]][n] = t
        return tidy(tree)


def tidy(tree):
    """Drop internal nodes with one or two neighbours, and give each cell one edge."""
    todo = [n for n in tree if isinstance(n, str)]
    while todo:
        n = todo.pop()
        if n not in tree or len(tree[n]) > 2:
            continue
        nbs = list(tree.pop(n).items())
        for nb, _ in nbs:
            del tree[nb][n]
        if len(nbs) == 2:
            (a, ta), (b, tb) = nbs
            tree[a][b] = tree[b][a] = ta + tb
        elif len(nbs) == 1 and isinstance(nbs[0][0], str):
            todo.append(nbs[0][0])
    return tree


# ---- Output ----
def pick_root(tree):
    return next(n for n in tree if isinstance(n, str))


def write_tree(tree, cell_ids, folder):
    """The files Bonsai writes for a finished tree (the ones CytoGateR reads)."""
    os.makedirs(folder, exist_ok=True)
    parent, order = rooted_order(tree, pick_root(tree))
    index = {n: i for i, n in enumerate(order)}
    name = {n: cell_ids[n] if isinstance(n, int) else "internal_%d" % index[n] for n in order}
    with open(os.path.join(folder, "vertInfo.txt"), "w", newline="") as f:
        w = csv.writer(f, delimiter="\t")
        w.writerow(["vertInd", "nodeInd", "vertName"])
        w.writerows([index[n], index[n], name[n]] for n in order)
    with open(os.path.join(folder, "edgeInfo.txt"), "w", newline="") as f:
        csv.writer(f, delimiter="\t").writerows(
            [index[parent[n]], index[n], repr(tree[n][parent[n]])] for n in order[1:])
    text = {}
    for n in reversed(order):
        kids = [text.pop(c) for c in tree[n] if c != parent[n]]
        text[n] = (("(" + ",".join(kids) + ")") if kids else "") + name[n] + (
            "" if parent[n] is None else ":%r" % tree[n][parent[n]])
    with open(os.path.join(folder, "tree.nwk"), "w") as f:
        f.write(text[order[0]] + ";")
    return name


def equal_angle_rows(tree, name):
    """Equal-angle layout, one row per node: time and memory grow linearly, while
    Bonsai-scout's equal-daylight layout grows with the square of the tree."""
    parent, order = rooted_order(tree, pick_root(tree))
    leaves = {}
    for n in reversed(order):
        kids = [c for c in tree[n] if c != parent[n]]
        leaves[n] = sum(leaves[c] for c in kids) or 1
    start, xy, rows = {order[0]: 0.0}, {}, []
    wedge = 2 * np.pi / leaves[order[0]]
    for n in order:
        p = parent[n]
        t = 0.0 if p is None else tree[n][p]
        if p is None:
            xy[n] = (0.0, 0.0)
        else:
            angle = start[n] + wedge * leaves[n] / 2
            xy[n] = (xy[p][0] + t * np.cos(angle), xy[p][1] + t * np.sin(angle))
        a = start[n]
        kids = [c for c in tree[n] if c != p]
        for c in kids:
            start[c] = a
            a += wedge * leaves[c]
        rows.append({"node_id": name[n], "x": float(xy[n][0]), "y": float(xy[n][1]),
                     "is_leaf": int(not kids), "parent_id": "" if p is None else name[p],
                     "edge_length": float(t)})
    return rows
