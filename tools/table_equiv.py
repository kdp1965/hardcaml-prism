#!/usr/bin/env python3
"""Cycle-accurate equivalence of two compiled PRISM tables (.py files).

    python3 tools/table_equiv.py tinyqv32.cfg a.py b.py

Decodes both tables with the cfg's STEW layout and runs the two as the
PRISM core would, side by side, from state 0: for every reachable pair of
machine states (state index plus the loop_si / loop_valid registers of the
auto-increment mechanism) and every vector of the inputs either current row
selects, both must produce the same next state, output word and cond_out
bits.  Encodings may differ (inc vs an always-true tree, mux order, LUT
don't-care bits); behaviour may not.  Also compares CFG0 and PINMUX.
"""
import itertools
import re
import sys


def parse_cfg(text):
    text = "\n".join(l.split("#", 1)[0] for l in text.splitlines())
    muxes = dict(re.findall(r"(\w+)\s*:\s*(\d+)", re.search(r"muxes\s*:\s*\{([^}]*)\}", text).group(1)))
    wiremap = {int(a): int(b) for a, b in re.findall(r"\[\s*(\d+)\s*,\s*(\d+)\s*\]", text[text.index("wiremap"):text.index("decision-tree")])}
    dt = text[text.index("decision-tree"):text.index("stew")]
    comps = []
    for kind in ("static-components", "conditional-components"):
        body = dt[dt.index(kind):]
        body = body[:body.index("]")]
        comps.append([(int(sz), int(off)) for sz, off in re.findall(r"size\s*:\s*(\d+)\s*,\s*offset\s*:\s*(\d+)", body)])
    stew = text[text.index("stew"):]
    size = int(re.search(r"size\s*:\s*(\d+)", stew).group(1))
    count = int(re.search(r"count\s*:\s*(\d+)", stew).group(1))
    items = []
    for m in re.finditer(r"\{\s*type\s*:\s*\"(\w+)\"([^}]*)\}", stew[stew.index("items"):]):
        typ, body = m.group(1), m.group(2)
        bits = re.search(r"bits\s*:\s*\[([^\]]*)\]", body)
        if bits:
            pos = [int(x) for x in bits.group(1).replace(",", " ").split()]
        else:
            off = int(re.search(r"offset\s*:\s*(\d+)", body).group(1))
            n = int(re.search(r"size\s*:\s*(\d+)", body).group(1))
            pos = list(range(off, off + n))
        items.append((typ, pos))
    mux_count = int(muxes["count"])
    for w in range(max(o + s for s, o in comps[0] + comps[1])):
        wiremap.setdefault(w, w if w < mux_count else None)
    return dict(size=size, count=count, mux_size=int(muxes["size"]), mux_count=mux_count,
                unused=int(muxes.get("unused", 0)), wiremap=wiremap, trees=comps[0], conds=comps[1], items=items)


def load_py(path):
    ns = {}
    exec(open(path).read(), ns)
    name = [k for k in ns if isinstance(ns[k], list) and not k.startswith("_")][0]
    return name, ns[name], ns.get(name + "_ctrlReg"), ns.get(name + "_pinmuxReg")


def rows_of(cfg, words):
    wpr = cfg["size"] // 32
    n = len(words) // wpr
    rows = []
    for r in range(n):
        chunk = words[(n - 1 - r) * wpr:(n - r) * wpr]        # highest state first in the file
        v = 0
        for w in chunk:
            v = (v << 32) | w
        rows.append(v)
    return rows


def field(v, pos):
    return sum(((v >> p) & 1) << i for i, p in enumerate(pos))


def decode(cfg, v):
    d = {"out": [], "lut": [], "jmp": []}
    for typ, pos in cfg["items"]:
        x = field(v, pos)
        if typ == "inc":
            d["inc"] = x
        elif typ == "mux":
            d["mux"] = [(x >> (m * cfg["mux_size"])) & ((1 << cfg["mux_size"]) - 1) for m in range(cfg["mux_count"])]
        elif typ == "jmp":
            d["jmp"].append(x)
        elif typ == "out":
            d["out"].append(x)
        elif typ == "cfg":
            d["lut"].append(x)
    return d


def step(cfg, rows, ms, inputs):
    """One clock of the core: ms = (si, loop_valid, loop_si) -> (ms', out, conds)."""
    si, lv, ls = ms
    d = rows[si]
    muxv = [inputs.get(k, 0) for k in d["mux"]]
    def lut(comp_i, size, off):
        idx = 0
        for i in range(size):
            idx |= muxv[cfg["wiremap"][off + i]] << i
        return (d["lut"][comp_i] >> idx) & 1
    nt = len(cfg["trees"])
    for t, (size, off) in enumerate(cfg["trees"]):
        if lut(t, size, off):
            return (d["jmp"][t], 0, ls), d["out"][t], tuple(lut(nt + c, sz, o) for c, (sz, o) in enumerate(cfg["conds"]))
    conds = tuple(lut(nt + c, sz, o) for c, (sz, o) in enumerate(cfg["conds"]))
    out = d["out"][nt]
    if d["inc"]:
        nxt = (si + 1) % cfg["count"]
        if not lv:
            lv, ls = 1, si
        return (nxt, lv, ls), out, conds
    if lv:
        return (ls, lv, ls), out, conds
    return (si, lv, ls), out, conds


def main():
    cfg = parse_cfg(open(sys.argv[1]).read())
    na, wa, ca, pa = load_py(sys.argv[2])
    nb, wb, cb, pb = load_py(sys.argv[3])
    ra = [decode(cfg, v) for v in rows_of(cfg, wa)]
    rb = [decode(cfg, v) for v in rows_of(cfg, wb)]
    bad = 0
    if ca != cb:
        print("CFG0 differs: 0x%08x vs 0x%08x" % (ca, cb)); bad += 1
    if pa != pb:
        print("PINMUX differs: 0x%06x vs 0x%06x" % (pa, pb)); bad += 1
    if len(ra) != len(rb):
        print("row counts differ: %d vs %d" % (len(ra), len(rb))); bad += 1
    start = ((0, 0, 0), (0, 0, 0))
    seen = {start}
    todo = [start]
    reported = set()
    while todo:
        A, B = todo.pop()
        ins = sorted(set(ra[A[0]]["mux"] + rb[B[0]]["mux"]))
        for bits in itertools.product((0, 1), repeat=len(ins)):
            inp = dict(zip(ins, bits))
            A2, oa, ca_ = step(cfg, ra, A, inp)
            B2, ob, cb_ = step(cfg, rb, B, inp)
            if A2[0] != B2[0] or oa != ob or ca_ != cb_:
                k = (A[0], B[0])
                if k not in reported:
                    reported.add(k)
                    bad += 1
                    print("state %d (loop %s) vs state %d (loop %s), inputs %s: A -> state %d out %06x cond %s, B -> state %d out %06x cond %s" %
                          (A[0], A[1:], B[0], B[1:], inp, A2[0], oa, ca_, B2[0], ob, cb_))
                continue
            if (A2, B2) not in seen:
                seen.add((A2, B2))
                todo.append((A2, B2))
    print("%d reachable state pairs explored" % len(seen))
    print("EQUIVALENT" if bad == 0 else "%d differences" % bad)
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
