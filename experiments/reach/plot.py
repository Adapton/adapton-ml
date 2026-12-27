"""Tables and plots from reach.exe bench's CSVs. Only the Python standard library is needed.

    python3 experiments/reach/plot.py DIR      reads DIR/times.csv and DIR/counts.csv,
                                               writes DIR/results.md and DIR/{crossover,counts}-{local,worst}.svg
"""
import csv, statistics, sys
from collections import defaultdict
from pathlib import Path

d = Path(sys.argv[1])
times = list(csv.DictReader((d / "times.csv").open()))
counts = list(csv.DictReader((d / "counts.csv").open()))
strategies = ["naive", "indexed", "adapton", "standing"]
colors = {"naive": "#c2410c", "indexed": "#b7791f", "adapton": "#3874d6", "standing": "#173a80"}
dash = {"naive": ' stroke-dasharray="9 6"', "indexed": ' stroke-dasharray="3 4"', "adapton": "", "standing": ""}
STYLE = """<style>
svg { --paper:#ffffff; --ink:#1f2328; --line:#e3e0d8; }
@media (prefers-color-scheme:dark) { svg { --paper:#0d1117; --ink:#e6edf3; --line:#30363d; } }
text { font:15px system-ui,sans-serif; fill:var(--ink) } .grid { stroke:var(--line) } .axis { stroke:var(--ink) }
</style>"""

# med[w][n][s][e]: median microseconds of edit e over rounds
med = defaultdict(lambda: defaultdict(lambda: defaultdict(dict)))
raw = defaultdict(list)
for r in times:
    raw[r["workload"], int(r["size"]), r["strategy"], int(r["edit"])].append(float(r["us"]))
for (w, n, s, e), v in raw.items():
    med[w][n][s][e] = statistics.median(v)
tile = {int(r["size"]): int(r["tile"]) for r in times}
K = max(int(r["edit"]) for r in times)
rounds = max(int(r["round"]) for r in times)


def cumulative(w, n, s):
    out, acc = [], 0.0
    for e in range(K + 1):
        acc += med[w][n][s][e]
        out.append(acc)
    return out


def crossover(w, n, s):
    a, b = cumulative(w, n, s), cumulative(w, n, "indexed")
    for e in range(K + 1):
        if all(a[i] < b[i] for i in range(e, K + 1)):
            return str(e)
    return "never"


def per_edit(w, n, s):
    return statistics.mean(med[w][n][s][e] for e in range(1, K + 1))


cnt = defaultdict(lambda: defaultdict(list))
for r in counts:
    if int(r["edit"]) > 0:
        cnt[r["workload"], int(r["size"]), r["strategy"]]["rows"].append(r)


def mean_count(w, n, s, f):
    rows = cnt[w, n, s]["rows"]
    return statistics.mean(int(r[f]) for r in rows) if rows else 0


def crossover_svg(w, sizes):
    W, H, cols = 960, 300 * ((len(sizes) + 1) // 2) + 60, 2
    svg = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W}" height="{H}">',
           f"<title>Cumulative time over {K} edits, {w} workload</title>", STYLE,
           f'<rect width="{W}" height="{H}" fill="var(--paper)"/>']
    x0 = 20
    for s in strategies:
        svg.append(f'<path stroke="{colors[s]}" stroke-width="3"{dash[s]} d="M{x0} 24h30"/><text x="{x0+36}" y="29">{s}</text>')
        x0 += 140
    svg.append(f'<text x="{W-20}" y="29" text-anchor="end">cumulative ms vs edits, K={K}, median of {rounds}</text>')
    for p, n in enumerate(sizes):
        ox, oy, pw, ph = 70 + (p % cols) * 470, 60 + (p // cols) * 300, 380, 220
        series = {s: [v / 1000 for v in cumulative(w, n, s)] for s in strategies}
        top = max(max(v) for s, v in series.items() if s != "naive") * 1.1 or 1
        svg.append(f'<text x="{ox}" y="{oy}" style="font-weight:600">{n}x{n}, tile {tile[n]}</text>')
        for i in range(5):
            y = oy + 20 + ph - ph * i / 4
            svg.append(f'<path class="grid" d="M{ox} {y:.1f}h{pw}"/><text x="{ox-6}" y="{y+5:.1f}" text-anchor="end">{top*i/4:.3g}</text>')
        svg.append(f'<path class="axis" fill="none" d="M{ox} {oy+20}V{oy+20+ph}H{ox+pw}"/>')
        for e in range(0, K + 1, max(1, K // 4)):
            svg.append(f'<text x="{ox + pw*e/K:.1f}" y="{oy+ph+40}" text-anchor="middle">{e}</text>')
        for s, v in series.items():
            pts = " ".join(f"{ox + pw*e/K:.1f},{oy + 20 + ph - ph*min(y, top*1.05)/top:.1f}" for e, y in enumerate(v))
            svg.append(f'<polyline fill="none" stroke="{colors[s]}" stroke-width="2.5"{dash[s]} points="{pts}"/>')
        if series["naive"][-1] > top:
            svg.append(f'<text x="{ox+pw}" y="{oy+14}" text-anchor="end" fill="{colors["naive"]}">naive off scale: {series["naive"][-1]:.3g} ms</text>')
    svg.append("</svg>")
    (d / f"crossover-{w}.svg").write_text("\n".join(svg) + "\n")


def counts_svg(w, sizes):
    parts = [("reevaluations", "#3874d6", "reevaluated"), ("misses", "#82b9ef", "created (misses)"),
             ("signals", "#d97706", "dirtied (edge signals)"), ("reuses", "#9ca3af", "clean (reuses)")]
    W, H = 960, 420
    svg = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W}" height="{H}">',
           f"<title>Adapton counts per edit, {w} workload</title>", STYLE,
           f'<rect width="{W}" height="{H}" fill="var(--paper)"/>']
    x0 = 20
    for f, c, label in parts:
        svg.append(f'<rect x="{x0}" y="14" width="16" height="16" fill="{c}"/><text x="{x0+22}" y="28">{label}</text>')
        x0 += 210
    data = {n: [mean_count(w, n, "adapton", f) for f, _, _ in parts] for n in sizes}
    top = max(sum(v) for v in data.values()) * 1.1 or 1
    ox, oy, ph, pw = 90, 60, 300, 820
    for i in range(5):
        y = oy + ph - ph * i / 4
        svg.append(f'<path class="grid" d="M{ox} {y:.1f}h{pw}"/><text x="{ox-6}" y="{y+5:.1f}" text-anchor="end">{top*i/4:.4g}</text>')
    svg.append(f'<text transform="translate(22 {oy+ph/2}) rotate(-90)" text-anchor="middle">mean count per edit (K={K})</text>')
    bw = pw / len(sizes)
    for j, n in enumerate(sizes):
        x, y = ox + bw * j + bw * 0.25, oy + ph
        for (f, c, _), v in zip(parts, data[n]):
            h = ph * v / top
            y -= h
            svg.append(f'<rect x="{x:.1f}" y="{y:.1f}" width="{bw*0.5:.1f}" height="{h:.1f}" fill="{c}"><title>{n}x{n} {f}: {v:.1f}</title></rect>')
        svg.append(f'<text x="{x+bw*0.25:.1f}" y="{oy+ph+22}" text-anchor="middle">{n}x{n} ({n*n} squares)</text>')
        svg.append(f'<text x="{x+bw*0.25:.1f}" y="{y-6:.1f}" text-anchor="middle">{sum(data[n]):.0f}</text>')
    svg.append(f'<path class="axis" fill="none" d="M{ox} {oy}V{oy+ph}H{ox+pw}"/></svg>')
    (d / f"counts-{w}.svg").write_text("\n".join(svg) + "\n")


out = []
for w in ["local", "worst"]:
    sizes = sorted(med[w])
    crossover_svg(w, sizes)
    counts_svg(w, sizes)
    out.append(f"### {w}: K={K} edits, median of {rounds} rounds\n")
    out.append("| Board | Tile | naive µs/edit | indexed µs/edit | adapton µs/edit | standing µs/edit | adapton first build µs | indexed vs adapton | crossover (adapton) | crossover (standing) |")
    out.append("|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|")
    for n in sizes:
        pe = {s: per_edit(w, n, s) for s in strategies}
        out.append(f"| {n}² | {tile[n]} | {pe['naive']:.1f} | {pe['indexed']:.1f} | {pe['adapton']:.1f} | {pe['standing']:.1f} | "
                   f"{med[w][n]['adapton'][0]:.1f} | {pe['indexed']/pe['adapton']:.2f}× | {crossover(w, n, 'adapton')} | {crossover(w, n, 'standing')} |")
    out.append("\nMean counts per edit (edits 1..K):\n")
    out.append("| Board | naive steps | indexed steps | adapton forces | reevaluated | created | dirtied | clean | standing evaluations |")
    out.append("|---|---:|---:|---:|---:|---:|---:|---:|---:|")
    for n in sizes:
        m = lambda s, f: mean_count(w, n, s, f)
        out.append(f"| {n}² | {m('naive','steps'):.0f} | {m('indexed','steps'):.0f} | {m('adapton','forces'):.1f} | "
                   f"{m('adapton','reevaluations'):.1f} | {m('adapton','misses'):.1f} | {m('adapton','signals'):.1f} | "
                   f"{m('adapton','reuses'):.1f} | {m('standing','evaluations'):.1f} |")
    out.append("")
(d / "results.md").write_text("\n".join(out))
print("\n".join(out))
