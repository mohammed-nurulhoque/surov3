"""Regenerate the README graphs from the archived Nangate45 runs (stdlib only)."""
import csv
from pathlib import Path
from statistics import geometric_mean

docs = Path(__file__).resolve().parents[2] / "docs"
workloads = [("coremark", "CoreMark", "CoreMark"), ("dhrystone", "Dhrystone", "DMIPS")]
NAND2_X1 = 0.798  # µm², NangateOpenCellLibrary_typical.lib
suro = {
    "surov3e_async": "SuroV3 A", "surov3e_mul": "SuroV3 S+Z",
    "ea_fwd": "SuroV3 A Fwd", "eab_fwd": "SuroV3 A Fwd Bar",
    "ez_fwd": "SuroV3 S+Z Fwd",
    "ezb_fwd": "SuroV3 S+Z Fwd Bar", "ezbt_fwd": "SuroV3 S+Z+T Fwd Bar",
    "w2_local_shared": "SuroV3 2 · Local, shared",
    "w2_both_shared": "SuroV3 2 · Both, shared",
}
labels = {
    **suro,
    "pico_e": "PicoRV32 A", "pico_ez": "PicoRV32 A + Z",
    "pico_e_irq": "PicoRV32 A IRQ", "pico_ez_irq": "PicoRV32 A IRQ + Z",
    "hazard_e": "Hazard3 S", "hazard_em": "Hazard3 S + M",
    "ibex_micro": "Ibex micro A", "ibex_em": "Ibex A + M",
    "cve2_e": "CV32E20 A", "cve2_em": "CV32E20 A + M",
}
no_m_traps = (set(suro) - {"ezbt_fwd"}) | {n for n in labels if n.startswith("pico_")}
compilers = ("gcc", "clang")
area, power, rate, winner, isa, runs = {}, {}, {}, {}, {}, {}
for cc, filename in zip(compilers, ("nangate45.csv", "nangate45-clang.csv")):
    with (docs / filename).open() as f:
        for row in csv.DictReader(f):
            n, b = row["core"], row["workload"]
            if n not in labels:
                continue
            key = (n, b, cc)
            if key in runs or row["isa"] not in ("rv32e", "rv32e_zmmul"):
                raise ValueError(f"Duplicate or invalid measurement: {key}")
            a = float(row["area_um2"]) / (1000 * NAND2_X1)
            if isa.setdefault(n, row["isa"]) != row["isa"] or area.setdefault(n, a) != a:
                raise ValueError(f"Different hardware or ISA between runs: {n}")
            runs[key] = row

for n in labels:
    for b, _, _ in workloads:
        pair = [runs[n, b, cc] for cc in compilers]
        if any(int(r["iterations"]) != (2 if b == "coremark" else 100)
               or int(r["cycles"]) <= 0 or float(r["power_mW_100MHz"]) <= 0 for r in pair):
            raise ValueError(f"Unexpected benchmark window or power: {n} {b}")
        # Take the winning program's power too, never a second independent min.
        cc = min(compilers, key=lambda c: int(runs[n, b, c]["cycles"]))
        winner[n, b] = cc
        row = runs[n, b, cc]
        power[n, b] = float(row["power_mW_100MHz"])
        rate[n, b] = 1e6 * int(row["iterations"]) / int(row["cycles"]) / (1757 if b == "dhrystone" else 1)

# One compiler for the entire suite. Express every result against the same
# 19 reference times; never take a per-kernel minimum, even for the baseline.
cycles = {}
with (docs / "embench.csv").open() as f:
    reader = csv.DictReader(f)
    kernels = reader.fieldnames[reader.fieldnames.index("timing_core") + 1:]
    if len(kernels) != 19 or len(set(kernels)) != 19:
        raise ValueError("Expected the full 19-kernel Embench-IoT suite")
    for row in reader:
        n, cc = row["core"], row["compiler"]
        if (n, cc) in cycles or cc not in compilers or row["isa"] != isa[n]:
            raise ValueError(f"Inconsistent Embench row: {n} {cc}")
        cycles[n, cc] = [int(row[k]) for k in kernels]
        if min(cycles[n, cc]) <= 0:
            raise ValueError(f"Invalid Embench cycles: {n} {cc}")
reference = "ibex_micro"
base = min((cycles[reference, cc] for cc in compilers), key=geometric_mean)
scores = {k: geometric_mean(a/b for a, b in zip(base, values)) for k, values in cycles.items()}
for n in labels:
    cc = max(compilers, key=lambda c: scores[n, c])
    winner[n, "embench"] = cc
    rate[n, "embench"] = scores[n, cc]


def dominated(n, b):
    for q in labels:
        ratios = area[q]/area[n], power[q, b]/power[n, b], rate[n, b]/rate[q, b]
        if (max(ratios) <= 1 and min(ratios) < 1) or (max(ratios) <= 1.05 and min(ratios) < 1/1.05):
            return True
    return False


# Keep the iterative shifters as controls, but plot just the similarly sized
# full-barrel builds. Always retain the matched pair with and without traps.
visible = {n for n in labels if n not in suro or not all(dominated(n, b) for b, _, _ in workloads)}
cores = sorted((visible - {"ea_fwd", "ez_fwd"}) | {"ezb_fwd", "ezbt_fwd"}, key=area.get)
ink, teal, slate, grid = "#152e3b", "#00756b", "#415e7c", "#e3eaef"


def color(n):
    return teal if n in suro else slate


def text(x, y, s, size=15, fill=ink, anchor="start", bold=False):
    svg.append(f'<text x="{x}" y="{y}" font-size="{size}" fill="{fill}" text-anchor="{anchor}" '
               f'font-weight="{700 if bold else 400}">{s}</text>')


def rect(x, y, w, h, fill=grid):
    svg.append(f'<rect x="{x}" y="{y}" width="{w:.2f}" height="{h}" fill="{fill}"/>')


def marker(x, y, own, ring):
    c = teal if own else slate
    if ring:
        svg.append(f'<circle cx="{x}" cy="{y}" r="8" fill="none" stroke="#bf3434" stroke-width="1.8"/>')
    svg.append(f'<circle cx="{x}" cy="{y}" r="4" fill="{c}"/>' if own else
               f'<path d="M{x} {y-5} l5 5 -5 5 -5 -5Z" fill="{c}"/>')


def compiler_name(cc):
    return "Clang" if cc == "clang" else "GCC"


def start(height, title, embench=False):
    svg[:] = [f'<svg xmlns="http://www.w3.org/2000/svg" width="1120" height="{height}" '
              f'viewBox="0 0 1120 {height}" font-family="Arial, sans-serif"><title>{title}</title>']
    rect(0, 0, 1120, height, "#fafcfd")
    text(24, 31, title, 22, bold=True)
    marker(562, 25, True, False)
    text(575, 30, "SuroV3", 16, teal, bold=True)
    marker(675, 25, False, False)
    text(688, 30, "Other cores", 16, slate)
    marker(849, 25, False, True)
    text(865, 30, "No machine-mode traps", 16, "#aa2727")
    rect(24, height-110, 1072, 1)
    text(24, height-87, "A / S = async / sync RF   ·   Z = multiply only   ·   M = multiply + divide   ·   T = traps   ·   IRQ = custom interrupts   ·   Fwd = forwarding   ·   Bar = full barrel", 14)
    text(24, height-63, "SuroV3 2 = two-wide S+Z Bar, one shared multiplier, 64-bit fetch   ·   Local = within-pair forwarding   ·   Both = Local + forwarding to the next pair", 14)
    rule = ("Higher 19-kernel geometric mean per core; one compiler for the whole suite."
            if embench else "Faster binary per core and benchmark; power uses that same binary.")
    text(24, height-39, f"GCC 15.2 vs. Clang 23.1.8, both -O3.  {rule}", 15, slate)
    text(24, height-15, "Nangate45 · core + flop RF only · 64 KiB one-cycle memory outside the core · RV32E or RV32E_Zmmul · simulated, not official scores", 15, slate)


def save(name):
    (docs / f"nangate45-{name}.svg").write_text("\n".join(svg + ["</svg>"]) + "\n")


svg = []
start(634, "RV32E · Performance per MHz vs. core area")
for j, (b, title, unit) in enumerate(workloads):
    left = 60 + 560*j
    step = 0.5 if j == 0 else 0.25
    text(left, 68, f"{unit}/MHz", 18, bold=True)
    choices = {winner[n, b] for n in cores}
    if len(choices) == 1:
        text(left+470, 68, f"{compiler_name(choices.pop())} faster on all {len(cores)} cores", 15, slate, "end")
    for k in range(6):
        y = 455 - k*72
        rect(left, y, 470, 1)
        text(left-10, y+5, f"{k*step:g}", 14, slate, "end")
    for k in range(10, 46, 5):
        text(left+(k-10)*470/35, 479, k, 14, slate, "middle")
    text(left+235, 503, "Core area (kGE)", 16, ink, "middle")
    points = {n: (left+round((area[n]-10)*470/35), 455-round(rate[n, b]*72/step)) for n in cores}
    assert all(left <= x <= left+470 and 95 <= y <= 455 for x,y in points.values())
    # Fan out the clustered points. Coordinates are label starts relative
    # to the panel's left edge, first CoreMark then Dhrystone.
    anchors = {
        "surov3e_async": ((0, 406), (0, 266)),
        "eab_fwd": ((0, 329), (0, 266)),
        "surov3e_mul": ((0, 319), (0, 362)),
        "ezb_fwd": ((0, 271), (60, 289)),
        "ezbt_fwd": ((90, 249), (104, 319)),
        "w2_local_shared": ((19, 164), (0, 241)),
        "w2_both_shared": ((204, 190), (198, 266)),
        "pico_e": ((0, 443), (0, 416)),
        "pico_ez": ((107, 352), (69, 368)),
        "pico_e_irq": ((155, 425), (125, 429)),
        "pico_ez_irq": ((193, 380), (195, 389)),
        "hazard_e": ((135, 289), (24, 138)),
        "hazard_em": ((179, 218), (179, 164)),
        "ibex_micro": ((194, 317), (82, 206)),
        "ibex_em": ((213, 142), (237, 194)),
        "cve2_e": ((302, 340), (230, 245)),
        "cve2_em": ((353, 133), (353, 245)),
    }

    for n, (x, y) in points.items():
        c = color(n)
        a, cy = anchors[n][j]
        end = max(left+a, min(x, left+a+len(labels[n])*7))
        if abs(y-cy) >= 12:
            cy_end = cy + (9 if y > cy else -9)
            end = x + (end-x)*(cy_end-y)/(cy-y)
        else:
            end = left+a-3 if x < left+a else left+a+len(labels[n])*8+3
            cy_end = cy
        svg.append(f'<path d="M{x} {y} L{end:.1f} {cy_end}" stroke="{c}" opacity=".55"/>')
        text(left+a, cy+5, labels[n], 15, c, "start", n in suro)
    # Share an outline for tight clusters without displacing measurements.
    paired = set()
    for group in (("pico_ez", "pico_e_irq"), ("surov3e_async", "eab_fwd"),
                  ("surov3e_mul", "ezb_fwd")):
        members = [n for n in group if n in points]
        if len(members) < 2:
            continue
        xs, ys = zip(*(points[n] for n in members))
        if max(xs)-min(xs) < 18 and max(ys)-min(ys) < 18:
            paired.update(members)
            svg.append(f'<ellipse cx="{(max(xs)+min(xs))/2}" cy="{(max(ys)+min(ys))/2}" '
                       f'rx="{6+(max(xs)-min(xs))/2}" ry="{6+(max(ys)-min(ys))/2}" '
                       'fill="none" stroke="#bf3434" stroke-width="1.8"/>')
    for n, (x, y) in points.items():
        svg.append(f'<g><title>{labels[n]}: {area[n]:.2f} kGE, {rate[n,b]:.3f} {unit}/MHz · {compiler_name(winner[n,b])}</title>')
        if n in paired:
            svg.append(f'<g transform="translate({x} {y}) scale(.55)">')
            marker(0, 0, n in suro, False)
            svg.append('</g>')
        else:
            marker(x, y, n in suro, n in no_m_traps)
        svg.append('</g>')
save("area")

start(237+25*len(cores), "RV32E · Power and efficiency at 100 MHz")
text(24, 95, "Core · by area", 16, bold=True)
for j, (b, title, unit) in enumerate(workloads):
    x = 264+428*j
    choices = {winner[n, b] for n in cores}
    suffix = f" · {compiler_name(choices.pop())}" if len(choices) == 1 else ""
    text(x, 67, title + suffix, 18, bold=True)
    for k, label in enumerate(("Power (mW) ↓", f"{unit}/mW ↑")):
        xx = x+206*k
        text(xx, 95, label, 16)
        values = [100*rate[n, b]/power[n, b] if k else power[n, b] for n in cores]
        for i, (n, v) in enumerate(zip(cores, values)):
            y = 123+i*25
            if j == k == 0:
                marker(31, y-5, n in suro, n in no_m_traps)
                text(49, y, labels[n], 16, color(n), bold=n in suro)
            rect(xx, y-11, 135, 10)
            rect(xx, y-11, 135*v/max(values), 10, color(n))
            text(xx+190, y, f"{v:.1f}" if k else f"{v:.3f}", 15, ink, "end")
save("power")

start(240+26*len(cores), "RV32E · Embench-IoT 1.0 geomean", embench=True)
text(24, 63, "Relative throughput at equal clock speed. Ibex micro = 1.00× in both bar columns. Higher is better.", 17)
for x, label in ((24, "Core · by area"), (314, "kGE"), (409, "GCC"), (498, "Clang"),
                 (529, "Best geomean"), (827, "Relative throughput per kGE")):
    text(x, 95, label, 16, anchor="end" if 300 <= x <= 500 else "start", bold=True)
best = {n: rate[n, "embench"] for n in cores}
density = {n: best[n]*area[reference]/area[n] for n in cores}
for i, n in enumerate(cores):
    y = 125+i*26
    marker(31, y-5, n in suro, n in no_m_traps)
    text(49, y, labels[n], 16, color(n), bold=n in suro)
    text(314, y, f"{area[n]:.2f}", 15, ink, "end")
    for x, cc in zip((409, 498), compilers):
        selected = winner[n, "embench"] == cc
        text(x, y, f"{scores[n,cc]:.3f}×", 15, ink if selected else slate, "end", selected)
    for x, values in ((529, best), (827, density)):
        scale = 194/max(values.values())
        rect(x, y-12, 194, 11)
        rect(x, y-12, scale*values[n], 11, color(n))
        rect(x+scale, y-15, 1.5, 17, ink)
        text(x+265, y, f"{values[n]:.3f}×", 15, ink, "end")
save("embench")
