"""Regenerate the README graphs from the archived Nangate45 runs (stdlib only)."""
import csv
from pathlib import Path

docs = Path(__file__).resolve().parents[2] / "docs"
workloads = [("coremark", "CoreMark", "iter/s"), ("dhrystone", "Dhrystone", "DMIPS")]
labels = {
    "surov3e_async": "E async", "surov3e_sync": "E sync", "surov3e_mul": "E sync + Z",
    "surov3_async": "I async", "surov3_dp_async": "I dual", "surov3_machine": "I dual + traps",
    "im": "I async + Z", "idm": "I dual + Z", "ism": "I sync + Z",
    "picorv32": "PicoRV32 I", "picoe": "PicoRV32 E", "serv": "SERV", "qerv": "QERV",
    "femtorv32": "FemtoRV32", "vexriscv": "VexRiscv min", "ibex": "Ibex",
    "hazard": "Hazard3 I", "hazarde": "Hazard3 E", "hazardm": "Hazard3 IM", "hazardem": "Hazard3 EM",
}
suro = {n for n in labels if n.startswith("surov3")} | {"im", "idm", "ism"}
area, power, rate = {}, {}, {}
with (docs / "nangate45.csv").open() as f:
    for row in csv.DictReader(f):
        n, b = row["core"], row["workload"]
        area[n] = int(row["area_um2"])
        power[n, b] = float(row["power_mW_100MHz"])
        rate[n, b] = 1e8 * int(row["iterations"]) / int(row["cycles"]) / (1757 if b == "dhrystone" else 1)


def dominated(n, b):
    for q in labels:
        ratios = area[q]/area[n], power[q, b]/power[n, b], rate[n, b]/rate[q, b]
        if (max(ratios) <= 1 and min(ratios) < 1) or (max(ratios) <= 1.05 and min(ratios) < 1/1.05):
            return True
    return False


cores = sorted((n for n in labels if n not in suro or not all(dominated(n, b) for b, _, _ in workloads)),
               key=area.get)
ink, teal, slate, grid = "#152e3b", "#00756b", "#415e7c", "#e3eaef"


def color(n):
    return teal if n in suro else slate


def text(x, y, s, size=15, fill=ink, anchor="start", bold=False):
    svg.append(f'<text x="{x}" y="{y}" font-size="{size}" fill="{fill}" text-anchor="{anchor}" '
               f'font-weight="{700 if bold else 400}">{s}</text>')


def rect(x, y, w, h, fill=grid):
    svg.append(f'<rect x="{x}" y="{y}" width="{w:.2f}" height="{h}" fill="{fill}"/>')


def start(height, title):
    svg[:] = [f'<svg xmlns="http://www.w3.org/2000/svg" width="1120" height="{height}" '
              f'viewBox="0 0 1120 {height}" font-family="Arial, sans-serif"><title>{title}</title>']
    rect(0, 0, 1120, height, "#fafcfd")
    text(24, 31, title, 22, bold=True)
    text(710, 30, "● SuroV3", 16, teal, bold=True)
    text(812, 30, "◆ Other cores", 16, slate)
    text(1096, 30, "Z = Zmmul", 16, ink, "end")
    text(24, height-14, "Nangate45 · 100 MHz · core + RF, no RAM · mixed binaries · short simulations · SuroV3 414848e · 20 Dec 2026", 15, slate)


def save(name):
    (docs / f"nangate45-{name}.svg").write_text("\n".join(svg + ["</svg>"]) + "\n")


svg = []
start(466, "Throughput vs. cell area")
for j, (b, title, unit) in enumerate(workloads):
    left = 60 + 560*j
    step = 40 if j == 0 else 32
    text(left, 68, f"{title} ({unit})", 18, bold=True)
    for k in range(5):
        y = 383 - k*73
        rect(left, y, 470, 1)
        text(left-10, y+5, k*step, 14, slate, "end")
    for k in range(8, 27, 3):
        text(left+(k-8)*26, 408, k, 14, slate, "middle")
    text(left+235, 430, "Cell area (10³ µm²)", 16, ink, "middle")
    points = {n: (left+round((area[n]/1000-8)*26), 383-round(rate[n, b]*73/step)) for n in cores}
    boxes = [(x-6, x+6, y) for x, y in points.values()]

    def position(x, y, width):
        for dy in (0, -19, 19, -38, 38, -57, 57, -76, 76):
            for dx in (12, -12-width):
                a, z, cy = x+dx, x+dx+width, y+dy
                if a < left-2 or z > left+485 or not 85 <= cy <= 385:
                    continue
                if all(z+3 < l or a > r+3 or abs(cy-h) >= 18 for l, r, h in boxes):
                    boxes.append((a, z, cy))
                    return a, cy
        raise ValueError("no free label position")

    for n, (x, y) in points.items():
        c = color(n)
        width = len(labels[n])*8
        a, cy = position(x, y, width)
        end = a if a > x else a+width
        svg.append(f'<path d="M{x} {y} L{end} {cy}" stroke="{c}" opacity=".55"/>')
        svg.append(f'<circle cx="{x}" cy="{y}" r="5" fill="{c}"/>' if n in suro else
                   f'<path d="M{x} {y-6} l6 6 -6 6 -6 -6Z" fill="{c}"/>')
        text(end, cy+5, labels[n], 15, c, "start" if a > x else "end", n in suro)
save("area")

start(148+25*len(cores), "Power and throughput per milliwatt")
text(24, 95, "Core · by area", 16, bold=True)
for j, (b, title, unit) in enumerate(workloads):
    x = 185+465*j
    text(x, 67, title, 18, bold=True)
    for k, label in enumerate(("Power (mW) ↓", f"Efficiency ({unit}/mW) ↑")):
        xx = x+215*k
        text(xx, 95, label, 16)
        values = [rate[n, b]/power[n, b] if k else power[n, b] for n in cores]
        for i, (n, v) in enumerate(zip(cores, values)):
            y = 123+i*25
            if j == k == 0:
                text(24, y, labels[n], 16, color(n), bold=n in suro)
            rect(xx, y-11, 145, 10)
            rect(xx, y-11, 145*v/max(values), 10, color(n))
            text(xx+197, y, f"{v:.1f}" if k else f"{v:.3f}", 15, ink, "end")
save("power")
