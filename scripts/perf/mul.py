#!/usr/bin/env python3
"""Compare software multiply and Zmmul on the single-issue RV32 perf bench.

source env.sh && scripts/fetch-deps.sh --embench && python3 scripts/perf/mul.py
"""
import argparse
import csv
import re
import subprocess
from collections import Counter
from pathlib import Path
from statistics import geometric_mean

ROOT = Path(__file__).resolve().parents[2]
OPS = ("mul", "mulh", "mulhsu", "mulhu")
MASK = (1 << 32) - 1


def simulator(out, isa, zmmul):
    out.mkdir(parents=True, exist_ok=True)
    gen = ["scripts/sim.sh", "--main=surov3.Surov3CoreVerilog",
           f"--regCount={16 if isa == 'rv32e' else 32}", "--counters=false",
           "--x0Guard=true", "--resetVector=0", "--rvfi=true",
           f"--zmmul={str(zmmul).lower()}", f"--out={out}"]
    build = ["verilator", "--binary", "--timing", "-O3", "-j", "6", "-Wno-fatal",
             "-Wno-lint", "-Wno-style", "-Wno-MULTIDRIVEN", "-Wno-UNOPTFLAT",
             "--top-module", "tb", "-DCORE_SUROV3", "-DPROFILE_MUL", "-Mdir",
             out / "obj", "-o", "Vtb", "hw/tb/perf_tb.sv", out / "Surov3_RF_Top.v"]
    with (out / "build.log").open("w") as log:
        for cmd in (gen, build):
            if subprocess.run(cmd, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT).returncode:
                raise SystemExit(f"{cmd[0]} failed: see {log.name}")
    return out / "obj/Vtb"


def signed(x):
    return x - (1 << 32) if x >> 31 else x


def width(x):
    """Minimum signed two's-complement width, including the sign bit."""
    return (x if x >= 0 else ~x).bit_length() + 1


def simulate(exe, image):
    run = subprocess.run([exe, f"+prog={image}"], stdout=subprocess.PIPE,
                         stderr=subprocess.STDOUT, text=True, cwd=ROOT)
    log = run.stdout
    cycles = re.findall(r"^PERF cycles=(\d+)", log, re.M)
    retired = re.findall(r"^PERF retired=(\d+)", log, re.M)
    if (run.returncode or len(cycles) != 1 or len(retired) != 1 or
            int(cycles[0]) == 0 or int(retired[0]) == 0 or
            not re.search(r"^PERF exit=0$", log, re.M)):
        raise RuntimeError(f"{image}: failed or missing markers\n{log[-800:]}")
    if image.stem == "coremark":
        # Short simulation, not a reportable CoreMark score. Check the 2-iteration CRCs.
        crcs = ("seedcrc", "crclist", "crcmatrix", "crcstate", "crcfinal")
        values = ("e9f5", "e714", "1fd7", "8e3a", "72be")
        if "should be" in log or any(not re.search(rf"{k}\s*:\s*0x{v}\b", log)
                                     for k, v in zip(crcs, values)):
            raise RuntimeError(f"{image}: CoreMark CRC mismatch\n{log[-800:]}")

    hist = Counter()
    counts = dict.fromkeys((*OPS, "mul_cycles", "rs1_zero", "rs2_zero", "rs1_s16",
                            "rs2_s16", "either_s16", "pairs_lo_hi", "pairs_hi_lo"), 0)
    previous = None
    for line in log.splitlines():
        if not line.startswith("MUL "):
            continue
        _, index, latency, insn, a, b, rd = line.split()
        index, latency = int(index), int(latency)
        insn, a, b, rd = (int(x, 16) for x in (insn, a, b, rd))
        op = (insn >> 12) & 7
        dest, rs1, rs2 = (insn >> 7) & 31, (insn >> 15) & 31, (insn >> 20) & 31
        x, y = signed(a), signed(b)
        product = (x if op in (1, 2) else a) * (y if op == 1 else b)
        expected = (product >> (32 if op else 0)) & MASK if dest else 0
        if rd != expected:
            raise RuntimeError(f"{image}: {line}, expected {expected:08x}")
        wx, wy = width(x), width(y)
        expected_cycles = 11 if op == 0 and wx <= 16 else 19 + int(op == 3 and x < 0)
        if latency != expected_cycles:
            raise RuntimeError(f"{image}: {line}, expected {expected_cycles} cycles")
        hist[OPS[op], wx, wy, latency] += 1
        counts[OPS[op]] += 1
        counts["mul_cycles"] += latency
        if op == 0:  # Only low-word products can take the checkpoint.
            counts["rs1_zero"] += a == 0
            counts["rs2_zero"] += b == 0
            counts["rs1_s16"] += wx <= 16
            counts["rs2_s16"] += wy <= 16
            counts["either_s16"] += min(wx, wy) <= 16
        # Adjacent low/high operations with the same ordered, unmodified sources.
        if previous == (index - 1, rs1, rs2, not bool(op)):
            counts["pairs_lo_hi" if op else "pairs_hi_lo"] += 1
        previous = (index, rs1, rs2, bool(op)) if not dest or dest not in (rs1, rs2) else None
    return dict(cycles=int(cycles[0]), retired=int(retired[0]), **counts), hist


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--isa", default="rv32e", choices=("rv32e", "rv32i"))
    isa = ap.parse_args().isa
    if not (ROOT / "third_party/embench-iot/support/main.c").exists():
        ap.error("run scripts/fetch-deps.sh --embench first")
    out = ROOT / "build/mul" / isa
    make = ["make", "-s", "-C", "sw", f"BUILD={out}/sw", f"MUL_BASE={isa}",
            "CM_ITERATIONS=2", "PERF_RUNS=100"]
    subprocess.run(make + ["-B", "-j", "6", "mulbench"], check=True, cwd=ROOT)
    kernels = subprocess.check_output(make + ["mulbench-list"], text=True, cwd=ROOT).split()
    base = simulator(out / "base", isa, False)
    hw = simulator(out / "zmmul", isa, True)
    programs = out / "sw/perf"
    rows = []
    rs1_bits = Counter()
    with (out / "widths.csv").open("w", newline="") as f:
        widths = csv.writer(f)
        widths.writerow(("kernel", "op", "rs1_signed_bits", "rs2_signed_bits", "cycles", "count"))
        for k in kernels:
            sw, sw_hist = simulate(base, programs / isa / f"{k}.hex")
            if sw_hist:
                raise RuntimeError(f"{k}: software control contains multiply instructions")
            stats, hist = simulate(hw, programs / (isa + "_zmmul") / f"{k}.hex")
            rows.append(dict(kernel=k, sw_cycles=sw["cycles"], sw_retired=sw["retired"], **stats))
            for key, count in sorted(hist.items()):
                widths.writerow((k, *key, count))
                if key[0] == "mul":
                    rs1_bits[key[1]] += count
            print(f"{k:16} {sw['cycles']:9} -> {stats['cycles']:9} cycles  "
                  f"{sw['cycles']/stats['cycles']:.3f}x  "
                  f"rs1 fits signed 16: {stats['rs1_s16']}/{stats['mul']} MUL", flush=True)
    with (out / "profile.csv").open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=rows[0].keys())
        writer.writeheader()
        writer.writerows(rows)
    speedup = geometric_mean(r["sw_cycles"] / r["cycles"] for r in rows)
    total = sum(rs1_bits.values())
    if not total:
        raise RuntimeError("No MUL observed: check the toolchain and RVFI trace")
    for width in (8, 12, 14, 16, 18, 24, 32):
        fits = sum(n for w, n in rs1_bits.items() if w <= width)
        print(f"MUL rs1 fits signed {width:2}: {fits:8}/{total} ({fits/total:.2%})")
    print(f"Equal-clock geometric mean: {speedup:.3f}x. Results: {out}/{{profile,widths}}.csv")


if __name__ == "__main__":
    main()
