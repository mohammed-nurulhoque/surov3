#!/usr/bin/env python3
"""Compare GCC and Clang on the RV32E cores used in the Nangate45 charts."""
import argparse
import csv
import re
import subprocess
from concurrent.futures import ThreadPoolExecutor, as_completed
from pathlib import Path

import machine
from machine import CONFIGS, OUT, ROOT, design_sources, run

CORES = ("pico_e", "pico_e_irq", "pico_ez", "pico_ez_irq", "hazard_e", "hazard_em",
         "ibex_micro", "ibex_em", "cve2_e", "cve2_em", "surov3e_async", "surov3e_mul",
         "ea_fwd", "eab_fwd", "ez_fwd", "ezb_fwd", "ezbt_fwd", *machine.TWO_WIDE)
WORK = OUT / "embench"
PAIRS = ("dhrystone", "coremark")
# No traps or interrupts in these programs. Reuse RTL timings only when both
# control windows match each variant's own gate run. Power remains separate.
TIMING_SOURCE = {"ezbt_fwd": "ezb_fwd", "pico_e_irq": "pico_e", "pico_ez_irq": "pico_ez"}


def tuning(name):
    if name.startswith("hazard_"):
        return "rp2350-hazard3"
    if name.startswith(("ibex", "cve2", "pico_")):
        return "generic"
    return "surov3"


def images(name, compiler):
    base = OUT / "clang" / tuning(name) if compiler == "clang" else OUT / "sw"
    return base / "perf" / CONFIGS[name]


def build(name, compiler):
    w = WORK / name
    w.mkdir(parents=True, exist_ok=True)
    _, flags, _, _, sources = design_sources(w, name, CONFIGS[name])
    run(w / "build.log", "verilator", "--binary", "--timing", "-O3", "-j", "3",
        "-Wno-fatal", "-Wno-lint", "-Wno-style", "-Wno-MULTIDRIVEN", "-Wno-UNOPTFLAT",
        "--top-module", "tb", *flags, "-DEMBENCH", "-Mdir", w / "obj",
        "-o", "Vtb", *sources, "hw/tb/perf_tb.sv")
    for bench in PAIRS:
        measure(name, bench, compiler)
    print(f"{name}: {compiler} controls passed", flush=True)


def measure(name, bench, compiler, collect=False):
    w = WORK / name
    prefix = "clang-" if compiler == "clang" else ""
    path = w / f"{prefix}{bench}.log"
    image = images(name, compiler) / f"{bench}.hex"
    log = path.read_text() if collect else run(path, w / "obj/Vtb", f"+prog={image}")
    windows = re.findall(r"^PERF cycles=(\d+) reads=(\d+) writes=(\d+)$", log, re.M)
    if (len(windows) != 1 or not int(windows[0][0]) or "should be" in log or
            not re.search("^PERF exit=0$", log, re.M)):
        raise RuntimeError(f"Failed benchmark or invalid window: {path}")
    return windows[0]


def collect(kernels, dest):
    # Match both control windows against the gates before accepting RTL cycles.
    if len(kernels) != 19 or len(set(kernels)) != 19:
        raise RuntimeError("Expected all 19 distinct Embench-IoT kernels")
    rows = [["core", "isa", "compiler", "tune", "timing_core", *kernels]]
    with (ROOT / "docs/nangate45.csv").open() as f:
        historical = list(csv.reader(f))
    header = historical[0]
    gates = {"gcc": [], "clang": []}
    hardware = {}
    for name in CORES:
        source = TIMING_SOURCE.get(name, name)
        for compiler, prefix in (("gcc", ""), ("clang", "clang-")):
            if images(source, compiler) != images(name, compiler):
                raise RuntimeError(f"Cannot share timings for different programs: {source}, {name}")
            for row in machine.collect(name, prefix):
                if (row[:2] != [name, CONFIGS[name]] or
                        hardware.setdefault(name, row[2]) != row[2] or
                        measure(source, row[3], compiler, True) != tuple(row[5:8])):
                    raise RuntimeError(f"{name}: {compiler} {row[3]} differs from the gate run")
                gates[compiler].append(row)
            tune = tuning(name) if compiler == "clang" else "default"
            rows.append([name, CONFIGS[name], compiler, tune, source,
                         *(measure(source, k, compiler, True)[0] for k in kernels)])
    # Keep the original order and replace only the remeasured rows.
    archive = {(r[0], r[3]): r for r in historical[1:]}
    archive.update({(r[0], r[3]): r for r in gates["gcc"]})
    for filename, data in (("embench.csv", rows), ("nangate45.csv", [header, *archive.values()]),
                           ("nangate45-clang.csv", [header, *gates["clang"]])):
        with (dest / filename).open("w", newline="") as f:
            csv.writer(f, lineterminator="\n").writerows(data)


def clang_power(name):
    machine.measure(name, images(name, "clang"))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--collect", type=Path, metavar="DIR", help="verify all logs and write the chart CSVs")
    parser.add_argument("--clang", type=Path, help="run Clang instead of GCC")
    parser.add_argument("--power", action="store_true", help="run Clang on machine.py gate models")
    parser.add_argument("--jobs", type=int, default=6)
    parser.add_argument("names", nargs="*", help="default: all chart candidates")
    args = parser.parse_args()
    names = args.names or CORES
    if set(names) - set(CORES) or len(set(names)) != len(names):
        parser.error("expected distinct RV32E chart candidates")
    make = ["make", "-s", "-C", "sw", "MUL_BASE=rv32e", "CM_ITERATIONS=2", "PERF_RUNS=100"]
    kernels = subprocess.check_output([*make, "embench-list"], cwd=ROOT, text=True).split()
    if args.collect:
        if args.names:
            parser.error("collection requires the complete matrix")
        collect(kernels, args.collect)
        return
    compiler = "clang" if args.clang else "gcc"
    if args.power and not args.clang:
        parser.error("--power requires --clang; use machine.py for GCC power")
    if not args.power:
        names = list(dict.fromkeys(TIMING_SOURCE.get(n, n) for n in names))
    groups = {}
    for n in names:
        groups.setdefault(images(n, compiler).parents[1], []).append(n)
    for directory, group in groups.items():
        flags = [f"BUILD={directory}"]
        if args.clang:
            tune = tuning(group[0])
            flags.extend([f"PERF_CLANG={args.clang.resolve()}",
                          "PERF_TUNE=" + (f"-mtune={tune}" if tune != "generic" else "")])
        programs = PAIRS if args.power else (*PAIRS, *kernels)
        targets = sorted({images(n, compiler) / f"{k}.hex" for n in group for k in programs})
        subprocess.run([*make, "-j4", *flags, *targets], cwd=ROOT, check=True)
    if args.power:
        with ThreadPoolExecutor(args.jobs) as pool:
            list(pool.map(clang_power, names))
        return
    with ThreadPoolExecutor(min(2, args.jobs)) as prep, ThreadPoolExecutor(args.jobs) as pool:
        builds = {prep.submit(build, n, compiler): n for n in names}
        runs = {}
        for future in as_completed(builds):
            future.result()
            name = builds[future]
            for k in kernels:
                runs[pool.submit(measure, name, k, compiler)] = (name, k)
        for future in as_completed(runs):
            print(*runs[future], future.result()[0], flush=True)


if __name__ == "__main__":
    main()
