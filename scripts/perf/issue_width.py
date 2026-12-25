#!/usr/bin/env python3
"""Compare the two-wide forwarding and sharing switches on identical RV32E binaries."""
import argparse
import csv
import subprocess
from concurrent.futures import ThreadPoolExecutor
from functools import partial
from itertools import product
from pathlib import Path
from statistics import geometric_mean

from machine import ROOT, run, window

OUT = ROOT / "build/perf/issue-width"
CONTROLS = ("coremark", "dhrystone")


def variants():
    switches = ("forward", "groupForward", "sharedMul")
    for config in product((False, True), repeat=len(switches)):
        flags = [key for key, enabled in zip(switches, config) if enabled]
        yield "-".join(["w2", *flags]), 2, flags
    yield "w1", 1, []
    yield "w1-forward", 1, ["forward"]
    yield "w4", 4, []


def measure(work, compiler, image, bench):
    path = work / compiler / bench
    path.mkdir(parents=True, exist_ok=True)
    run(path / "verify.log", work / "obj/Vtb", f"+prog={image}/{bench}.hex")
    return int(window(path, bench, "verify")[0])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--clang", type=Path, help="also test SuroV3-tuned Clang")
    parser.add_argument("--quick", action="store_true", help="skip the 19 Embench kernels")
    args = parser.parse_args()
    make = ["make", "-s", "-C", "sw", "MUL_BASE=rv32e", "CM_ITERATIONS=2", "PERF_RUNS=100"]
    kernels = [] if args.quick else subprocess.check_output(
        [*make, "embench-list"], cwd=ROOT, text=True).split()
    benches = [*CONTROLS, *kernels]
    images = {}
    for compiler in (["gcc", "clang"] if args.clang else ["gcc"]):
        build = OUT / compiler
        images[compiler] = build / "perf/rv32e_zmmul"
        flags = [f"PERF_CLANG={args.clang.resolve()}", "PERF_TUNE=-mtune=surov3"] if compiler == "clang" else []
        subprocess.run([*make, "-B", "-j4", f"BUILD={build}", *flags,
                        *(images[compiler] / f"{b}.hex" for b in benches)], cwd=ROOT, check=True)

    rows, reference = [], {}
    for name, width, flags in variants():
        work = OUT / name
        work.mkdir(parents=True, exist_ok=True)
        run(work / "gen.log", "scripts/sim.sh", "--main=surov3.Surov3CoreVerilog",
            f"--issueWidth={width}", "--regCount=16", "--dualPort=false", "--syncRF=true",
            "--counters=false", "--traps=false", "--zmmul=true", "--x0Guard=true",
            "--resetVector=0", "--barrelShifter=true", *(f"--{key}=true" for key in flags),
            f"--out={work}/rtl")
        run(work / "build.log", "verilator", "--binary", "--timing", "-O3", "-j", "4",
            "-Wno-fatal", "-Wno-lint", "-Wno-style", "--top-module", "tb", "-DCORE_SUROV3",
            "-DEMBENCH", f"-GISSUE_WIDTH={width}", "-Mdir", work / "obj", "-o", "Vtb",
            work / "rtl/Surov3_RF_Top.v", "hw/tb/perf_tb.sv")
        for compiler, image in images.items():
            with ThreadPoolExecutor(4) as pool:
                cycles = pool.map(partial(measure, work, compiler, image), benches)
                times = dict(zip(benches, cycles))
            scores = dict(CM_MHz=2e6 / times["coremark"], DMIPS_MHz=100e6 / 1757 / times["dhrystone"])
            if kernels:
                if name == "w2":
                    reference[compiler] = times
                scores["embench_vs_w2"] = geometric_mean(reference[compiler][k] / times[k] for k in kernels)
            print(name, compiler, *(f"{k}={v:.5f}" for k, v in scores.items()), flush=True)
            rows.append(dict(core=name, compiler=compiler, **scores, **times))

    dest = OUT / ("quick.csv" if args.quick else "cycles.csv")
    with dest.open("w", newline="") as f:
        writer = csv.DictWriter(f, rows[0].keys(), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
    print(dest)


if __name__ == "__main__":
    main()
