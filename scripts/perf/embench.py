#!/usr/bin/env python3
"""Compare generic and SuroV3-tuned Clang on the full pinned Embench-IoT suite."""
import argparse
import csv
import os
import shutil
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from statistics import geometric_mean

from mul import ROOT, simulate, simulator


def compare(isa, clang):
    out = ROOT / "build/embench" / isa
    make = ["make", "-s", "-C", "sw", f"MUL_BASE={isa}", f"EMB_CLANG={clang}"]
    kernels = subprocess.check_output(make + ["embench-list"], cwd=ROOT, text=True).split()
    images = []
    for mode, tune in (("generic", ""), ("tuned", "-mtune=surov3")):
        build = out / mode
        subprocess.run(make + ["-B", "-j4", f"BUILD={build}", f"EMB_TUNE={tune}", "embench"],
                       cwd=ROOT, check=True)
        images.append(build / "perf" / (isa + "_zmmul"))
    exe = simulator(out / "rtl", isa, True)

    def measure(kernel):
        base, tuned = [simulate(exe, path / f"{kernel}.hex")[0]["cycles"] for path in images]
        print(f"{isa} {kernel:16} {base:10} -> {tuned:10}  {base/tuned:.5f}x", flush=True)
        return kernel, base, tuned, base / tuned

    with ThreadPoolExecutor(max_workers=4) as pool:
        rows = list(pool.map(measure, kernels))
    with (out / "cycles.csv").open("w", newline="") as f:
        writer = csv.writer(f)
        writer.writerow(("kernel", "generic_cycles", "tuned_cycles", "speedup"))
        writer.writerows(rows)
    speedup = geometric_mean(row[-1] for row in rows)
    print(f"{isa}_zmmul: {len(rows)} kernels, geometric mean speedup {speedup:.6f}x")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--clang", default=os.environ.get("CLANG", "clang"))
    parser.add_argument("--isa", choices=("rv32i", "rv32e"))
    args = parser.parse_args()
    clang = shutil.which(args.clang)
    if not clang:
        parser.error("specify --clang pointing to the SuroV3-enabled Clang")
    if not (ROOT / "third_party/embench-iot/support/main.c").is_file():
        parser.error("run scripts/fetch-deps.sh --embench first")
    for isa in ([args.isa] if args.isa else ["rv32e", "rv32i"]):
        compare(isa, Path(clang).absolute())
