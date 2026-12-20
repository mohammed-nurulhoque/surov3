#!/usr/bin/env python3
"""Area/timing comparison flow for small RISC-V cores.

  synth.py NAME TOP file.v [file.v ...] [--chparam 'P=V,...'] [--no-pnr]

Per core it reports: Nangate45 cell area + ABC critical-path delay (rough, no wires),
cell counts for iCE40 / ECP5 / Xilinx-7 (yosys synth_*), and nextpnr Fmax for
iCE40 UP5K and ECP5-25F using the 3-pin wrapper from wrap.py.
Results are appended to build/synth/results.csv.
"""
import argparse
import csv
import json
import os
import re
import subprocess
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
LIB = os.path.join(ROOT, "third_party", "lib", "NangateOpenCellLibrary_typical.lib")
OUTDIR = os.path.join(ROOT, "build", "synth")


def run(cmd, log):
    with open(log, "w") as f:
        r = subprocess.run(cmd, stdout=f, stderr=subprocess.STDOUT, cwd=ROOT)
    if r.returncode != 0:
        tail = open(log).read().splitlines()[-15:]
        raise RuntimeError(f"{cmd[0]} failed (see {log}):\n" + "\n".join(tail))
    return open(log).read()


def yosys(script, log):
    run(["yosys", "-q", "-l", log, "-p", script], log + ".stdout")
    return open(log).read()


def read_stat(path):
    d = json.load(open(path))
    return d["design"]


def count(cells, pred):
    return sum(n for t, n in cells.items() if pred(t))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("name")
    ap.add_argument("top")
    ap.add_argument("files", nargs="+")
    ap.add_argument("--chparam", default="")
    ap.add_argument("--no-pnr", action="store_true")
    ap.add_argument("--seed", default="1")
    a = ap.parse_args()

    work = os.path.join(OUTDIR, a.name)
    os.makedirs(work, exist_ok=True)
    files = " ".join(os.path.abspath(f) for f in a.files)
    chparam = ""
    if a.chparam:
        chparam = "chparam " + " ".join(f"-set {kv.split('=')[0]} {kv.split('=')[1]}"
                                         for kv in a.chparam.split(",")) + f" {a.top}; "
    read = f"read_verilog -sv -defer {files}; {chparam}hierarchy -top {a.top}; "
    res = {"name": a.name}

    # --- Nangate45: area and ABC delay (full liberty timing via read_lib, no wire load)
    abc_script = os.path.join(work, "abc_nangate.script")
    with open(abc_script, "w") as f:
        f.write(f"read_lib -w {LIB}\nstrash\ndch -f\nmap -p\ntopo\nbuffer -N 8\ntopo\nupsize\ndnsize\nstime -p\n")
    st = os.path.join(work, "nangate.json")
    log = yosys(read + f"synth -flatten -top {a.top}; dfflibmap -liberty {LIB}; "
                f"abc -liberty {LIB} -script {abc_script}; opt_clean; "
                f"tee -q -o {st} stat -json -liberty {LIB}", os.path.join(work, "nangate.log"))
    d = read_stat(st)
    res["asic_um2"] = round(d["area"], 1)
    cells = d["num_cells_by_type"]
    res["asic_cells"] = d["num_cells"]
    res["asic_ff"] = count(cells, lambda t: t.startswith("DFF") or t.startswith("SDFF"))
    delays = [float(x) for x in re.findall(r"Delay\s*=\s*([0-9.]+)\s*ps", log)]
    res["asic_delay_ps"] = round(max(delays), 0) if delays else ""

    def guarded(label, fn):
        # A target can legitimately fail (e.g. async-read RF on iCE40, which has no LUTRAM).
        try:
            fn()
        except RuntimeError as e:
            print(f"[{a.name}] {label}: n/a ({str(e).splitlines()[-1]})", file=sys.stderr)

    # --- FPGA cell counts
    def ice40():
        st = os.path.join(work, "ice40.json")
        yosys(read + f"synth_ice40 -top {a.top}; tee -q -o {st} stat -json", os.path.join(work, "ice40.log"))
        cells = read_stat(st)["num_cells_by_type"]
        res["ice40_lut"] = cells.get("SB_LUT4", 0)
        res["ice40_ff"] = count(cells, lambda t: t.startswith("SB_DFF"))
        res["ice40_bram"] = cells.get("SB_RAM40_4K", 0)

    def ecp5():
        st = os.path.join(work, "ecp5.json")
        yosys(read + f"synth_ecp5 -top {a.top}; tee -q -o {st} stat -json", os.path.join(work, "ecp5.log"))
        cells = read_stat(st)["num_cells_by_type"]
        res["ecp5_lut"] = cells.get("LUT4", 0)
        res["ecp5_ff"] = cells.get("TRELLIS_FF", 0)
        res["ecp5_lutram"] = cells.get("TRELLIS_DPR16X4", 0)
        res["ecp5_bram"] = cells.get("DP16KD", 0) + cells.get("PDPW16KD", 0)

    def xc7():
        st = os.path.join(work, "xc7.json")
        yosys(read + f"synth_xilinx -family xc7 -top {a.top}; tee -q -o {st} stat -json",
              os.path.join(work, "xc7.log"))
        cells = read_stat(st)["num_cells_by_type"]
        res["xc7_lut"] = count(cells, lambda t: re.fullmatch(r"LUT[1-6]", t) is not None)
        res["xc7_ff"] = count(cells, lambda t: t in ("FDRE", "FDSE", "FDCE", "FDPE"))
        res["xc7_lutram"] = count(cells, lambda t: t.startswith("RAM") and not t.startswith("RAMB"))
        res["xc7_bram"] = count(cells, lambda t: t.startswith("RAMB"))

    guarded("ice40", ice40)
    guarded("ecp5", ecp5)
    guarded("xc7", xc7)

    # --- Fmax through the 3-pin wrapper
    if not a.no_pnr:
        ports = os.path.join(work, "ports.json")
        yosys(read + f"proc; write_json {ports}", os.path.join(work, "ports.log"))
        wrapper = os.path.join(work, "wrapper.v")
        with open(wrapper, "w") as f:
            subprocess.run([sys.executable, os.path.join(ROOT, "scripts", "synth", "wrap.py"), ports, a.top],
                           stdout=f, check=True)
        wread = f"read_verilog -sv -defer {files} {wrapper}; {chparam}hierarchy -top timing_wrapper; "

        def ice40_pnr():
            j = os.path.join(work, "ice40_wrap.json")
            yosys(wread + f"synth_ice40 -top timing_wrapper -json {j}", os.path.join(work, "ice40_wrap.log"))
            log = run(["nextpnr-ice40", "--up5k", "--package", "sg48", "--json", j, "--pcf-allow-unconstrained",
                       "--freq", "60", "--seed", a.seed, "--timing-allow-fail"],
                      os.path.join(work, "nextpnr_ice40.log"))
            f = re.findall(r"Max frequency for clock\s+'[^']*':\s*([0-9.]+) MHz", log)
            res["ice40_fmax"] = float(f[-1]) if f else ""

        def ecp5_pnr():
            j = os.path.join(work, "ecp5_wrap.json")
            yosys(wread + f"synth_ecp5 -top timing_wrapper -json {j}", os.path.join(work, "ecp5_wrap.log"))
            log = run(["nextpnr-ecp5", "--25k", "--package", "CABGA256", "--json", j, "--lpf-allow-unconstrained",
                       "--freq", "120", "--seed", a.seed, "--timing-allow-fail"],
                      os.path.join(work, "nextpnr_ecp5.log"))
            f = re.findall(r"Max frequency for clock\s+'[^']*':\s*([0-9.]+) MHz", log)
            res["ecp5_fmax"] = float(f[-1]) if f else ""

        guarded("ice40 pnr", ice40_pnr)
        guarded("ecp5 pnr", ecp5_pnr)

    fields = ["name", "asic_um2", "asic_cells", "asic_ff", "asic_delay_ps", "ice40_lut", "ice40_ff", "ice40_bram",
              "ice40_fmax", "ecp5_lut", "ecp5_ff", "ecp5_lutram", "ecp5_bram", "ecp5_fmax", "xc7_lut", "xc7_ff",
              "xc7_lutram", "xc7_bram"]
    out = os.path.join(OUTDIR, "results.csv")
    new = not os.path.exists(out)
    with open(out, "a", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=fields)
        if new:
            w.writeheader()
        w.writerow({k: res.get(k, "") for k in fields})
    print(json.dumps(res))


if __name__ == "__main__":
    main()
