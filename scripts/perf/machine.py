"""Run the two benchmark windows on SuroV3 and upstream core configurations.

Source env.sh first. Results go to build/compare23, never the archived CSV.
"""
import csv
import json
import os
import re
import subprocess as sp
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "build/compare23"
LIB = ROOT / "third_party/lib/NangateOpenCellLibrary_typical.lib"
CVE = ROOT / "third_party/refcores/cve2"
REV = "48e6c278868278fe24e8f7d7bfd7a1dff4d10e8e"
STA = os.getenv("STA", Path.home() / "tools/opensta-build/sta")
# Both two-wide builds use local forwarding, a full barrel and one multiplier.
# The flag selects forwarding between issue groups.
TWO_WIDE = {"w2_local_shared": False, "w2_both_shared": True}
CONFIGS = {"et": "rv32e_zmmul", "it": "rv32i_zmmul", "et_base": "rv32e",
           "et_nocnt": "rv32e_zmmul",
           "ea_fwd": "rv32e", "eab_fwd": "rv32e", "ez_fwd": "rv32e_zmmul",
           "ezb_fwd": "rv32e_zmmul", "ezbt_fwd": "rv32e_zmmul",
           **dict.fromkeys(TWO_WIDE, "rv32e_zmmul"),
           "cve2_small": "rv32i_zmmul", "ibex_micro": "rv32e", "ibex_small": "rv32i_zmmul",
           "hazard_default": "rv32i_zmmul", "pico_default": "rv32i",
           "hazard_e": "rv32e", "hazard_em": "rv32e_zmmul",
           "pico_e": "rv32e", "pico_ez": "rv32e_zmmul",
           "pico_e_irq": "rv32e", "pico_ez_irq": "rv32e_zmmul",
           "ibex_em": "rv32e_zmmul", "cve2_e": "rv32e", "cve2_em": "rv32e_zmmul",
           "ea_z": "rv32e_zmmul", "ea_t": "rv32e", "ea_zt": "rv32e_zmmul",
           "surov3e_async": "rv32e", "surov3e_sync": "rv32e", "surov3e_mul": "rv32e_zmmul"}


def run(log, *args):
    with log.open("w") as out:
        if sp.run(args, cwd=ROOT, stdout=out, stderr=sp.STDOUT).returncode:
            raise RuntimeError(f"see {log}")
    return log.read_text()


def top_and_clock(name):
    if name.startswith("hazard_"):
        return "hazard3_cpu_2port", "clk"
    if name.startswith("pico_"):
        return "picorv32", "clk"
    if name.startswith("cve2"):
        return "cve2_core", "clk_i"
    if name.startswith("ibex"):
        return "ibex_top", "clk_i"
    return "Surov3_RF_Top", "clk"


def design_sources(w, name, isa):
    """Use the same pinned RTL and parameters for synthesis and RTL runs."""
    top, clk = top_and_clock(name)
    embedded = isa.startswith("rv32e")
    params, includes = {}, []
    if top == "hazard3_cpu_2port":
        flags = ["-DCORE_HAZARD"]
        rtl = ROOT/"third_party/refcores/hazard-stock/hdl"
        if sp.check_output(["git", "-C", rtl, "rev-parse", "HEAD"], text=True).strip() != "8af992930f71a69b0e06c38734c1094f41a05ca0":
            raise RuntimeError("Expected Hazard3 8af9929")
        files = sorted([*rtl.glob("*.v"), *rtl.glob("arith/*.v")])
        includes = [f"-I{rtl}"]
        if embedded:
            params = {"EXTENSION_E": 1, "EXTENSION_M": int("zmmul" in isa)}
    elif top == "picorv32":
        flags = ["-DCORE_PICORV32"]
        files = [ROOT / "third_party/refcores/picorv32.v"]
        if embedded:
            params = {"ENABLE_REGS_16_31": 0, "ENABLE_MUL": int("zmmul" in isa),
                      "ENABLE_IRQ": int(name.endswith("_irq"))}
    elif top == "cve2_core":
        flags = ["-DCORE_OBI"]
        if sp.check_output(["git", "-C", CVE, "rev-parse", "HEAD"], text=True).strip() != REV:
            raise RuntimeError(f"Expected CVE2 {REV}")
        rtl = CVE / "rtl"
        vendor = CVE / "vendor/lowrisc_ip"
        files = sorted(f for f in rtl.glob("cve2_*.sv") if not re.search("pkg|tracer|top", f.name))
        includes = ["-DSYNTHESIS", f"-I{vendor}/ip/prim/rtl", f"-I{vendor}/dv/sv/dv_utils", f"-I{rtl}"]
        files.insert(0, rtl / "cve2_pkg.sv")
        if embedded:
            params["RV32E"] = 1
        if name == "cve2_e":
            params["RV32M"] = "cve2_pkg::RV32MNone"
    elif top == "ibex_top":
        flags = ["-DCORE_OBI", "-DCORE_IBEX"]
        ibex = ROOT / "third_party/refcores/ibex-stock"
        if sp.check_output(["git","-C",ibex,"describe","--tags","--exact-match"],text=True).strip() != "v2.1.0":
            raise RuntimeError("Expected Ibex v2.1.0")
        rtl = ibex/"rtl"
        vendor = ibex/"vendor/lowrisc_ip"
        prim = vendor/"ip/prim/rtl"
        dv = ibex/"dv/uvm/core_ibex/common/prim"
        files = [prim/"prim_secded_pkg.sv", prim/"prim_ram_1p_pkg.sv", dv/"prim_pkg.sv"]
        for cell in ["clock_gating","buf","flop"]:
            files.extend([dv/f"prim_{cell}.sv",vendor/f"ip/prim_generic/rtl/prim_generic_{cell}.sv"])
        files.append(rtl/"ibex_pkg.sv")
        files.extend(sorted(f for f in rtl.glob("ibex_*.sv") if not re.search("pkg|tracer|top",f.name)))
        # Slang rejects the nonconstant initializer of an unused lint sink.
        # Drop only that unreferenced declaration in the build copy.
        src = (rtl/"ibex_top.sv").read_text()
        assert src.count("unused_scramble_inputs") == 1
        (w/"ibex_top.sv").write_text(re.sub(r"logic unused_scramble_inputs = [^;]+;", "", src))
        files.append(w/"ibex_top.sv")
        # v2.1.0 defaults are small; README micro is RV32EC (no M).
        includes = ["-DSYNTHESIS", f"-I{prim}", f"-I{vendor}/dv/sv/dv_utils", f"-I{rtl}"]
        if embedded:
            params["RV32E"] = 1
        if name == "ibex_micro":
            params["RV32M"] = "ibex_pkg::RV32MNone"
        # Map the upstream generic clock gate's low-level latch.
        (w/"latch.v").write_text(r"""module \$_DLATCH_N_ (input E,D, output Q);
            DLL_X1 _TECHMAP_REPLACE_ (.GN(E),.D(D),.Q(Q)); endmodule
        """)
    else:
        flags = ["-DCORE_SUROV3"]
        counters = name in {"et", "et_base", "it", "ea_t", "ea_zt"}
        traps = counters or name in {"et_nocnt", "ezbt_fwd"}
        wide = name in TWO_WIDE
        barrel = wide or name in {"eab_fwd", "ezb_fwd", "ezbt_fwd"}
        sync = not (name.startswith("ea") or name == "surov3e_async")
        width = 2 if wide else 1
        flags.append(f"-GISSUE_WIDTH={width}")
        if traps:
            flags.append("-DSURO_TRAPS")
        run(w/"gen.log", "scripts/sim.sh", "--main=surov3.Surov3CoreVerilog",
            f"--regCount={16 if embedded else 32}", f"--syncRF={str(sync).lower()}",
            f"--traps={str(traps).lower()}", f"--counters={str(counters).lower()}", "--resetVector=0", "--x0Guard=true",
            f"--issueWidth={width}", f"--sharedMul={str(wide).lower()}",
            f"--forward={str(wide or name.endswith('_fwd')).lower()}",
            f"--groupForward={str(TWO_WIDE.get(name, False)).lower()}",
            f"--barrelShifter={str(barrel).lower()}",
            f"--zmmul={str('zmmul' in isa).lower()}", f"--out={w}/rtl")
        files = [w / "rtl" / f"{top}.v"]
    if name.startswith(("ibex", "cve2")):
        config = [f"-G {k}={v}" for k, v in params.items()]
        read = " ".join(["read_slang", *includes, "--top", top, *config, *map(str, files)])
    else:
        read = " ".join(["read_verilog -sv -defer", *includes, *map(str, files)])
        if params:
            read += "; chparam " + " ".join(f"-set {k} {v}" for k, v in params.items()) + " " + top
    sim = [*includes, *files]
    if top == "ibex_top":
        # Verilator parses the optional cache primitives even with ICache=0.
        sim[:0] = [prim / f"prim_{p}_pkg.sv" for p in ("util", "cipher", "count", "mubi")]
    if params:
        sim.append("-DCORE_PARAMS=#(" + ",".join(f".{k}({v})" for k, v in params.items()) + ")")
    return top, flags, clk, read, sim


def synth(w, name, isa):
    top, flags, clk, read, _ = design_sources(w, name, isa)
    (w/"abc.script").write_text(f"read_lib -w {LIB}\nstrash\ndch -f\nmap -p\ntopo\n"
                                "buffer -N 8\ntopo\nupsize\ndnsize\nstime -p\n")
    latch = f"techmap -map {w}/latch.v;" if name.startswith("ibex") else ""
    run(w/"yosys.log", "yosys", "-m", "slang", "-p",
        f"{read}; hierarchy -top {top}; synth -flatten -top {top}; {latch} dfflibmap -liberty {LIB}; "
        f"abc -liberty {LIB} -script {w}/abc.script; opt_clean -purge; "
        f"tee -q -o {w}/stat.json stat -json -liberty {LIB}; write_verilog -noattr -noexpr {w}/netlist.v")
    design = json.loads((w/"stat.json").read_text())["design"]
    if any("$" in cell for cell in design["num_cells_by_type"]):
        raise RuntimeError(f"Unmapped cells in {w}/stat.json")
    area = round(design["area"])
    print(name, area, "um²", round(area/798, 3), "kGE", flush=True)
    return top, flags, clk, area


def power(w, top, clk, cycles, period):
    run(w/f"window{period}.log", "python3", "scripts/perf/saif_window.py", w/"raw.saif",
        w/"window.saif", str(cycles*10000), "--scale", str(period/10))
    tcl = w/f"power{period}.tcl"
    tcl.write_text(f"read_liberty {LIB}\nread_verilog {w.parent}/netlist.v\nlink_design {top}\n"
                   f"create_clock -name clk -period {period} [get_ports {clk}]\n"
                   f"read_saif -scope tb/core {w}/window.saif\nreport_power\n")
    log = run(tcl.with_suffix(".log"), STA, "-no_init", "-exit", tcl)
    return report_mw(log, tcl)


def report_mw(log, tcl):
    total = re.search(r"^Total\s+([\d.e+-]+)\s+([\d.e+-]+)\s+([\d.e+-]+)", log, re.M)
    if not total or not re.search(r"Annotated [1-9]\d* pin activities",log):
        raise RuntimeError(f"Invalid power report: {tcl}")
    return round(1000*sum(map(float,total.groups())), 4)


def timing(name):
    """Compare SuroV3 RF variants on exactly the same mappings used for power."""
    w = OUT/name
    tcl = w/"timing.tcl"
    tcl.write_text(f"""read_liberty {LIB}
read_verilog {w}/netlist.v
link_design Surov3_RF_Top
create_clock -name clk -period 10 [get_ports clk]
set data_in [all_inputs -no_clock]
set_input_delay -clock clk 0 $data_in
set_input_transition 0.05 $data_in
set_output_delay -clock clk 0 [all_outputs]
set_load 5 [all_outputs]
set_false_path -from [get_ports reset]
report_checks -path_delay max -digits 5
report_checks -from [all_registers -clock clk] -to [all_registers -clock clk] -path_delay max -digits 5
""")
    log = run(w/"timing.log", STA, "-no_init", "-exit", tcl)
    slacks = re.findall(r"^\s*(-?\d+\.\d+)\s+slack \(", log, re.M)
    if len(slacks) != 2 or "Error:" in log:
        raise RuntimeError(f"Invalid STA report: {w}/timing.log")
    full, internal = (10 - float(s) for s in slacks)
    print(f"{name},{full:.5f},{internal:.5f},{1000/full:.1f}")


def window(path, bench, mode):
    """Require one timed region and a successful result outside power-only runs."""
    log = (path / f"{mode}.log").read_text()
    counts = re.findall(r"^PERF cycles=(\d+) reads=(\d+) writes=(\d+)$", log, re.M)
    if len(counts) != 1 or not int(counts[0][0]):
        raise RuntimeError(f"Invalid marker window: {path}/{mode}.log")
    if mode == "verify":
        if not re.search("^PERF exit=0$", log, re.M) or "should be" in log:
            raise RuntimeError(f"Verification failed: {path}")
        if bench == "coremark":
            crcs = {"seedcrc": "e9f5", "crclist": "e714", "crcmatrix": "1fd7",
                    "crcstate": "8e3a", "crcfinal": "72be"}
            for key, crc in crcs.items():
                if not re.search(rf"{key}\s*:\s*0x{crc}\b", log):
                    raise RuntimeError(f"Bad {key}: {path}")
    return list(counts[0])


def collect(name, prefix=""):
    """Recompute power from the three components and cross-check gate counts."""
    w = OUT/name
    with (w/f"{prefix}results.csv").open() as f:
        rows = list(csv.reader(f))
    if [r[3] for r in rows] != ["dhrystone", "coremark"]:
        raise RuntimeError(f"Incomplete benchmark pair for {name}")
    for row in rows:
        path = w/(prefix + row[3])
        for mode in ["verify", "power"]:
            if window(path, row[3], mode) != row[5:8]:
                raise RuntimeError(f"Inconsistent counts: {path}")
        reports = [path/f"power{p}.log" for p in (10,2)]
        row[8:] = [report_mw(f.read_text(),f) for f in reports]
    return rows


def measure(name, clang_programs=None):
    isa = CONFIGS[name]
    w = OUT / name
    w.mkdir(exist_ok=True, parents=True)
    tests = {"dhrystone": 100, "coremark": 2}
    prefix = ""
    if clang_programs is None:
        top, flags, clk, area = synth(w, name, isa)
        programs = OUT / "sw/perf" / isa
        run(w/"make.log", "make", "-s", "-C", "sw", f"BUILD={OUT}/sw", "PERF_RUNS=100",
            "CM_ITERATIONS=2", *(programs/f"{b}.hex" for b in tests))
    else:
        # Pair compilers on the very same mapped netlist and SAIF simulator.
        prefix = "clang-"
        programs = clang_programs
        area = round(json.loads((w/"stat.json").read_text())["design"]["area"])
        top, clk = top_and_clock(name)
    rows = []
    for mode in ["verify", "power"]:
        obj = w/mode
        if not prefix:
            run(w/f"{mode}.log", "verilator", "--binary", "--timing", "-O3", "-j", "6",
                "-Wno-fatal", "-Wno-lint", "-Wno-style", "-Wno-MULTIDRIVEN", "-Wno-UNOPTFLAT",
                "--top-module", "tb", *flags, "-DGATELEVEL", "-Mdir", obj, "-o", "Vtb",
                *(["-DPOWER", "--trace-saif", "--trace-underscore"] if mode == "power" else []),
                "hw/tb/perf_tb.sv", w/"netlist.v", OUT/"cells.v")
        for i, (b, iterations) in enumerate(tests.items()):
            path = w/(prefix + b)
            path.mkdir(exist_ok=True)
            run(path/f"{mode}.log", obj/"Vtb", f"+prog={programs}/{b}.hex", f"+saif={path}/raw.saif")
            counts = window(path, b, mode)
            if mode == "verify":
                rows.append([name,isa,area,b,iterations,*counts])
            else:
                if rows[i][5:] != counts:
                    raise RuntimeError("Power and verification windows disagree")
                rows[i].extend(power(path,top,clk,int(counts[0]),p) for p in (10,2))
                print(*rows[i], flush=True)
    with (w/f"{prefix}results.csv").open("w", newline="") as out:
        csv.writer(out,lineterminator="\n").writerows(rows)


if __name__ == "__main__":
    if sys.argv[1:2] == ["--timing"]:
        print("core,period_ns,reg_to_reg_ns,estimated_MHz")
        for name in sys.argv[2:] or ("surov3e_sync", "surov3e_async", "surov3e_mul", "ea_z",
                                    "ea_fwd", "eab_fwd", "ez_fwd", "ezb_fwd", "ezbt_fwd", *TWO_WIDE,
                                    "et_base", "ea_t", "et", "ea_zt", "et_nocnt"):
            timing(name)
        sys.exit()
    collecting = sys.argv[1:2] == ["--collect"]
    names = sys.argv[2:] if collecting else sys.argv[1:]
    if names == ["--rv32e"]:
        names = [name for name, isa in CONFIGS.items() if isa.startswith("rv32e")]
    if collecting:
        for name in names or CONFIGS:
            csv.writer(sys.stdout, lineterminator="\n").writerows(collect(name))
        sys.exit()
    OUT.mkdir(parents=True,exist_ok=True)
    run(OUT/"cells.log", "yosys", "-p",
        f"read_liberty -ignore_miss_func -ignore_miss_dir {LIB}; write_verilog -noattr {OUT}/cells.v")
    for name in names or CONFIGS:
        measure(name)
