#!/usr/bin/env python3
"""Print the RVFI records retired in a riscv-formal counterexample trace.

usage: cex.py <check-dir>     (reads <check-dir>/engine_0/trace.vcd)
"""
import sys

FIELDS = ["valid", "order", "insn", "trap", "intr", "pc_rdata", "pc_wdata", "rs1_addr", "rs1_rdata",
          "rs2_addr", "rs2_rdata", "rd_addr", "rd_wdata", "mem_addr", "mem_rmask", "mem_wmask",
          "mem_rdata", "mem_wdata"]


def main():
    path = sys.argv[1].rstrip("/") + "/engine_0/trace.vcd"
    ids, scope, values, steps = {}, [], {}, []
    with open(path) as f:
        lines = iter(f)
        for line in lines:
            tok = line.split()
            if not tok:
                continue
            if tok[0] == "$scope":
                scope.append(tok[2])
            elif tok[0] == "$upscope":
                scope.pop()
            elif tok[0] == "$var":
                name = tok[4]
                # testbench-level RVFI wires: rvfi_testbench.rvfi_<field>
                if len(scope) == 1 and name.startswith("rvfi_") and name[5:] in FIELDS:
                    ids.setdefault(tok[3], name[5:])
            elif tok[0].startswith("#"):
                if values:
                    steps.append(dict(values))
            elif tok[0][0] in "01xz" and len(tok) == 1 and tok[0][1:] in ids:
                values[ids[tok[0][1:]]] = int(tok[0][0].replace("x", "0").replace("z", "0"))
            elif tok[0][0] == "b" and len(tok) == 2 and tok[1] in ids:
                values[ids[tok[1]]] = int(tok[0][1:].replace("x", "0").replace("z", "0"), 2)
        if values:
            steps.append(dict(values))
    for i, v in enumerate(steps):
        if v.get("valid"):
            print(f"step {i:3d}: " + " ".join(
                f"{k}={v.get(k, 0):x}" for k in FIELDS[1:] if k in v))


if __name__ == "__main__":
    main()
