#!/usr/bin/env python3
"""Emit a 3-pin timing wrapper (clk, din, load -> dout) around a core.

All core inputs except the clock are driven from a shift register fed by `din`;
all outputs are captured into a parallel-load shift register drained to `dout`.
Every core port is thus register-to-register, so nextpnr's Fmax reflects the
core's internal paths and nothing gets optimized away.

usage: wrap.py ports.json TOP > wrapper.v   (ports.json from `yosys -p "write_json"`)
"""
import json
import re
import sys

CLOCK_RE = re.compile(r"^(i_)?cl(oc)?k(_i)?$", re.IGNORECASE)


def main():
    ports_json, top = sys.argv[1], sys.argv[2]
    mod = json.load(open(ports_json))["modules"][top]
    ins, outs, clk = [], [], None
    for name, p in mod["ports"].items():
        width = len(p["bits"])
        if p["direction"] == "input":
            if CLOCK_RE.match(name) and clk is None:
                clk = name
            else:
                ins.append((name, width))
        elif p["direction"] == "output":
            outs.append((name, width))
        else:
            sys.exit(f"inout port {name} not supported")
    if clk is None:
        sys.exit("no clock port found")

    n_in = max(1, sum(w for _, w in ins))
    n_out = max(1, sum(w for _, w in outs))
    conns, pos = [f"    .{clk}(clk)"], 0
    for name, w in ins:
        conns.append(f"    .{name}(sin[{pos + w - 1}:{pos}])")
        pos += w
    pos = 0
    for name, w in outs:
        conns.append(f"    .{name}(core_out[{pos + w - 1}:{pos}])")
        pos += w

    conn_list = ",\n".join(conns)
    print(f"""module timing_wrapper(input clk, input din, input load, output dout);
  reg [{n_in - 1}:0] sin;
  always @(posedge clk) sin <= {{sin, din}};
  wire [{n_out - 1}:0] core_out;
  reg [{n_out - 1}:0] sout;
  always @(posedge clk) sout <= load ? core_out : {{sout, 1'b0}};
  assign dout = sout[{n_out - 1}];
  {top} core (
{conn_list}
  );
endmodule""")


if __name__ == "__main__":
    main()
