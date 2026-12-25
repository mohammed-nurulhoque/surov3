# SuroV3 datapath explorer

From the repository root:

```sh
python3 -m http.server 8033 --bind 127.0.0.1 --directory web/datapath
```

Open http://127.0.0.1:8033/. Use **Edit assembly** to replace the program.
In **Booth checkpoint**, compare `mul a0, t0, t1` with `mul a1, t1, t0`.
Only `rs1` controls the checkpoint, so the same product takes 11 or 19 cycles.

## Embedding

Serve `index.html`, `style.css`, `core.mjs`, `diagram.mjs` and `view.mjs`
together under any static directory. Serve `.mjs` as JavaScript. No build,
remote dependencies, server-side execution or Wasm toolchain are required.
Use an iframe to isolate the styles and keyboard shortcuts, for example:

```html
<iframe src="/assets/surov3/" title="Step through the SuroV3 datapath"
        loading="lazy" style="width:100%;height:900px;border:0"></iframe>
```

Allow a wide column for the side-by-side view. Below 986 px the program
and state stack beneath the diagram. On narrow screens the diagram scrolls.

## Model and tests

The JS assembler produces RV32 instruction words and decoded fields.
`execute` models `InstImpl.scala`, `Alu.scala`, `Mul.scala` and fetch handoff
in `Surov3.scala`. It starts after the reset jump, with a zeroed register file.
The diagram shows logical transfers, not every mux, control or physical wire.
Data RAM is separate from the instruction stream. No unaligned accesses,
system software, peripherals, interrupts, wait states or alternate issue widths.
The UI limits traces to 10,000 cycles and stores only deltas for RAM writes.

Run `node --test web/datapath/core.test.mjs`. To compare against Verilator,
assemble the `sample` in that file followed by `ecall` at 0x1000, run
`scripts/sim.sh --trace build/datapath.elf`, then run the test with
`SURO_TRACE=build/datapath.log`. It skips the reset sequence and compares
PC, instruction word, stage and all 32 registers each cycle.
