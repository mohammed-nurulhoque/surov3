# SuroSoc

| Address | |
|---|---|
| `0x0000_0000` | RAM (instructions + data, 4 KB default), reset vector |
| `0x1000_0000` | UART data (W: TX byte; R: RX byte, bit 31 = empty) |
| `0x1000_0004` | UART status (bit 0: TX ready, bit 1: RX available) |
| `0x1000_0008` / `0C` | GPIO out / in |
| `0x1000_0010` / `14` | `mtime` low / high |
| `0x1000_0018` / `1C` | `mtimecmp` low / high (drives the machine timer interrupt) |
| `0x1000_0020` | simulation exit code (no effect in hardware) |

```bash
make -C sw soc PROG=hello             # sw/soc/hello.c -> build/sw/soc/hello{,_sim}.elf
scripts/sim.sh --main=surov3.soc.SuroSocSim build/sw/soc/hello_sim.elf    # UART output on stdout
scripts/fpga/icebreaker.sh hello      # -> build/fpga/icebreaker/surosoc.bin (iceprog to flash)

make -B -C sw soc ARCH=rv64e_zicsr PROG=irq BUILD="$PWD/build/sw/rv64e"
scripts/sim.sh --main=surov3.soc.SuroSocSim --xlen=64 --regCount=16 build/sw/rv64e/soc/irq_sim.elf
```

The SoC demos use 32-bit MMIO registers on both widths. `ARCH=rv64i_zicsr` selects LP64; `ARCH=rv64e_zicsr` selects LP64E. xPack GCC 15.2 accepts LP64E with a deprecation warning but lacks matching runtime libraries. The freestanding `hello` and `irq` demos avoid those helpers; newlib benchmarks require matching libraries.

`sw/soc/irq.c` exercises timer interrupts and ECALL exceptions. Before the ALU timing changes, the iCEBreaker SoC used 54% of the UP5K (2876 LCs, 18 BRAMs) and closed at 16.5 MHz against the 12 MHz oscillator.

### Colorlight (ECP5)

**5A-75B v8.2 graphics demo:** [Waveshare OLED wiring, ESP32-S3 JTAG and quick start](colorlight-oled.md).
Run `bash scripts/fpga/oled.sh build` for the RV32E + Zmmul bitstream. This demo reserves KEY+ for scene selection; leave ESP GPIO43 disconnected.

`scripts/fpga/colorlight.sh` builds for the Colorlight 5A-75B (`BOARD=5a-75b-v6.1|v7.0|v8.0|v8.2`), 5A-75E (`5a-75e-v6.0|v7.1|v8.2`) and the i5/i9 modules (`i5-v7.0`, `i9-v7.2`); use the model and revision printed on the PCB. Pins follow [litex-boards](https://github.com/litex-hub/litex-boards). The SoC runs from the 25 MHz oscillator with 16 KB of RAM (`RAM=`), and the program is part of the bitstream. On the 5A-75B v8.0, the earlier RV32I `hello` (without Zmmul) build uses 3354 `TRELLIS_COMB` cells, 854 FFs and 16 of 56 block RAMs. Median post-route Fmax rose from 55.45 to 68.09 MHz with the ALU changes (nextpnr seeds 1–13); the oscillator is unchanged.

```bash
BOARD=5a-75b-v8.0 scripts/fpga/colorlight.sh hello   # -> build/fpga/colorlight-5a-75b-v8.0/surosoc.bit
openFPGALoader -c esp32s3 build/fpga/colorlight-5a-75b-v8.0/surosoc.bit       # SRAM; -f writes the SPI flash
ISA=rv64e BOARD=5a-75b-v8.0 scripts/fpga/colorlight.sh hello  # -> build/fpga/colorlight-5a-75b-v8.0-rv64e/surosoc.bit
```

Colorlight builds enable Zmmul unless `ZMMUL=false` is set. `ISA=rv32i` (default), `rv32e`, `rv64i` or `rv64e` selects both CPU and firmware. Before the ALU changes, nextpnr reported 49.52 MHz for RV64I and 49.92 MHz for RV64E on the 5A-75B v8.0 with `hello` and 16 KiB RAM. These are post-route estimates, not measurements on a board.

The 5A-75B/E have no USB and their connector pins are buffered outputs, so the UART (115200 8N1) uses the two plain FPGA pins on header J19: the SoC transmits on DATA_LED- (the user-LED pin) and receives on KEY+ (the button pin). An ESP32-S3 running [esp32s3-jtag](https://github.com/emard/esp32s3-jtag) provides both the JTAG cable (openFPGALoader's `esp32s3`) and a USB serial port:

| ESP32-S3 | Colorlight |
|---|---|
| GPIO1 / GPIO2 / GPIO3 | JTAG TCK / TMS / TDI |
| GPIO4 | JTAG TDO |
| GPIO44 (RX) | J19 DATA_LED- (SoC TX) |
| GPIO43 (TX) | J19 KEY+ (SoC RX) |
| GND | GND |

Open the serial port before loading the bitstream: `hello` prints its greeting once after configuration, then echoes what you type.
