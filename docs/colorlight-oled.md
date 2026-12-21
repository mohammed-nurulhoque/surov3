# SuroV3 on Colorlight 5A-75B v8.2 + Waveshare 0.96″ OLED

The FPGA runs RV32E + Zmmul, synchronous register file, 25 MHz, 16 KiB on-chip
RAM. C firmware renders a rotating double cube, moving mountains and a trefoil
into a 1 KiB framebuffer. The only display hardware in the FPGA is an SPI
serializer. The ESP32-S3 Super Mini is a JTAG cable, not a graphics processor.

## 1. Prepare JTAG

**Super Mini right-hand header (GPIO13–10):** use `sw/s3-jtag`, not the
GPIO1–4 `bridge.bin` below. TCK=13, TMS=12, TDI=11, TDO=10 (input).
Disconnect all peripherals before entering ROM download mode. Check flash
capacity (at least 4 MiB), back up existing firmware and verify the backup
before installing. Build with `pio run -d sw/s3-jtag`; the merged image
for address 0 is `build/fpga/s3-jtag/build/supermini/firmware.factory.bin`.
Do not wire GPIO10 to FPGA TDO while running unknown firmware.

### Alternative: GPIO1–4 only

If the S3 already worked as an `esp32s3` cable, **skip reinstalling it**. The
USB device ID alone does not prove that the external JTAG bridge is installed.
If your old setup used a different firmware, check its pin mapping first.

For a blank S3, connect just its native USB data port. Hold BOOT, tap RESET,
release BOOT. From the repo root on macOS:

```sh
bash scripts/fpga/oled.sh bridge  # only needed if build/fpga/esp32s3 isn't prepared
esp=build/fpga/esp32s3
"$esp/venv/bin/python" -m serial.tools.list_ports
port=/dev/cu.usbmodemXXXX        # replace with the S3's actual port
"$esp/venv/bin/python" -m esptool --chip esp32s3 --port "$port" flash_id
```

The following **replaces the ESP application and partition table**. Back up
anything important first. Use only with an ordinary unlocked development board.
Skip if you have a working cable.

```sh
"$esp/venv/bin/python" -m esptool --chip esp32s3 --port "$port" write_flash 0x0 "$esp/bridge.bin"
```

Tap RESET with BOOT released. Disconnect power before wiring. This uses
[emard's bridge](https://github.com/emard/esp32s3-jtag), not the factory
USB-JTAG interface to the ESP's own CPU.

## 2. Wire with all power off

Use a separate regulated 5 V supply at the Colorlight power input. Power the
S3 via USB, **join grounds only**, and do not join their positive rails.
Use short jumpers. Connect by signal labels; check header orientation and
pin 1 on your board. JTAG is 3.3 V:

- Right-hand firmware: GPIO13 → J27 TCK, GPIO12 → J31 TMS, GPIO11 → J32 TDI, GPIO10 ← J30 TDO.
- Alternative stock emard firmware only: GPIO1 → TCK, GPIO2 → TMS, GPIO3 → TDI, GPIO4 ← TDO.
- S3 GND → Colorlight GND. Leave GPIO5 and JTAG 3V3 disconnected.
- Optional: GPIO44 (RX) ← J19 DATA_LED− for 115200 8N1 telemetry. Leave
  GPIO43 disconnected: KEY+ is the active-low scene button, not UART RX here.

Use the [Waveshare 0.96inch OLED Module](https://www.waveshare.com/wiki/0.96inch_OLED_Module)
with SSD1315 and **factory 4-wire SPI** (R1 fitted, R2 open). Confirm your
module explicitly accepts 5 V power and 5 V logic. **J1 is buffered to 5 V**:
never connect J1 data lines directly to the ESP or a 3.3 V-only OLED.
For a 3.3 V-only display use a proper level translator and matching supply.

- OLED VCC → regulated +5 V at the Colorlight power input, **not J1**.
- OLED GND → J1 pin 4 (verify ground before connecting).
- OLED DIN → J1 pin 1 (R0, C4); CLK → J1 pin 2 (G0, D4).
- OLED CS → J1 pin 3 (B0, E4); DC → J1 pin 5 (R1, D3).
- OLED RST → J1 pin 6 (G1, F5).

Only the first three pairs of J1 are used. Do not use the HUB75 pin labeled
CLK for this design. References: [LiteX revision map](https://github.com/litex-hub/litex-boards/blob/master/litex_boards/platforms/colorlight_5a_75b.py)
and [5A-75B v8.0 buffer and connector notes](https://github.com/q3k/chubby75/blob/master/5a-75b/hardware_V8.0.md)
(LiteX uses the same J1 map for v8.2).

## 3. Run

Power the Colorlight and OLED together, then connect the ESP USB. Close
serial monitors before loading. From the repository root:

```sh
bash scripts/fpga/oled.sh detect    # expect one Lattice ECP5-25F
bash scripts/fpga/oled.sh load      # SRAM only; no flash overwrite
```

Stop if detection fails or identifies the wrong FPGA. Check TDI/TDO, ground,
bridge firmware and cable length; try `JTAG_HZ=500000 bash scripts/fpga/oled.sh detect`.
Power cycling restores the previous FPGA flash image. Reload after each cycle.

Expect the title for three seconds, then ten seconds per animation, looping.
Press the Colorlight user button to advance. FPS is measured over approximately
one second and capped at 40 by the frame pacer. A blank screen with UART
telemetry usually means power, SPI strap, pin ordering or reset trouble.
Check J1 pin 6 goes high after reset and pin 2 has 6.25 MHz bursts.

## Rebuild and verify without hardware

```sh
bash scripts/fpga/oled.sh build
bash scripts/fpga/oled.sh test
out=build/fpga/colorlight-5a-75b-v8.2-rv32e-zmmul-oled
python3 scripts/fpga/oled-preview.py "$out/frames.bin" | magick pgm:- -sample 300% build/fpga/oled.png
```

`surosoc.bit` in `$out` includes the firmware. Verilator boots the actual
hardware binary, checks SPI byte framing, page addresses and changing frames,
and pulses KEY+ three times. Only the optional preview needs ImageMagick.
This test does not emulate panel electronics or validate physical wiring.
