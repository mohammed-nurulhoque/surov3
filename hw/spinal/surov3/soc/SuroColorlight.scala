package surov3.soc

import spinal.core._
import spinal.lib._
import surov3._

/** SuroSoc on a Colorlight ECP5 board with a 25 MHz oscillator: the 5A-75B/5A-75E LED
  * receiver cards or the i5/i9 modules. Pin constraints are written per board revision
  * by scripts/fpga/colorlight.sh.
  *
  * The 5A-75B/E have no USB and their connector pins are buffered outputs, so, as in
  * LiteX, the UART uses the two plain FPGA pins on header J19: TX on the user-LED pin
  * (DATA_LED-), RX on the button pin (KEY+). Boards with separate UART pins (i5/i9)
  * also drive their user LED from gpioOut[0] (`hasLed`).
  */
case class SuroColorlight(socCfg: SuroSocConfig, hasLed: Boolean) extends Component {
  val io = new Bundle {
    val clk25   = in Bool()
    val uart_tx = out Bool()
    val uart_rx = in Bool()
  }
  noIoPrefix()
  val led_n = Option.when(hasLed)(out Bool())

  val clkHz = FixedFrequency(25 MHz)
  // No reset pin: hold reset for 16 cycles after configuration (registers start at
  // their init values).
  val boot = ClockDomain(io.clk25, frequency = clkHz, config = ClockDomainConfig(resetKind = BOOT))
  val por = boot on new Area {
    val count = Reg(UInt(4 bits)) init(0)
    val done = count.andR
    when(!done) { count := count + 1 }
    val reset = RegNext(!done) init(True)
  }
  val socDomain = ClockDomain(io.clk25, reset = por.reset, frequency = clkHz,
    config = ClockDomainConfig(resetKind = SYNC, resetActiveLevel = HIGH))

  val soc = socDomain(SuroSoc(socCfg))
  soc.io.uart.rxd := io.uart_rx
  io.uart_tx := soc.io.uart.txd
  led_n.foreach(_ := !soc.io.gpioOut(0))
  soc.io.gpioIn := 0
}
