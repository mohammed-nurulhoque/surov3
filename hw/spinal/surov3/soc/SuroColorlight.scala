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
case class SuroColorlight(socCfg: SuroSocConfig, hasLed: Boolean, oled: Boolean = false) extends Component {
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

  val soc = socDomain(SuroSoc(if (oled) socCfg.copy(gpioWidth = 11) else socCfg))
  soc.io.uart.rxd := (if (oled) True else io.uart_rx)
  io.uart_tx := soc.io.uart.txd
  led_n.foreach(_ := !soc.io.gpioOut(0))
  if (!oled) soc.io.gpioIn := 0
  else {
    // J1: mode 0, 6.25 MHz, MSB first. Each toggle of GPIO[10] sends one byte.
    val oled_clk = out(Bool()).setName("oled_clk")
    val oled_din = out(Bool()).setName("oled_din")
    val oled_cs_n = out(Bool()).setName("oled_cs_n")
    val oled_dc = out(Bool()).setName("oled_dc")
    val oled_rst_n = out(Bool()).setName("oled_rst_n")
    val spi = socDomain(new Area {
      val gpio = soc.io.gpioOut
      val seen = Reg(Bool()) init(False)
      val phase = Reg(UInt(5 bits)) init(0)
      val shift = Reg(Bits(8 bits)) init(0)
      val dc = Reg(Bool()) init(False)
      val busy = Reg(Bool()) init(False)
      when(busy) {
        phase := phase + 1
        when(phase(1 downto 0) === 3) { shift := shift(6 downto 0) ## False }
        when(phase.andR) { busy := False }
      } elsewhen(gpio(10) =/= seen) {
        seen := gpio(10)
        dc := gpio(8)
        shift := gpio(7 downto 0)
        busy := True
      }
      oled_clk := phase(1)
      oled_din := shift.msb
      oled_cs_n := !busy
      oled_dc := dc
      oled_rst_n := gpio(9)
      soc.io.gpioIn := (io.uart_rx ## busy).resize(11)
    })
  }
}
