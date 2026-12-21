package surov3.soc

import spinal.core._
import spinal.lib._
import surov3._

/** SuroSoc on a 1BitSquared iCEBreaker (iCE40UP5K, 12 MHz oscillator).
  * UART goes through the on-board FTDI; gpioOut[4:0] drives the PMOD2 LEDs,
  * gpioOut[5]/[6] the red/green user LEDs; gpioIn = {PMOD2 buttons, user button}.
  * Pin constraints: hw/fpga/icebreaker.pcf.
  */
case class SuroIceBreaker(socCfg: SuroSocConfig) extends Component {
  val io = new Bundle {
    val CLK    = in Bool()
    val RX     = in Bool()
    val TX     = out Bool()
    val BTN_N  = in Bool()
    val LEDR_N = out Bool()
    val LEDG_N = out Bool()
    val LED1, LED2, LED3, LED4, LED5 = out Bool()
    val BTN1, BTN2, BTN3 = in Bool()
  }
  noIoPrefix()

  val clkHz = FixedFrequency(12 MHz)
  // The iCE40 has no reset pin: hold reset for 16 cycles after configuration
  // (registers start at their init values) and while the user button is pressed.
  val boot = ClockDomain(io.CLK, frequency = clkHz, config = ClockDomainConfig(resetKind = BOOT))
  val por = boot on new Area {
    val count = Reg(UInt(4 bits)) init(0)
    val done = count.andR
    when(!done) { count := count + 1 }
    val reset = RegNext(!done || !BufferCC(io.BTN_N, init = True)) init(True)
  }
  val socDomain = ClockDomain(io.CLK, reset = por.reset, frequency = clkHz,
    config = ClockDomainConfig(resetKind = SYNC, resetActiveLevel = HIGH))

  val soc = socDomain(SuroSoc(socCfg))
  soc.io.uart.rxd := io.RX
  io.TX := soc.io.uart.txd
  val leds = soc.io.gpioOut
  Seq(io.LED1, io.LED2, io.LED3, io.LED4, io.LED5).zipWithIndex.foreach { case (l, i) => l := leds(i) }
  io.LEDR_N := !leds(5)
  io.LEDG_N := !leds(6)
  soc.io.gpioIn := (io.BTN3 ## io.BTN2 ## io.BTN1 ## !io.BTN_N).resized
}

/** Usage: SuroSocVerilog [--board=icebreaker|colorlight|none] [--ramBytes=4096]
  *                       [--ramInit=prog.bin] [--led=false] [--out=dir] [core options]
  * board=none emits the bare SoC (top SuroSoc) for integration in other designs.
  * --led (colorlight): the board has a user LED apart from the UART pins (i5/i9).
  */
object SuroSocVerilog extends App {
  val opts = SurovConfig.parseOpts(args.toSeq)
  val socCfg = SuroSocConfig(
    core = SurovConfig.fromArgs(Map("traps" -> "true") ++ opts).copy(resetVector = 0),
    ramBytes = opts.get("ramBytes").map(_.toInt).getOrElse(4096),
    ramInit = opts.get("ramInit"),
  )
  val board = opts.getOrElse("board", "icebreaker")
  val spinal = Config.spinal.copy(
    targetDirectory = opts.getOrElse("out", s"build/fpga/$board"),
    defaultClockDomainFrequency = FixedFrequency(12 MHz),
  )
  board match {
    case "icebreaker" => spinal.generateVerilog(SuroIceBreaker(socCfg))
    case "colorlight" =>
      spinal.generateVerilog(SuroColorlight(socCfg, hasLed = opts.get("led").exists(_.toBoolean),
        oled = opts.get("oled").exists(_.toBoolean)))
    case "none"       => spinal.generateVerilog(SuroSoc(socCfg))
    case b            => sys.error(s"unknown board $b")
  }
}
