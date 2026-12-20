package surov3.soc

import spinal.core._
import spinal.core.sim._
import surov3._

/** Runs an ELF on SuroSoc, printing everything the program sends over the UART.
  *
  * Usage: SuroSocSim [--ramBytes=4096] [--clockHz=12000000] [--uartBaud=115200]
  *                   [--maxCycles=N] [--wave] [core options] prog.elf
  * The run ends when the program writes SimHalt (exit code = written value).
  */
object SuroSocSim extends App {
  import sys.process._

  val opts = SurovConfig.parseOpts(args.toSeq)
  val clockHz = opts.get("clockHz").map(_.toLong).getOrElse(12000000L)
  val socCfg = SuroSocConfig(
    core = SurovConfig.fromArgs(Map("traps" -> "true") ++ opts).copy(resetVector = 0),
    ramBytes = opts.get("ramBytes").map(_.toInt).getOrElse(4096),
    uartBaud = opts.get("uartBaud").map(_.toInt).getOrElse(115200),
  )
  val maxCycles = opts.get("maxCycles").map(_.toLong).getOrElse(10000000L)
  val elf = args.filterNot(_.startsWith("--")).headOption.getOrElse(sys.error("usage: SuroSocSim prog.elf"))

  val bin = java.io.File.createTempFile("surosoc_", ".bin")
  bin.deleteOnExit()
  require(Seq(sys.env.getOrElse("RISCV_PREFIX", "riscv-none-elf-") + "objcopy", "-O", "binary", elf, bin.getPath).! == 0)
  val words = SuroSoc.loadWords(bin.getPath, socCfg.ramBytes / socCfg.core.dataBytes, socCfg.core.dataBytes)

  // UartCtrl samples each bit 8 times with an integer clock divider.
  val bitCycles = (clockHz / socCfg.uartBaud / 8) * 8

  var simCfg = Config.sim
    .withConfig(Config.spinal.copy(defaultClockDomainFrequency = FixedFrequency(clockHz Hz)))
    .workspaceName(s"SuroSoc_${socCfg.core.name}_${socCfg.ramBytes}")
  if (opts.contains("wave")) simCfg = simCfg.withFstWave

  simCfg.compile(SuroSoc(socCfg)).doSim { dut =>
    dut.io.uart.rxd #= true
    dut.io.gpioIn #= 0
    dut.clockDomain.assertReset()
    for ((w, i) <- words.zipWithIndex) dut.ram.setBigInt(i, w)
    dut.clockDomain.forkStimulus(period = 10)
    dut.clockDomain.waitSampling(4)
    dut.clockDomain.deassertReset()

    val output = new StringBuilder
    fork {
      while (true) {
        dut.clockDomain.waitSamplingWhere(!dut.io.uart.txd.toBoolean)
        dut.clockDomain.waitSampling((bitCycles / 2).toInt)
        var byte = 0
        for (i <- 0 until 8) {
          dut.clockDomain.waitSampling(bitCycles.toInt)
          if (dut.io.uart.txd.toBoolean) byte |= 1 << i
        }
        dut.clockDomain.waitSampling(bitCycles.toInt)
        print(byte.toChar)
        output.append(byte.toChar)
      }
    }

    var cycles = 0L
    while (!dut.simHalted.toBoolean && cycles < maxCycles) {
      dut.clockDomain.waitSampling(100)
      cycles += 100
    }
    // let the UART drain whatever is still in flight
    dut.clockDomain.waitSampling((bitCycles * 10 * 5).toInt)
    println()
    if (dut.simHalted.toBoolean) {
      val code = dut.simHalt.toLong
      println(s"RESULT ${if (code == 0) "PASS" else "FAIL"} $elf cycles=$cycles exit=$code")
      if (code == 0) simSuccess() else simFailure(s"exit code $code")
    } else {
      println(s"RESULT FAIL $elf reason=timeout after $maxCycles cycles")
      simFailure("timeout")
    }
  }
}
