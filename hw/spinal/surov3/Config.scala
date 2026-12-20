package surov3

import spinal.core._
import spinal.core.sim._

object Config {
  def spinal = SpinalConfig(
    targetDirectory = "hw/gen",
    defaultConfigForClockDomains = ClockDomainConfig(
      resetActiveLevel = HIGH
    ),
    onlyStdLogicVectorAtTopLevelIo = false,
    genLineComments = true,
    keepAll = true
  )

  // Verilator >= 5.04x warns (UNOPTPUBLIC) on every simPublic signal, which Spinal treats as fatal.
  def sim = SimConfig.withConfig(spinal).addSimulatorFlag("-Wno-fatal")
}
