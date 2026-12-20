package surov3.soc

import spinal.core._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.com.uart._
import surov3._

/** Minimal microcontroller around the core.
  *
  * Memory map:
  *   0x0000_0000  RAM (instructions + data, `ramBytes`)
  *   0x1000_0000  I/O registers (see [[SuroSoc.IoReg]])
  *
  * The core's memory ports behave like synchronous SRAM (data the cycle after the
  * request), so the I/O registers answer with the same one-cycle latency and no
  * handshake is needed.
  */
case class SuroSocConfig(
  core: SurovConfig = SurovConfig(syncRF = true, resetVector = 0, enableTraps = true),
  ramBytes: Int = 4096,
  uartBaud: Int = 115200,
  gpioWidth: Int = 8,
  timerWidth: Int = 64,
  ramInit: Option[String] = None, // flat binary loaded at address 0
) {
  require(core.issueWidth == 1, "SuroSoc supports issueWidth = 1")
  require(isPow2(ramBytes), "ramBytes must be a power of two")
  require(timerWidth == 32 || timerWidth == 64)
}

object SuroSoc {
  val IoBase = 0x10000000L

  /** I/O register byte offsets from IoBase. */
  object IoReg {
    val UartData   = 0x00 // W: push TX byte. R: pop RX byte, bit 31 set if RX was empty
    val UartStatus = 0x04 // R: bit 0 TX FIFO has room, bit 1 RX data available
    val GpioOut    = 0x08 // RW
    val GpioIn     = 0x0C // R
    val Mtime      = 0x10 // R, low word
    val MtimeH     = 0x14 // R, high word (0 if timerWidth = 32)
    val Mtimecmp   = 0x18 // RW, timer interrupt pending while mtime >= mtimecmp
    val MtimecmpH  = 0x1C // RW
    val SimHalt    = 0x20 // W: simulation stops with exit code = value (no effect in hardware)
  }

  def loadWords(path: String, words: Int, wordBytes: Int = 4): Seq[BigInt] = {
    val bytes = java.nio.file.Files.readAllBytes(java.nio.file.Paths.get(path))
    require(bytes.length <= words * wordBytes, s"$path (${bytes.length} bytes) does not fit in ${words * wordBytes} bytes of RAM")
    (0 until words).map { i =>
      (0 until wordBytes).foldLeft(BigInt(0)) { (acc, b) =>
        val idx = i * wordBytes + b
        if (idx < bytes.length) acc | (BigInt(bytes(idx) & 0xff) << (8 * b)) else acc
      }
    }
  }
}

case class SuroSoc(cfg: SuroSocConfig) extends Component {
  import SuroSoc._

  val io = new Bundle {
    val uart     = master(Uart())
    val gpioOut  = out Bits(cfg.gpioWidth bits)
    val gpioIn   = in Bits(cfg.gpioWidth bits)
    val timerIrq = out Bool() // for when the core gains interrupt support
    val uartIrq  = out Bool()
  }

  val cpu = Surov3_RF_Top(cfg.core)
  val ram = Mem(Bits(cfg.core.xlen bits), cfg.ramBytes / cfg.core.dataBytes).simPublic
  cfg.ramInit.foreach(f => ram.initBigInt(loadWords(f, ram.wordCount, cfg.core.dataBytes)))

  val imem = cpu.imemIF
  Utils.connectFetch(ram, imem)
  imem.ready.foreach(_ := True)

  val dmem = cpu.dmemIF
  dmem.ready.foreach(_ := True)
  // The MMIO ABI stays 32-bit. Select the requested half of an RV64 bus beat.
  val upper = if (cfg.core.xlen == 64) !dmem.wmask.get(3 downto 0).orR else False
  val byteAddr = if (cfg.core.xlen == 64) dmem.addr @@ upper @@ U(0, 2 bits) else dmem.addr @@ U(0, 2 bits)
  val isIo = byteAddr(cfg.core.xlen - 1 downto 28) === (IoBase >> 28)
  val ramData = ram.readWriteSync(
    address = dmem.addr.resized,
    data = dmem.writeData.get,
    enable = dmem.valid && !isIo,
    write = dmem.wren.get,
    mask = dmem.wmask.get
  )
  val ioData = Reg(Bits(32 bits)) init(0)
  val ioSelected = RegNextWhen(isIo, dmem.valid) init(False)
  val ioResponse = if (cfg.core.xlen == 64) ioData ## ioData else ioData
  dmem.readData := ioSelected ? ioResponse | ramData

  // --- UART (8N1) with small TX/RX FIFOs
  val uart = UartCtrl(UartCtrlInitConfig(
    baudrate = cfg.uartBaud, dataLength = 7, parity = UartParityType.NONE, stop = UartStopType.ONE))
  io.uart <> uart.io.uart
  val txFifo = StreamFifo(Bits(8 bits), 4)
  txFifo.io.pop >> uart.io.write
  val rx = uart.io.read.queue(4)

  // --- GPIO
  val gpioOut = Reg(Bits(cfg.gpioWidth bits)) init(0)
  io.gpioOut := gpioOut
  val gpioIn = BufferCC(io.gpioIn)

  // --- Machine timer (CLINT-style mtime/mtimecmp)
  val mtime = Reg(UInt(cfg.timerWidth bits)) init(0)
  mtime := (if (cfg.timerWidth > 32) Utils.splitIncrement(mtime, U(1)) else mtime + 1)
  val mtimecmp = Reg(UInt(cfg.timerWidth bits)) init(U(cfg.timerWidth bits, default -> True))
  io.timerIrq := RegNext(mtime >= mtimecmp) init(False)
  io.uartIrq := rx.valid
  for (i <- cpu.irq) {
    i.timer := io.timerIrq
    i.external := io.uartIrq
    i.software := False
  }

  val simHalt = Reg(Bits(32 bits)) init(0) simPublic
  val simHalted = Reg(Bool()) init(False) simPublic

  // --- I/O register file
  val wdata = if (cfg.core.xlen == 64) dmem.writeData.get.subdivideIn(32 bits)(upper.asUInt)
              else dmem.writeData.get
  txFifo.io.push.valid := False
  txFifo.io.push.payload := wdata(7 downto 0)
  rx.ready := False
  def word(v: Bits): Bits = v.resize(32 bits)
  when(dmem.valid && isIo) {
    val offset = byteAddr(7 downto 0)
    when(dmem.wren.get) {
      switch(offset) {
        is(IoReg.UartData) { txFifo.io.push.valid := True }
        is(IoReg.GpioOut)  { gpioOut := wdata.resized }
        is(IoReg.Mtimecmp) { mtimecmp(31 downto 0) := wdata.asUInt }
        if (cfg.timerWidth > 32) is(IoReg.MtimecmpH) { mtimecmp(63 downto 32) := wdata.asUInt }
        is(IoReg.SimHalt)  { simHalt := wdata; simHalted := True }
      }
    } otherwise {
      ioData := 0
      switch(offset) {
        is(IoReg.UartData) {
          ioData := word(!rx.valid ## B(0, 23 bits) ## rx.payload)
          rx.ready := True
        }
        is(IoReg.UartStatus) { ioData := word(rx.valid ## txFifo.io.push.ready) }
        is(IoReg.GpioOut)    { ioData := word(gpioOut) }
        is(IoReg.GpioIn)     { ioData := word(gpioIn) }
        is(IoReg.Mtime)      { ioData := mtime(31 downto 0).asBits }
        is(IoReg.Mtimecmp)   { ioData := mtimecmp(31 downto 0).asBits }
        if (cfg.timerWidth > 32) {
          is(IoReg.MtimeH)    { ioData := mtime(63 downto 32).asBits }
          is(IoReg.MtimecmpH) { ioData := mtimecmp(63 downto 32).asBits }
        }
      }
    }
  }
}
