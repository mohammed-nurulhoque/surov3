package surov3

import spinal.core._

/** RISC-V Formal Interface (riscv-formal) record of one retired instruction. */
case class RvfiPort(xlen: Int) extends Bundle {
  val valid = Bool()
  val order = UInt(64 bits)
  val insn = Bits(32 bits)
  val trap, halt, intr = Bool()
  val mode, ixl = Bits(2 bits)
  val rs1_addr, rs2_addr = UInt(5 bits)
  val rs1_rdata, rs2_rdata = Bits(xlen bits)
  val rd_addr = UInt(5 bits)
  val rd_wdata = Bits(xlen bits)
  val pc_rdata, pc_wdata = UInt(xlen bits)
  val mem_addr = UInt(xlen bits)
  val mem_rmask, mem_wmask = Bits(xlen / 8 bits)
  val mem_rdata, mem_wdata = Bits(xlen bits)
}

/** Builds the RVFI record (SurovConfig.rvfi, issueWidth = 1) by observing the
  * register-file and data-memory ports and the retire/jump signals. It drives nothing
  * back into the core, so the verified logic is the logic of the normal build.
  *
  * An instruction's effects are spread over its stages: each register read, rd write
  * and memory access is captured when it happens and merged with the current cycle's
  * activity when the instruction retires. Memory addresses are word aligned
  * (RISCV_FORMAL_ALIGNED_MEM); loads report the whole word as read.
  */
class RvfiTracker(p: Pipeline) extends Area {
  private val cfg = p.cfg
  private val c = p.pipes(0)
  val port = RvfiPort(cfg.xlen)

  private val rs1 = rv.rs1(c.ir)
  private val rs2 = rv.rs2(c.ir)
  private val regBits = log2Up(cfg.regCount)

  // Instruction boundary: the instruction in slot 0 finishes (retires, traps or is
  // replaced by an injected interrupt) this cycle.
  private val ending = p.occupied(0) && p.finished(0)
  private val trapEnd = p.rvfiTrapEnd.get(0)
  private val injected = p.machine.map(_.injected).getOrElse(False)

  // Register reads: (hit, address, data) as visible this cycle. A synchronous read
  // issued in its instruction's last cycle (e.g. the zero-guarded write of rd = x0)
  // answers after that instruction is gone and is dropped.
  private def readObservation(port: PortIF): (Bool, UInt, Bits) = {
    val read = port.valid && port.wren.map(!_).getOrElse(True)
    if (cfg.syncRF) (RegNext(read && !ending) init(False), RegNext(port.addr), port.readData)
    else (read, port.addr, port.readData)
  }
  // A bypass consumes r1 in S2 without issuing a physical rs1 read.
  private val reads = Seq(readObservation(c.rf1)) ++ c.rf2.map(readObservation) ++
    Option.when(cfg.enableForward)((c.forwarded && c.stage === Stage.S2, rs1.resize(regBits), c.r1.asBits))

  private class Operand(field: UInt) {
    val held = Reg(Bool()) init(False)
    val heldData = Reg(Bits(cfg.xlen bits))
    val nowHit = Bool()
    val nowData = Bits(cfg.xlen bits)
    nowHit := False
    nowData.assignDontCare()
    for ((hit, addr, data) <- reads) when(hit && addr === field.resize(regBits)) {
      nowHit := True
      nowData := data
    }
    when(nowHit) { held := True; heldData := nowData }
    when(ending) { held := False }
    val valid = nowHit || held
    val data = nowHit ? nowData | heldData
  }
  private val op1 = new Operand(rs1)
  private val op2 = new Operand(rs2)

  // rd write (x0 writes are suppressed by the port's zero guard).
  private val rdNow = c.rf1.wren.get
  private val rdHeld = Reg(Bool()) init(False)
  private val rdHeldAddr = Reg(UInt(regBits bits))
  private val rdHeldData = Reg(Bits(cfg.xlen bits))
  when(rdNow) { rdHeld := True; rdHeldAddr := c.rf1.addr; rdHeldData := c.rf1.writeData.get }
  when(ending) { rdHeld := False }
  private val rdValid = rdNow || rdHeld
  private val rdAddr = rdNow ? c.rf1.addr | rdHeldAddr
  private val rdData = rdNow ? c.rf1.writeData.get | rdHeldData

  // Data memory: a read returns the cycle after its request; writes take one cycle.
  private val dmem = p.dmem
  private val memWrite = dmem.valid && dmem.wren.get
  private val memReadReq = dmem.valid && !dmem.wren.get
  private val memReadResp = RegNext(memReadReq) init(False)
  private val memReadAddr = RegNextWhen(dmem.addr, memReadReq)
  private val memReadHeld = Reg(Bool()) init(False)
  private val memHeldData = Reg(Bits(cfg.xlen bits))
  when(memReadResp) { memReadHeld := True; memHeldData := dmem.readData }
  when(ending) { memReadHeld := False }
  private val memRead = memReadResp || memReadHeld

  // A trap entry ends the trapping instruction (reported with trap set) or the
  // injected interrupt slot (not an instruction, not reported); either way the next
  // reported instruction is the first one of the handler.
  private val order = Reg(UInt(64 bits)) init(0)
  private val handlerNext = Reg(Bool()) init(False)
  // The first slot after reset holds the jal that fetches the reset vector: not a
  // program instruction.
  private val booted = Reg(Bool()) init(False)
  when(ending) { booted := True }
  port.valid := booted && (p.retiring(0) || (trapEnd && !injected))
  when(port.valid) { order := order + 1 }
  when(trapEnd) { handlerNext := True }.elsewhen(port.valid) { handlerNext := False }

  port.order := order
  port.insn := c.ir
  port.trap := (trapEnd && !injected) || p.trap(0)
  port.halt := False
  port.intr := handlerNext
  port.mode := B"11"
  port.ixl := B(cfg.xlen / 32, 2 bits)
  port.rs1_addr := op1.valid ? rs1 | U(0, 5 bits)
  port.rs2_addr := op2.valid ? rs2 | U(0, 5 bits)
  port.rs1_rdata := op1.valid ? op1.data | B(0, cfg.xlen bits)
  port.rs2_rdata := op2.valid ? op2.data | B(0, cfg.xlen bits)
  port.rd_addr := rdValid ? rdAddr.resize(5 bits) | U(0, 5 bits)
  port.rd_wdata := rdValid ? rdData | B(0, cfg.xlen bits)
  port.pc_rdata := c.pc
  // The core fetches the target with its low two bits cleared.
  port.pc_wdata := p.jumping ? p.pc2.clearedLow(2) | c.pc + 4
  port.mem_addr := (memWrite ? dmem.addr | memReadAddr) @@ U(0, log2Up(cfg.dataBytes) bits)
  port.mem_rmask := B(memRead, cfg.dataBytes)
  port.mem_wmask := memWrite ? dmem.wmask.get | B(0, cfg.dataBytes bits)
  port.mem_rdata := memReadResp ? dmem.readData | memHeldData
  port.mem_wdata := dmem.writeData.get
}
