package surov3

import spinal.core._

/** Machine-mode CSRs and interrupt inputs (SurovConfig.enableTraps).
  *
  * M-mode only: mtvec is direct-mode, mtval reads zero, mcycle/minstret are read-only.
  * Unimplemented CSRs and writes to read-only CSRs raise illegal-instruction traps.
  */
class MachineState(cfg: SurovConfig) extends Area {
  val timerIrq    = in Bool()
  val externalIrq = in Bool()
  val softwareIrq = in Bool()

  val mie  = Reg(Bool()) init(False) // mstatus.MIE
  val mpie = Reg(Bool()) init(False) // mstatus.MPIE
  val msie, mtie, meie = Reg(Bool()) init(False)
  val mtvec    = Reg(UInt(cfg.xlen - 2 bits)) init(0)
  val mscratch = Reg(Bits(cfg.xlen bits)) init(0)
  val mepc     = Reg(UInt(cfg.xlen - 2 bits)) init(0)
  val mcauseInterrupt = Reg(Bool()) init(False)
  val mcauseCode      = Reg(UInt(4 bits)) init(0)

  // Set when the instruction in slot 0 is an injected interrupt rather than fetched.
  val injected      = Reg(Bool()) init(False)
  val injectedCause = Reg(UInt(4 bits)) init(0)

  val interruptPending = mie && ((externalIrq && meie) || (softwareIrq && msie) || (timerIrq && mtie))
  val interruptCause = UInt(4 bits)
  interruptCause := 7
  when(softwareIrq && msie) { interruptCause := 3 }
  when(externalIrq && meie) { interruptCause := 11 }

  private def w(x: Bits): Bits = x.resize(cfg.xlen bits)
  def mstatus: Bits = w(B"11" ## B(0, 3 bits) ## mpie ## B(0, 3 bits) ## mie ## B(0, 3 bits))
  def mieReg: Bits = w(meie ## B(0, 3 bits) ## mtie ## B(0, 3 bits) ## msie ## B(0, 3 bits))
  def mip: Bits = w(externalIrq ## B(0, 3 bits) ## timerIrq ## B(0, 3 bits) ## softwareIrq ## B(0, 3 bits))
  def misa: Bits = B((BigInt(cfg.xlen / 32) << (cfg.xlen - 2)) |
    (if (cfg.regCount == 16) 1 << 4 else 1 << 8), cfg.xlen bits)

  /** (value, exists) for a CSR read. */
  def read(addr: UInt, mcycle: Option[UInt], minstret: Option[UInt]): (Bits, Bool) = {
    val value = Bits(cfg.xlen bits)
    val exists = Bool()
    value := 0
    exists := True
    switch(addr) {
      is(0x300) { value := mstatus }
      is(0x301) { value := misa }
      is(0x304) { value := mieReg }
      is(0x305) { value := mtvec.asBits ## B"00" }
      is(0x340) { value := mscratch }
      is(0x341) { value := mepc.asBits ## B"00" }
      is(0x342) { value := mcauseInterrupt ## B(0, cfg.xlen - 5 bits) ## mcauseCode }
      is(0x343, 0xF11, 0xF12, 0xF13, 0xF14) { value := 0 } // mtval, mvendorid, marchid, mimpid, mhartid
      is(0x344) { value := mip }
      for (cyc <- mcycle; ret <- minstret) {
        is(rv.CSR_CYCLE, rv.CSR_TIME, rv.CSR_MCYCLE) { value := cyc.resize(cfg.xlen).asBits }
        if (cfg.xlen == 32) is(rv.CSR_CYCLEH, rv.CSR_TIMEH, rv.CSR_MCYCLEH) { value := cyc(63 downto 32).asBits }
        is(rv.CSR_INSTRET, rv.CSR_MINSTRET) { value := ret.resize(cfg.xlen).asBits }
        if (cfg.xlen == 32) is(rv.CSR_INSTRETH, rv.CSR_MINSTRETH) { value := ret(63 downto 32).asBits }
      }
      default { exists := False }
    }
    (value, exists)
  }

  def write(addr: UInt, v: Bits): Unit = switch(addr) {
    is(0x300) { mie := v(3); mpie := v(7) }
    is(0x304) { msie := v(3); mtie := v(7); meie := v(11) }
    is(0x305) { mtvec := v(cfg.xlen - 1 downto 2).asUInt }
    is(0x340) { mscratch := v }
    is(0x341) { mepc := v(cfg.xlen - 1 downto 2).asUInt }
    is(0x342) { mcauseInterrupt := v.msb; mcauseCode := v(3 downto 0).asUInt }
  }
}

object Cause {
  val IllegalInstruction = 2
  val Breakpoint = 3
  val MachineEcall = 11
}

/** SYSTEM opcode with traps: CSR instructions, ECALL/EBREAK/MRET/WFI and injected
  * interrupts. Trap entry fetches mtvec in one stage and jumps in the next.
  * Installed as the opcode switch default: any other opcode is an illegal instruction.
  */
class MachineSysImpl(p: Pipeline) extends InstImpl(p) {
  override def opcode: Opcode.E = Opcode.Sys
  override def getReadsS1(c: IExContext): Bits = ~B(0, p.cfg.regCount bits)
  override def getWritesS1(c: IExContext): Bits = ~B(0, p.cfg.regCount bits)
  override def getStageMemX(ss: SoftStage): Bool = True
  override def getWillMemX(ss: SoftStage): Bool = True

  private val m = p.machine.get

  private case class Decoded(c: IExContext) {
    val f3 = rv.funct3(c.ir)
    val sys = c.ir(6 downto 0) === B(0x73, 7 bits)
    // ECALL/EBREAK/MRET/WFI, an injected interrupt, or (not SYSTEM) an illegal opcode
    val priv = !sys || f3 === 0
    val plain = sys && !m.injected && c.ir(19 downto 7) === 0
    val imm = c.ir(31 downto 20)
    val ecall  = priv && plain && imm === 0x000
    val ebreak = priv && plain && imm === 0x001
    val mret   = priv && plain && imm === 0x302
    val wfi    = priv && plain && imm === 0x105
  }

  override def getS1(c: IExContext): Unit = {
    val d = Decoded(c)
    when(d.priv) {
      when(m.injected) { p.trapEnter(c, m.injectedCause, interrupt = True) }
      .elsewhen(d.ecall) { p.trapEnter(c, U(Cause.MachineEcall), interrupt = False) }
      .elsewhen(d.ebreak) { p.trapEnter(c, U(Cause.Breakpoint), interrupt = False) }
      .elsewhen(d.mret) {
        p.fetch_jump(c, m.mepc @@ U(0, 2 bits))
        p.nextStage(c.id)
      }
      .elsewhen(d.wfi) { p.finish(c.id) }
      .otherwise { p.trapEnter(c, U(Cause.IllegalInstruction), interrupt = False) }
    } otherwise {
      c.r1 := c.rf1.readReq(rv.rs1(c.ir).resized).asUInt
      p.nextStage(c.id)
    }
  }

  override def getS2(c: IExContext): Unit = {
    val d = Decoded(c)
    when(d.priv) {
      when(d.mret) {
        m.mie := m.mpie
        m.mpie := True
        p.take_jump(c)
      } otherwise {
        p.take_jump(c, retire = false)
      }
    } otherwise {
      val addr = rv.csr(c.ir)
      val zimm = rv.rs1(c.ir).resize(p.cfg.xlen bits)
      val src = Mux(d.f3(2), zimm, rs1(c)).asBits
      val (old, exists) = m.read(addr, p.mcycle, p.minstret)
      val writes = d.f3(1 downto 0) === 1 || rv.rs1(c.ir) =/= 0
      when(!exists || (writes && addr(11 downto 10) === 3)) {
        p.trapEnter(c, U(Cause.IllegalInstruction), interrupt = False)
      } otherwise {
        val updated = Bits(p.cfg.xlen bits)
        switch(d.f3(1 downto 0)) {
          is(1) { updated := src }
          is(2) { updated := old | src }
          default { updated := old & ~src }
        }
        when(writes) { m.write(addr, updated) }
        c.rf1.write(rv.rd(c.ir).resized, old, guardZero = true)
        p.finish(c.id)
      }
    }
  }

  // Only reached after an illegal CSR access trapped in S2.
  override def getS3(c: IExContext): Unit = p.take_jump(c, retire = false)
}
