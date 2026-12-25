package surov3

import spinal.core._
import spinal.core.sim._
import surov3.Utils._
import surov3.SoftStage.SoftS1

case class SurovConfig(
  regCount: Int = 32,
  enableDualPort: Boolean = false,
  issueWidth: Int = 1,
  enableForward: Boolean = false, // sequential rs1 bypass or slot 0 -> slot 1
  xlen: Int = 32,
  syncRF: Boolean = true,  // true = sync read (1 cycle latency), false = async read (combinational)
  enableZba: Boolean = false,  // Zba address generation extension (sh1add, sh2add, sh3add)
  enableCounters: Boolean = true,  // Zicntr cycle/instret (64-bit); reads return 0 when disabled
  // false: x0 relies on the RF being zero-initialized (FPGA RAM init, simulation).
  // true: reads of x0 are forced to zero (RF without power-on value, e.g. ASIC flops/SRAM).
  x0Guard: Boolean = false,
  resetVector: BigInt = 0x1000,
  // Machine mode: Zicsr, mtvec/mepc/mcause/mstatus/mie/mip/mscratch, ECALL/EBREAK/MRET,
  // illegal-instruction traps and timer/external/software interrupts.
  enableTraps: Boolean = false,
  // RISC-V Formal Interface output for riscv-formal (observation only).
  rvfi: Boolean = false,
  enableZmmul: Boolean = true, // MUL, MULH, MULHSU, MULHU and RV64 MULW (no division)
  enableBarrelShifter: Boolean = false, // complete ordinary shifts in one execute step
  enableSharedMul: Boolean = false, // one Booth unit for both slots of a two-wide group
  enableGroupForward: Boolean = false, // either outgoing rd -> either incoming rs1
) {
  require(xlen == 32 || xlen == 64, "xlen must be 32 or 64")
  require(regCount == 16 || regCount == 32, "regCount must be 16 (E) or 32 (I)")
  require(resetVector >= 0 && resetVector.bitLength <= xlen && resetVector % 4 == 0,
    "resetVector must be word aligned and fit XLEN")
  require(!enableTraps || issueWidth == 1, "enableTraps requires issueWidth = 1")
  require(!rvfi || issueWidth == 1, "rvfi requires issueWidth = 1")
  require(!enableForward || ((issueWidth == 1 || issueWidth == 2) && !enableDualPort),
    "enableForward requires issueWidth = 1 or 2 and a single RF port per slot")
  require(!enableSharedMul || (issueWidth == 2 && enableZmmul),
    "enableSharedMul requires issueWidth = 2 and Zmmul")
  require(!enableGroupForward || (issueWidth == 2 && !enableDualPort),
    "enableGroupForward requires issueWidth = 2 and a single RF port per slot")
  val sequentialForward = enableForward && issueWidth == 1
  val pairForward = enableForward && issueWidth == 2
  val dispatchForward = sequentialForward || enableGroupForward

  // RV64 still fetches four bytes per instruction.
  val fetchBytes = 4 * issueWidth
  val dataBytes = xlen / 8
  val lineBytes = fetchBytes.max(dataBytes)

  def name: String =
    (if (xlen == 64) "rv64_" else "") +
    s"w${issueWidth}_r${regCount}_${if (enableDualPort) "dp" else "sp"}_${if (syncRF) "sync" else "async"}" +
    (if (enableZba) "_zba" else "") + (if (!enableCounters) "_nocnt" else "") + (if (x0Guard) "_x0g" else "") +
    (if (enableTraps) "_trap" else "") + (if (rvfi) "_rvfi" else "") +
    (if (enableZmmul) "_zmmul" else "") + (if (enableBarrelShifter) "_barrel" else "") +
    (if (enableForward) "_fwd" else "") + (if (enableGroupForward) "_gfwd" else "") +
    (if (enableSharedMul) "_sharedmul" else "")
}

object SurovConfig {
  /** Build a config from `--key=value` style options (unknown keys are ignored). */
  def fromArgs(opts: Map[String, String]): SurovConfig = {
    def bool(k: String, d: Boolean) = opts.get(k).map(_.toBoolean).getOrElse(d)
    def int(k: String, d: Int) = opts.get(k).map(_.toInt).getOrElse(d)
    val d = SurovConfig()
    SurovConfig(
      xlen           = int("xlen", d.xlen),
      regCount       = int("regCount", d.regCount),
      enableDualPort = bool("dualPort", d.enableDualPort),
      issueWidth     = int("issueWidth", d.issueWidth),
      enableForward  = bool("forward", d.enableForward),
      enableGroupForward = bool("groupForward", d.enableGroupForward),
      syncRF         = bool("syncRF", d.syncRF),
      enableZba      = bool("zba", d.enableZba),
      enableZmmul    = bool("zmmul", d.enableZmmul),
      enableSharedMul = bool("sharedMul", d.enableSharedMul),
      enableBarrelShifter = bool("barrelShifter", d.enableBarrelShifter),
      enableCounters = bool("counters", d.enableCounters),
      x0Guard        = bool("x0Guard", d.x0Guard),
      enableTraps    = bool("traps", d.enableTraps),
      rvfi           = bool("rvfi", d.rvfi),
      resetVector    = opts.get("resetVector").map { s =>
        if (s.startsWith("0x")) BigInt(s.drop(2), 16) else BigInt(s)
      }.getOrElse(d.resetVector),
    )
  }

  def parseOpts(args: Seq[String]): Map[String, String] =
    args.filter(_.startsWith("--")).map { arg =>
      val parts = arg.drop(2).split("=", 2)
      parts(0) -> (if (parts.length > 1) parts(1) else "true")
    }.toMap
}

/** Unified synchronous port interface for register file and memory access.
  * @param dataWidth    Width of data bus in bits
  * @param addrWidth    Width of address bus in bits
  * @param writable     Whether write operations are supported
  * @param isByteAddress If true, addresses are byte addresses (shifted for word access)
  * @param extendWidth  Target width for sign extension in readRsp (typically xlen)
  * @param hasReady     Whether to include ready signal (for memory handshake)
  */
class PortIF(
  val dataWidth: Int,
  val addrWidth: Int,
  val writable: Boolean = true,
  val isByteAddress: Boolean = false,
  val extendWidth: Int = 32,
  val hasReady: Boolean = false,
) extends Bundle {
  val addr = out UInt(addrWidth bits)
  val valid = out Bool()
  val readData = in Bits(dataWidth bits)
  val wren = Option.when(writable)(out Bool())
  val writeData = Option.when(writable)(out Bits(dataWidth bits))
  val ready = Option.when(hasReady)(in Bool)

  private def wordBytes = dataWidth / 8
  private def addrShift = if (isByteAddress) log2Up(wordBytes) else 0
  val wmask = Option.when(writable && isByteAddress)(out Bits(wordBytes bits))

  /** Issue read request and return read data.
    * For sync RF: returns data from previous cycle's request (current return value is stale).
    * For async RF: returns data for current address (valid same cycle).
    */
  def readReq(address: UInt): Bits = {
    addr := (if (addrShift > 0) address.drop(addrShift).asUInt else address)
    valid := True
    wren.foreach(_ := False)
    readData
  }

  /** Get read response (alias for readData). */
  def readRsp(): Bits = readData

  def byteMask(address: UInt, funct3: Bits): Bits = {
    val count = U(1, log2Up(wordBytes) + 1 bits) |<< funct3(1 downto 0).asUInt
    (~(~B(0, wordBytes bits) |<< count)) |<< address(0, log2Up(wordBytes) bits)
  }

  /** Read response with RISC-V load alignment and sign extension.
    * @param address  Original byte address (for alignment calculation)
    * @param funct3   RISC-V funct3 for load width/sign
    */
  def readRsp(address: UInt, funct3: Bits): Bits = {
    val byteOffset   = address(0, log2Up(wordBytes) bits)
    val bitOffset    = byteOffset << 3
    val shiftedData  = readData |>> bitOffset
    val logbyteCount = funct3.dropHigh(1).asUInt
    val byteCount    = U(1, log2Up(wordBytes) + 1 bits) |<< logbyteCount

    // Build contiguous bitmask for requested byte/half/word
    val bitmask = ~(~B(0, dataWidth bits) |<< (byteCount << 3))

    // Pick sign bit for requested width
    val msb = Bool
    switch(logbyteCount) {
      is(U(0, 2 bits)) { msb := shiftedData(7) }
      is(U(1, 2 bits)) { msb := shiftedData(15) }
      is(U(2, 2 bits)) { msb := shiftedData(31) }
      default          { if (dataWidth == 64) msb := shiftedData(63) else msb.assignDontCare() }
    }

    val signBit = funct3.msb ? False | msb // unsigned loads zero-extend
    (shiftedData & bitmask | (~bitmask).andMask(signBit)).resize(extendWidth bits)
  }

  /** Word write with data supplied separately, e.g. by the load response mux. */
  def writeReq(address: UInt, guardZero: Boolean): Unit = {
    assert(writable, "write to non-writable port interface")
    valid := True
    addr := address
    wren.get := (if (guardZero) address.orR else True)
  }

  /** Write operation.
    * @param address    Address to write
    * @param data       Data to write
    * @param funct3     If Some and isByteAddress, applies RISC-V store alignment and byte mask
    * @param guardZero  If true, prevents writes to address 0 (for x0 register)
    */
  def write(address: UInt, data: Bits, funct3: Option[Bits] = None, guardZero: Boolean = false): Unit = {
    if (funct3.isDefined && isByteAddress) {
      assert(writable, "write to non-writable port interface")
      valid := True
      // RISC-V Store: alignment and byte mask
      val f3 = funct3.get
      val byteOffset   = address(0, log2Up(wordBytes) bits)
      val bitOffset    = byteOffset << 3
      addr          := address.drop(log2Up(wordBytes)).asUInt
      wren.get      := True
      writeData.get := (data << bitOffset).resize(dataWidth bits)
      wmask.foreach(_ := byteMask(address, f3))
    } else {
      writeReq(address, guardZero)
      writeData.get := data
    }
  }
}

// Factory methods for common port configurations
object PortIF {
  /** Create a register file port */
  def rf(xlen: Int, regCount: Int, writable: Boolean = true) =
    new PortIF(xlen, log2Up(regCount), writable)

  /** Create a memory port with byte addressing */
  def mem(xlen: Int, wordBytes: Int, writable: Boolean) =
    new PortIF(wordBytes * 8, xlen - log2Up(wordBytes), writable,
      isByteAddress = true, extendWidth = xlen, hasReady = true)
}

// S0 is a special stage that is idle
object Stage extends SpinalEnum {
  val S0, S1, S2, S3 = newElement()
}

sealed trait SoftStage {
  def harden: Stage.C
}

object SoftStage {
  case object SoftS1 extends SoftStage { def harden = Stage.S1 }
  case object SoftS2 extends SoftStage { def harden = Stage.S2 }
  case object SoftS3 extends SoftStage { def harden = Stage.S3 }

  def succ(ss: SoftStage) = ss match {
    case SoftS1 => SoftS2
    case SoftS2 => SoftS3
  }

  def following(ss: SoftStage): Seq[SoftStage] = ss match {
    case SoftS1 => Seq(SoftS2, SoftS3)
    case SoftS2 => Seq(SoftS3)
    case SoftS3 => Seq()
  }
  
  def currentAndFollowing(ss: SoftStage): Seq[SoftStage] = ss +: following(ss)
}

class IExContext(cfg: SurovConfig, val id: Int,
  val pc : UInt,
  val ir : Bits,
  val stage : Stage.C,
  val start : Bool,
  val stall : Bool,
  val kill  : Bool,
) extends Area {
  pc.simPublic
  ir.simPublic
  stage.simPublic
  start.simPublic

  val op = rv.opcode(ir).simPublic

  val r1 = Reg(UInt(cfg.xlen bits)).simPublic()
  val r2 = Reg(UInt(cfg.xlen bits)).simPublic()
  // An rs1 supplied at dispatch stays in r1 until the first *active* S2.
  val forwarded = if (cfg.dispatchForward) RegInit(False) else False
  if (cfg.dispatchForward) when(stage === Stage.S2 && !stall) { forwarded := False }
  val wrote = if (cfg.enableGroupForward) RegInit(False) else False
  val alu = new Alu(cfg.xlen, cfg.enableBarrelShifter).setName(s"alu_$id")

  val rf1 = PortIF.rf(cfg.xlen, cfg.regCount, writable = true)
  rf1.addr.assignDontCare(); rf1.valid := False; rf1.wren.get := False; rf1.writeData.get.assignDontCare()
  val rf2 = Option.when(cfg.enableDualPort)(PortIF.rf(cfg.xlen, cfg.regCount, writable = false))
  rf2.foreach { r => r.addr.assignDontCare(); r.valid := False }

  // Pipeline supplies slot 1's write-through response on a same-cycle RAW.
  val rfData = if (cfg.pairForward && id == 1) Bits(cfg.xlen bits) else rf1.readRsp()
  def readReg(addr: UInt): Bits = {
    rf1.readReq(addr.resized)
    rfData
  }

  private val func = rv.funct3(ir)
  private val regOp = op === Opcode.Op || op === Opcode.Op32
  private val arithShift = if (cfg.xlen == 32) ir(30) else ir(30) && (ir(5) || func === rv.F3_SR)
  alu.io.prevData.foreach(_ := r1)
  alu.io.prevAmt.foreach(_ := r2(log2Up(cfg.xlen) - 1 downto 0))
  alu.io.f3 := func
  alu.io.start := start
  alu.io.shadd := shiftAdd
  alu.io.arith := arithShift

  // Only the instructions that consume the sum matter for these selects.
  // S1: PC + U (AUIPC), J (JAL) or B (branch). S2: rs1 + I or S (store).
  // Forwarded branches can compare in S2, just like a second read port.
  // Pipeline.build still gates all side effects on instruction dispatch.
  private val pcOffset = Mux(!ir(6), rv.imm_u(ir, cfg.xlen),
    Mux(ir(3), rv.imm_j(ir, cfg.xlen), rv.imm_b(ir, cfg.xlen)))
  private val offset = Mux(ir(5) && !ir(6), rv.imm_s(ir, cfg.xlen), rv.imm_i(ir, cfg.xlen))
  private val useRegs = if (cfg.enableDualPort)
    stage === Stage.S2 && (regOp || op === Opcode.Branch)
  else stage === Stage.S3 || (stage === Stage.S2 && forwarded && op === Opcode.Branch)

  val first = if (!cfg.syncRF) r1
    else if (cfg.enableDualPort) {
      // Only shNadd needs to feed a shift result into the adder.
      if (cfg.enableZba) Mux(start, rf1.readRsp().asUInt, r1) else rf1.readRsp().asUInt
    } else Mux(stage === Stage.S2 && !forwarded, rfData.asUInt, r1)
  private val second = if (!cfg.syncRF) r2 else rf2.map(_.readRsp()).getOrElse(rfData).asUInt
  private val operand = Mux(useRegs, second, Mux(stage === Stage.S1, pcOffset, offset))
  alu.io.srcA := Mux(stage === Stage.S1, pc, first)
  alu.io.srcB := operand

  def sum: UInt = alu.io.sumOut

  // S1 always adds. A forwarded instruction may start in S2, so prepare
  // the registered controls from the incoming instruction on that transition.
  private val decode = stage === Stage.S1
  private val subtract, signedCmp, writeSum = Reg(Bool())
  def predecode(insn: Bits): Unit = {
    val code = rv.opcode(insn)
    val f = rv.funct3(insn)
    val reg = code === Opcode.Op || code === Opcode.Op32
    val aluOp = reg || code === Opcode.OpImm || code === Opcode.OpImm32
    val slt = f === rv.F3_SLT || f === rv.F3_SLTU
    val shadd = shiftAdd(insn)
    subtract := (aluOp && !shadd && (slt || (reg && f === rv.F3_ADDSUB && insn(30)))) || code === Opcode.Branch
    signedCmp := Mux(code === Opcode.Branch, f(2) && !f(1), f === rv.F3_SLT)
    writeSum := f === rv.F3_ADDSUB || shadd
  }
  predecode(ir)
  alu.io.sub := !decode && subtract
  alu.io.signedCmp := !decode && signedCmp
  alu.io.writeSum := writeSum

  private def shiftAdd(insn: Bits): Bool =
    if (!cfg.enableZba) False
    else if (cfg.xlen == 32) rv.shadd(insn)
    else insn(5) && insn(29) // OP or OP-32 (shNadd.uw), never an immediate
  private def shiftAdd: Bool = shiftAdd(ir)

  // Zba .uw forms share OP-32/OP-IMM-32, but produce XLEN results. ADDIW's
  // immediate is unrestricted, so only SLLI.UW can match the immediate form.
  private def unsignedWord: Bool =
    if (!cfg.enableZba) False
    else ir(3) && Mux(ir(5), ir(27) || ir(29), rv.funct3(ir) === rv.F3_SLL && ir(27))

  def compute(): UInt = {
    // Only ALU execution consumes ready: other opcodes also drive funct3.
    when(!alu.io.ready) {
      start := False
      // With a barrel only shNadd has a second step. Keep rs2 for the add.
      if (cfg.enableBarrelShifter && cfg.enableZba) r1 := alu.io.shiftOut
    }
    // Iterative shifts reuse the operand registers. Final writes are unused;
    // leave ready off their enables. An async RF needs r2 intact for shNadd.
    alu.io.shamtOut.foreach { remaining =>
      r1 := alu.io.shiftOut
      when(!shiftAdd) { r2 := remaining.resized }
    }
    if (cfg.xlen == 64) {
      val uw = unsignedWord
      val word = ir(3) && !uw
      val low = first(31 downto 0)
      // Extend only on entry: intermediate right shifts are stored bit-reversed.
      val extended = Mux(word && arithShift, low.asSInt.resize(64).asUInt, low.resize(64))
      when(start && (uw || (word && func === rv.F3_SR))) { alu.io.srcA := extended }
      when(word && (func === rv.F3_SR || func === rv.F3_SLL)) {
        alu.io.srcB := operand(4 downto 0).resize(64)
      }
    }
    alu.io.result
  }

  // Truncate only at write-back, never on the iterative shifter's feedback path.
  def aluWriteback(result: UInt): Bits = {
    if (cfg.xlen == 32) result.asBits
    else {
      val word = ir(3) && !unsignedWord
      Mux(word, result(31 downto 0).asSInt.resize(64).asBits, result.asBits)
    }
  }

  /** Branch condition for this instruction's funct3. */
  def branchTaken: Bool = alu.io.cmp
}

// Areas so Spinal names their signals after the Scala vals (pipeline_pcBase, ...).
class Pipeline(val cfg: SurovConfig) extends Area {
  // Out of reset, slot 0 holds `jal x0, resetVector - pcBase`, which fetches the reset vector.
  private val resetGroupBase = cfg.resetVector / (4 * cfg.issueWidth) * (4 * cfg.issueWidth)
  // base of the issue group
  val pcBase = Reg(UInt(cfg.xlen bits)) init(U(resetGroupBase, cfg.xlen bits)) simPublic
  val pc2 = Reg(UInt(cfg.xlen bits)).simPublic // jump target
  val irBuf = Vec.fill(cfg.issueWidth)(Reg(Bits(32 bits))).simPublic
  irBuf(0).init(rv.jal(rd = 0, offset = (cfg.resetVector - resetGroupBase).toInt))
  val jumping = False simPublic  // current cycle issued jump
  val jumped = Reg(Bool).init(False) simPublic  // current group issued jump earlier
  val ir2 = Reg(Bits(cfg.fetchBytes * 8 bits)).simPublic
  val stage = Vec.fill(cfg.issueWidth)(Reg(Stage).init(Stage.S1)) // multicycle stage
  val start = Vec.fill(cfg.issueWidth)(Reg(Bool).init(True)) // 1st cycle of current stage

  // ### Hazard detection logic ###

  // - stage##Op variables indicate if each instruction does Op in the current stage
  // - will##Op variables indicate if each instruction will do Op will do Op (exclusive of
  // current stage for reads, inclusive otherwise).
  // - Op##Scan variables indicate for each instruction if any predecessor will do Op
  val stageReads  = Vec.fill(cfg.issueWidth)(B(0, cfg.regCount bits)).simPublic
  val willRead    = Vec.fill(cfg.issueWidth)(B(0, cfg.regCount bits)).simPublic
  val readScan    = Vec(willRead.scanLeft(B(0, cfg.regCount bits))(_ | _)).simPublic

  val stageWrites = Vec.fill(cfg.issueWidth)(B(0, cfg.regCount bits)).simPublic
  val willWrite   = Vec.fill(cfg.issueWidth)(B(0, cfg.regCount bits)).simPublic
  val writeScan   = Vec(willWrite.scanLeft(B(0, cfg.regCount bits))(_ | _)).simPublic

  // memory access hazards
  val stageMemX  = Vec.fill(cfg.issueWidth)(False).simPublic
  val willMemX   = Vec.fill(cfg.issueWidth)(False).simPublic
  val memScan  = Vec(willMemX.scanLeft(False)(_ | _)).simPublic

  // overlap current stage operation with scan of all predecessors to check hazard
  def checkOverlap[T <: Data with BitwiseOp[T]](access: Vec[T], scan: Vec[T], reduce: T => Bool): Vec[Bool] = {
    Vec(access.zip(scan)
    .map({ case (a, b) => reduce(a & b) }))
  }
  // drop first element because x0 is not hazard dependency
  val raw  = checkOverlap (stageReads,  writeScan, (b: Bits) => b.drop(1).orR).simPublic
  val war  = checkOverlap (stageWrites, readScan,  (b: Bits) => b.drop(1).orR).simPublic
  val waw  = checkOverlap (stageWrites, writeScan, (b: Bits) => b.drop(1).orR).simPublic
  val memDep = checkOverlap (stageMemX,  memScan,   (b: Bool) => b)
  
  val occupied = Vec(stage.map(_ =/= Stage.S0))
  val killAfter = B(False, cfg.issueWidth).simPublic // jumps and branches
  // Successors of a jump/branch in the group. Slot 0 is a literal False so the gating
  // folds away for issueWidth == 1.
  val kill = Vec(killAfter.asBools.scanLeft(False)(_ | _).init).asBits.simPublic
  val alive = occupied & ~kill.asBools
  private val pairHit = if (cfg.pairForward) Bool() else False
  private val rawWait = if (cfg.pairForward) Vec(raw(0), raw(1) && !pairHit) else raw
  val mulWait = Vec.fill(cfg.issueWidth)(False)
  val stall = occupied & (rawWait | war | waw | memDep | mulWait)
  val active = alive & ~stall
  // finished is set in build() after kill is computed
  val finished = ~occupied
  val retiring = Vec.fill(cfg.issueWidth)(False)  // set when instruction retires (finish + not killed)
  stall.simPublic
  active.simPublic
  finished.simPublic

  val pipes: IndexedSeq[IExContext] =
    for (i <- 0 until cfg.issueWidth)
    yield new IExContext(cfg, i, pcBase + 4*i, irBuf(i), stage(i), start(i), stall(i), kill(i))

  if (cfg.pairForward) {
    val src = pipes(0)
    val dst = pipes(1)
    // Only one writer and one source per read step. SYS uses all-register
    // masks as a barrier, not a real RAW. Keep all other interlocks intact.
    pairHit := raw(1) && src.rf1.wren.get && !dst.kill &&
      src.op =/= Opcode.Sys && dst.op =/= Opcode.Sys
    if (cfg.syncRF) {
      // The producer is done, so its r1 is free until the whole group exits.
      // Hold the select like the RF output, including every MUL iteration.
      val hit = RegNextWhen(pairHit, dst.rf1.valid) init(False)
      dst.rfData := Mux(hit, src.r1.asBits, dst.rf1.readData)
    } else {
      dst.rfData := Mux(pairHit, src.rf1.writeData.get, dst.rf1.readData)
    }
  }

  val trap = False #* cfg.issueWidth

  val imem = PortIF.mem(cfg.xlen, cfg.fetchBytes, writable = false)
  val dmem = PortIF.mem(cfg.xlen, cfg.xlen / 8, writable = true)
  // Initialize at instantiation to avoid overlapping assignments when exported across SoC layers
  imem.addr.assignDontCare(); imem.valid := False
  dmem.addr.assignDontCare(); dmem.valid := False
  dmem.wren.get := False; dmem.writeData.get.assignDontCare(); dmem.wmask.get.assignDontCare()

  // Request the next sequential group once, normally in S1. If forwarding
  // skips S1 we request it on dispatch instead. Memory holds data between reads.
  val fetchNext = RegInit(True)
  fetchNext := False
  val fetchedJump = Reg(Bool) init(False) simPublic
  val jumpPipeIdx = Reg(UInt(log2Up(cfg.issueWidth) bits)) simPublic
  // Combinational view of jumpPipeIdx for same-cycle decisions (before register updates)
  val jumpPipeIdxNow = UInt(log2Up(cfg.issueWidth) bits)
  jumpPipeIdxNow := jumpPipeIdx  // default: use registered value

  // Zicntr counters (minstret is incremented in build() once retiring is known)
  val mcycle = Option.when(cfg.enableCounters)(Reg(UInt(64 bits)) init(0) simPublic)
  val minstret = Option.when(cfg.enableCounters)(Reg(UInt(64 bits)) init(0) simPublic)
  // RV64 reads both halves atomically; a delayed carry would expose a torn value.
  private def increment(r: UInt, inc: UInt): UInt =
    if (cfg.xlen == 64) r + inc else Utils.splitIncrement(r, inc)
  mcycle.foreach(r => r := increment(r, U(1)))

  val machine = Option.when(cfg.enableTraps)(new MachineState(cfg))
  // RVFI observation: slot ends through a trap entry this cycle.
  val rvfiTrapEnd = Option.when(cfg.rvfi)(Vec.fill(cfg.issueWidth)(False))

  // Only OP and OP-32 depend on the funct7 check. The lookahead and main
  // decoder must agree on which M encodings have an execution stage.
  private def decodeKey(insn: Bits): Bits = {
    val opcode = insn(6 downto 0)
    if (cfg.enableZmmul) (rv.funct7(insn) === 1) ## rv.funct3(insn) ## opcode else opcode
  }
  private val mulFull = M"1_0--_0110011"
  private val mulWord = M"1_000_0111011"

  /** @param unknown handles every opcode no plugin implements */
  def build(plugins: Seq[InstImpl], unknown: InstImpl) {
    when (!fetchedJump && fetchNext) { imem.readReq(pcBase + 4*cfg.issueWidth) }
    val shared = Option.when(cfg.enableSharedMul)(new MulImpl(this, pipes).setName("mul_shared"))
    val mulBusy = False
    for ((c, i) <- pipes.zipWithIndex) {
      when (kill(i)) {
        stage(i) := Stage.S0
        finished(i) := True
        // killed instructions don't retire (retiring stays False)
      }
      def runStages(p: InstImpl): Unit = switch (stage(i)) {
        for (ss <- SoftStage.currentAndFollowing(SoftS1)) {
          is(ss.harden) {
            when(~c.stall & ~c.kill) {
              p.getStage(c, ss)
            }
            stageReads(i)  := p.getStageReads(c, ss)
            stageWrites(i) := p.getStageWrites(c, ss)
            willRead(i)    := p.getWillRead(c, ss)
            willWrite(i)   := p.getWillWrite(c, ss)
            stageMemX(i)   := p.getStageMemX(ss)
            willMemX(i)    := p.getWillMemX(ss)
          }
        }
      }
      // Dispatch on the raw opcode bits: a switch over the Opcode enum names every enum
      // value, so Spinal emits its last case as the Verilog `default` and undefined
      // opcodes would execute as that instruction.
      val mul = shared.orElse(Option.when(cfg.enableZmmul)(new MulImpl(this, IndexedSeq(c)).setName(s"mul_$i")))
      val key = decodeKey(c.ir)
      def opcodeMatch(op: Opcode.E) = {
        val value = Opcode.defaultEncoding.getValue(op)
        if (!cfg.enableZmmul) B(value, 7 bits)
        else {
          val mask = if (op == Opcode.Op || op == Opcode.Op32) 0b1_000_1111111 else 0b0_000_1111111
          new MaskedLiteral(value, mask, 11)
        }
      }
      switch(key) {
        for (p <- plugins) {
          is(opcodeMatch(p.opcode)) {
            runStages(p)
            if (p.KillFollowing) {
              when(occupied(i)) (killAfter(i) := True)
            }
          }
        }
        for (p <- mul) {
          def runMul(): Unit = {
            if (cfg.enableSharedMul) {
              // Both slots may read rs1. Hold the younger MUL at S2 until it
              // can initialize the unit, even on the older MUL's WB edge.
              // A dispatch hit can put slot 1 in S2 while slot 0 is still in S1.
              if (i == 0) mulBusy := (Bool(cfg.enableGroupForward) && c.stage === Stage.S1) ||
                c.stage === Stage.S2 || (c.stage === Stage.S3 && !p.writingBack)
              else mulWait(i) := c.stage === Stage.S2 && mulBusy
            }
            runStages(p)
          }
          if (cfg.xlen == 64) is(mulFull, mulWord) { runMul() }
          else is(mulFull) { runMul() }
        }
        default { runStages(unknown) }
      }
      // Keep the path from RAM to the RF out of the opcode/ALU result mux.
      // LoadImpl still controls the address and write enable, including stalls.
      when(c.stage === Stage.S3 && RegNext(c.op === Opcode.Load)) {
        c.rf1.writeData.get := dmem.readRsp(c.r1, rv.funct3(c.ir))
      }
      // Reuse the operand register, including for aligned loads, W results and
      // the final multiply step. No extra XLEN-wide bypass register.
      if (cfg.dispatchForward || (cfg.pairForward && cfg.syncRF && i == 0))
        when(c.rf1.wren.get) {
          c.r1 := c.rf1.writeData.get.asUInt
          if (cfg.enableGroupForward) c.wrote := True
        }
    }

    // if the last inst in the issue group is at 1st cycle of S1, we didn't get to
    // fetch the next instructions yet.
    val lastPipe = pipes(cfg.issueWidth-1)
    when (finished.asBits.andR & lastPipe.stage =/= Stage.S1) {
      when(jumping | jumped) {
        // jump / branch-taken. start from jump target (possibly in the middle of issue group)
        for (i <- 0 until cfg.issueWidth)
          irBuf(i) := imem.readData(i*32, 32 bits)
        pcBase := pc2.clearedLow(2 + log2Up(cfg.issueWidth))
        val occupiedMask = if (cfg.issueWidth == 1) B"1"
          else ~U(0, cfg.issueWidth bits) |<< pc2(2, log2Up(cfg.issueWidth) bits)
        reset(occupiedMask.asBits)
      } elsewhen (jumpPipeIdxNow.orR) {
        // a branch that was not taken and is not last in issue group.
        // Revive instructions after branch
        reset(~B(0, cfg.issueWidth bits) |<< jumpPipeIdxNow)
      } otherwise {
        // non-branch/jump or branch not taken at end of group. whole next issue group will be occupied
        val irSrc = fetchedJump ? ir2 | imem.readData
        for (i <- 0 until cfg.issueWidth)
          irBuf(i) := irSrc(i*32, 32 bits)
        pcBase := pcBase + 4*cfg.issueWidth
        reset(~B(0, cfg.issueWidth bits))
        // Only a branch can fall through from ir2, and it never writes rd.
        if (cfg.sequentialForward) forward(pipes.head, imem.readData)
      }
      if (cfg.enableGroupForward) {
        // A not-taken branch in slot 0 revives slot 1 of this same group.
        val redirect = jumping || jumped
        when(redirect || !jumpPipeIdxNow.orR) {
          forwardGroup(redirect)
        } elsewhen(pipes(1).forwarded) {
          startForwarded(pipes(1), irBuf(1), pcBase + cfg.fetchBytes)
        }
      }
      // A pending interrupt replaces the next instruction with a marked ECALL whose pc
      // is the address the handler must return to (issueWidth == 1).
      for (m <- machine) {
        m.injected := m.interruptPending
        m.injectedCause := m.interruptCause
        when(m.interruptPending) { irBuf(0) := B(0x73, 32 bits) }
      }
    }

    minstret.foreach(r => r := increment(r, cpop(retiring.asBits)))
  }

  private def usesRs1(next: Bits): Bool = {
    val op = rv.opcode(next)
    val wordOp = if (cfg.xlen == 64) op === Opcode.Op32 else False
    val wordImm = if (cfg.xlen == 64) op === Opcode.OpImm32 else False
    // With Zmmul, other funct7=1 encodings go through the illegal-op S1 path.
    val validOp = if (!cfg.enableZmmul) op === Opcode.Op || wordOp else {
      val key = decodeKey(next)
      (!key.msb && (op === Opcode.Op || wordOp)) || key === mulFull || (wordOp && key === mulWord)
    }
    validOp || op === Opcode.OpImm || wordImm || op === Opcode.Load ||
      op === Opcode.Store || op === Opcode.Jalr || op === Opcode.Branch
  }

  private def startForwarded(c: IExContext, next: Bits, followingPC: => UInt): Unit = {
    c.forwarded := True
    // A branch still needs S1's PC + displacement; read rs2 there instead.
    when(rv.opcode(next) =/= Opcode.Branch) {
      stage(c.id) := Stage.S2
      c.predecode(next)
      // The group can finish in its first cycle if the last slot skips S1.
      // Its successor must already be returning from synchronous memory.
      if (c.id == cfg.issueWidth - 1) {
        imem.readReq(followingPC)
        fetchNext := False
      }
    }
  }

  /** Single issue. LUI/AUIPC wrote in S1 and waited in S0 for the fetch;
    * other producers write on this edge. */
  private def forward(c: IExContext, next: Bits): Unit = {
    val rd = rv.rd(c.ir)
    val upper = c.op === Opcode.Lui || c.op === Opcode.Auipc
    val wrote = c.rf1.wren.get || (upper && rd.resize(log2Up(cfg.regCount)).orR)
    val interrupt = machine.map(_.interruptPending).getOrElse(False)
    when(wrote && rd === rv.rs1(next) && usesRs1(next) && !interrupt) {
      startForwarded(c, next, pcBase + 8)
    }
  }

  /** Two-wide dispatch. The IR keeps the destination address even if its
    * slot finished early. Only actual nonzero writes qualify, never kills. */
  private def forwardGroup(redirect: Bool): Unit = {
    val words = Mux(fetchedJump && !redirect, ir2, imem.readData).subdivideIn(32 bits)
    val firstLive = !redirect || !pc2(2) // a jump may enter at slot 1
    val op0 = rv.opcode(words(0))
    val serialize = op0 === Opcode.Branch || op0 === Opcode.Jal || op0 === Opcode.Jalr ||
      op0 === Opcode.Fence || op0 === Opcode.Sys
    val bits = log2Up(cfg.regCount)
    // A new slot-0 writer invalidates the old value for slot 1. STORE has
    // immediate bits in the rd field and does not invalidate anything.
    val shadows = op0 =/= Opcode.Store && rv.rd(words(0)).resize(bits) === rv.rs1(words(1)).resize(bits)
    val allowed = Seq(firstLive, !firstLive || (!serialize && !shadows))
    val valid = pipes.map(c => c.wrote || c.rf1.wren.get)
    val results = pipes.map(c => Mux(c.wrote, c.r1, c.rf1.writeData.get.asUInt))
    for ((c, i) <- pipes.zipWithIndex) {
      val next = words(i)
      val rs1 = rv.rs1(next).resize(bits)
      val from0 = valid(0) && rv.rd(irBuf(0)).resize(bits) === rs1
      val from1 = valid(1) && rv.rd(irBuf(1)).resize(bits) === rs1
      // Same-slot WB already lands in r1. Copy the other lane only on a
      // cross-slot match, preferring the younger result for duplicate tags.
      val crossHit = if (i == 0) from1 else from0 && !from1
      when(crossHit) { c.r1 := results(1 - i) }
      val hit = usesRs1(next) && (from0 || from1)
      when(allowed(i) && hit) {
        startForwarded(c, next, Mux(redirect, pc2 + cfg.fetchBytes, pcBase + 2*cfg.fetchBytes))
      }
      // Slot 0's branch kills slot 1 provisionally. Keep the operand but
      // wait for fall-through before advancing the stage or issuing fetch.
      if (i == 1) when(firstLive && op0 === Opcode.Branch && hit) { c.forwarded := True }
    }
  }

  /** Enter the trap handler: records the trap and fetches mtvec; the following stage
    * must call take_jump(c, retire = false). */
  def trapEnter(c: IExContext, cause: UInt, interrupt: Bool): Unit = {
    val m = machine.get
    m.mepc := c.pc(cfg.xlen - 1 downto 2)
    m.mcauseInterrupt := interrupt
    m.mcauseCode := cause.resized
    m.mpie := m.mie
    m.mie := False
    fetch_jump(c, m.mtvec @@ U(0, 2 bits))
    nextStage(c.id)
  }

  def nextStage(i: Int) {
    start(i) := True
    switch(stage(i)) {
      is(Stage.S1) { stage(i) := Stage.S2 }
      is(Stage.S2) { stage(i) := Stage.S3 }
      default { trap(i) := True}
    }
  }

  def reset(occupiedMask: Bits) {
    fetchNext := True
    jumped := False
    fetchedJump := False
    jumpPipeIdx := 0
    for (i <- 0 until cfg.issueWidth) {
      stage(i) := occupiedMask(i) ? Stage.S1 | Stage.S0
      start(i) := True
      if (cfg.enableGroupForward) {
        pipes(i).wrote := False
        pipes(i).forwarded := False
      }
    }
  }

  def finish(i: Int, retire: Boolean = true) {
    stage(i) := Stage.S0
    finished(i) := True
    if (retire) retiring(i) := True
  }

  def fetch_jump(c: IExContext, target: UInt) = {
    pc2 := target
    jumpPipeIdx := U(c.id + 1).resized
    jumpPipeIdxNow := U(c.id + 1).resized  // same-cycle visibility
    fetchedJump := True
    ir2 := imem.readData
    imem.readReq(target)
  }

  // has to happen on a later cycle than fetch_jump
  def take_jump(c: IExContext, retire: Boolean = true) {
    jumping := True
    jumped := True
    finish(c.id, retire)
    if (!retire) rvfiTrapEnd.foreach(_(c.id) := True)
  }
}

// Hardware definition
case class Surov3Core(cfg: SurovConfig) extends Component {
  val pipeline = new Pipeline(cfg)
  val trap = out (pipeline.trap)
  val plugins = Seq(
    new OpOpImpl(pipeline),
    new OpImmImpl(pipeline),
    new AuipcImpl(pipeline),
    new LoadImpl(pipeline),
    new StoreImpl(pipeline),
    new LuiImpl(pipeline),
    new JalImpl(pipeline),
    new JalrImpl(pipeline),
    new BranchImpl(pipeline),
    new FenceImpl(pipeline),
  ) ++ (if (cfg.xlen == 64) Seq(new OpOpImpl(pipeline, Opcode.Op32),
    new OpImmImpl(pipeline, Opcode.OpImm32)) else Seq.empty)
  // With traps, SYSTEM is the switch default and MachineSysImpl traps every other opcode
  // as illegal: a separate default handler with its own trap entry synthesized ~15% slower.
  if (cfg.enableTraps) pipeline.build(plugins, unknown = new MachineSysImpl(pipeline))
  else pipeline.build(plugins :+ new SysImpl(pipeline), unknown = new UnknownImpl(pipeline))
  val rvfi = Option.when(cfg.rvfi)(out(RvfiPort(cfg.xlen)))
  for (r <- rvfi) r := new RvfiTracker(pipeline).port
}

case class Surov3_RF_Top(cfg: SurovConfig) extends Component {
  val core = Surov3Core(cfg)
  val trap = out Bits(cfg.issueWidth bits)
  trap := core.trap
  val imemIF = PortIF.mem(cfg.xlen, cfg.fetchBytes, writable = false)
  val dmemIF = PortIF.mem(cfg.xlen, cfg.xlen/8, writable = true)
  core.pipeline.imem <> imemIF
  core.pipeline.dmem <> dmemIF
  val irq = Option.when(cfg.enableTraps)(new Bundle {
    val timer, external, software = in Bool()
  })
  for (i <- irq; m <- core.pipeline.machine) {
    m.timerIrq := i.timer
    m.externalIrq := i.external
    m.softwareIrq := i.software
  }
  val rvfi = Option.when(cfg.rvfi)(out(RvfiPort(cfg.xlen)))
  for (r <- rvfi) r := core.rvfi.get
  // x0 is never written (PortIF.write guards address 0), so it is either zero from
  // initialization or masked on read; either way the RF keeps a single write port and
  // maps onto FPGA block/distributed RAM.
  val rf = Mem(Bits(cfg.xlen bits), wordCount = cfg.regCount).simPublic
  if (!cfg.x0Guard) rf.init(Seq.fill(cfg.regCount)(B(0, cfg.xlen bits)))

  def guardX0(addr: UInt, valid: Bool, data: Bits): Bits =
    if (!cfg.x0Guard) data
    else {
      val isX0 = if (cfg.syncRF) RegNextWhen(addr === 0, valid) else addr === 0
      isX0 ? B(0, cfg.xlen bits) | data
    }

  for (c <- core.pipeline.pipes) {
    if (cfg.syncRF) {
      c.rf1.readData := guardX0(c.rf1.addr, c.rf1.valid, rf.readWriteSync(
        address = c.rf1.addr,
        data = c.rf1.writeData.get,
        enable = c.rf1.valid,
        write = c.rf1.wren.get
      ))
      for (p <- c.rf2) p.readData := guardX0(p.addr, p.valid, rf.readSync(address = p.addr, enable = p.valid))
    } else {
      c.rf1.readData := guardX0(c.rf1.addr, True, rf.readAsync(c.rf1.addr))
      rf.write(
        address = c.rf1.addr,
        data = c.rf1.writeData.get,
        enable = c.rf1.wren.get
      )
      for (p <- c.rf2) p.readData := guardX0(p.addr, True, rf.readAsync(p.addr))
    }
  }
}

// wrap it with memory for simulation
case class SimDUT(cfg: SurovConfig) extends Component {
  val top = Surov3_RF_Top(cfg)
  val trap = out (Bits(cfg.issueWidth bits)).simPublic
  trap := top.trap
  top.irq.foreach { i => i.timer := False; i.external := False; i.software := False }
  // observed by the testbench for riscv-tests' tohost protocol
  top.dmemIF.addr.simPublic(); top.dmemIF.valid.simPublic()
  top.dmemIF.wren.get.simPublic(); top.dmemIF.writeData.get.simPublic()
  val mem = Mem(Bits(cfg.lineBytes * 8 bits), wordCount = 1 << 14).simPublic
  Utils.connectFetch(mem, top.imemIF)

  // Map the XLEN-wide data port into a potentially wider fetch group.
  val laneBits = log2Up(cfg.lineBytes / cfg.dataBytes)
  val dmemWideAddr = top.dmemIF.addr.dropLow(laneBits).resize(14).asUInt
  val dmemLane = top.dmemIF.addr.takeLow(laneBits).asUInt
  // Register lane for read response alignment (readWriteSync has 1-cycle latency)
  val dmemLaneReg = RegNextWhen(dmemLane, top.dmemIF.valid)

  // Shift narrow data/mask into the correct lane for writes
  val dmemWideData = top.dmemIF.writeData.get.resize(cfg.lineBytes * 8) |<< (dmemLane * cfg.xlen)
  val dmemWideMask = top.dmemIF.wmask.get.resize(cfg.lineBytes) |<< (dmemLane * cfg.dataBytes)

  val dmemWideReadData = mem.readWriteSync(
    address = dmemWideAddr,
    enable = top.dmemIF.valid,
    write = top.dmemIF.wren.get,
    data = dmemWideData,
    mask = dmemWideMask
  )

  // Extract the correct lane from the wide read data (use registered lane)
  top.dmemIF.readData := (dmemWideReadData |>> (dmemLaneReg * cfg.xlen)).resize(cfg.xlen)
}

/** Usage: Surov3CoreVerilog [config options] [--top=rf|core] [--out=dir]
  * rf (default) = core + register file, core = core only (RF ports at the boundary).
  */
object Surov3CoreVerilog extends App {
  val opts = SurovConfig.parseOpts(args.toSeq)
  val cfg = SurovConfig.fromArgs(opts)
  val out = opts.getOrElse("out", s"hw/gen/${cfg.name}")
  val spinal = Config.spinal.copy(targetDirectory = out)
  opts.getOrElse("top", "rf") match {
    case "core" => spinal.generateVerilog(Surov3Core(cfg))
    case _      => spinal.generateVerilog(Surov3_RF_Top(cfg))
  }
}

object Surov3CoreVhdl extends App {
  Config.spinal.generateVhdl(Surov3Core(SurovConfig()))
}
