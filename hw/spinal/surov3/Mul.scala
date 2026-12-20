package surov3

import spinal.core._

/** Iterative radix-4 Booth. H (r1) is the partial sum; Q (r2) starts with rs1 and
  * accumulates the low result as its multiplier bits are consumed. The
  * synchronous RF output holds the multiplicand rs2 for the entire loop.
  * One instance per issue slot, shared by OP and RV64 OP-32.
  */
class MulImpl(p: Pipeline) extends InstImpl(p) with Area {
  override def opcode: Opcode.E = Opcode.Op
  override def getReadsS2(c: IExContext): Bits = regMask(rv.rs2(c.ir))
  override def getWritesS3(c: IExContext): Bits = regMask(rv.rd(c.ir))

  private val w = p.cfg.xlen
  private val rounds = w / 2
  private val count = Reg(UInt(log2Up(rounds) + 1 bits))
  private val history = Reg(Bool())
  private val narrow = Reg(Bool())

  // An async port can keep reading rs2 until writeback, except where another
  // slot in the group may overwrite the architectural source in the meantime.
  private val savedM = Option.when(!p.cfg.syncRF && p.cfg.issueWidth > 1)(Reg(UInt(w bits)))

  private def word(c: IExContext): Bool = if (w == 64) c.ir(3) else False

  override def getS2(c: IExContext): Unit = {
    val x = rs1(c)
    val y = c.rf1.readReq(rv.rs2(c.ir).resized).asUInt
    savedM.foreach(_ := y)
    c.r1 := 0
    c.r2 := x
    history := False

    // Only MUL can skip redundant sign digits. MULW always needs just 32
    // multiplier bits. Preload the count so both finish on the same carry bit.
    val fits = x(w-1 downto w/2) === (x(w/2-1) #* (w/2)).asUInt
    val short = word(c) || (rv.funct3(c.ir) === 0 && fits)
    narrow := short
    count := Mux(short, U(rounds/2, count.getWidth bits), U(0, count.getWidth bits))
    p.nextStage(c.id)
  }

  override def getS3(c: IExContext): Unit = {
    val h = c.r1
    val q = c.r2
    val f3 = rv.funct3(c.ir)
    val done = count.msb

    // Booth treats Q as signed. MULHU with rs1[XLEN-1] set needs one
    // unshifted +M to H. After the final digit history holds exactly that bit.
    val correct = history && f3 === 3
    when(done && !correct) {
      // After half the rounds the low product straddles H and Q.
      val partial = h(w/2-1 downto 0) @@ q(w-1 downto w/2)
      val result = Mux(f3.orR, h, Mux(narrow, partial, q))
      val wb = if (w == 64) Mux(word(c), result(31 downto 0).asSInt.resize(w).asUInt, result) else result
      c.rf1.write(rv.rd(c.ir).resized, wb.asBits, guardZero = true)
      p.finish(c.id)
    } otherwise {
      val m = savedM.getOrElse {
        if (p.cfg.syncRF) c.rf1.readRsp().asUInt else c.rf1.readReq(rv.rs2(c.ir).resized).asUInt
      }
      // Digit = Q[0] + history - 2*Q[1]. Force +1 for the correction.
      // Keep the Booth operand selection off the main ALU's critical path.
      val one = done || (q(0) ^ history)
      val two = !one && (q(1) ^ q(0))
      val sub = !done && q(1)
      val signedM = f3 === 1 // MULH; MULHSU has signed Q and unsigned M
      val extended = ((m.msb && signedM) #* 2 ## m).asUInt
      val b = extended.andMask(one) | (extended |<< 1).andMask(two)
      val t = h.asSInt.resize(w+2).asUInt + Mux(sub, ~b, b) + sub.asUInt
      when(done) {
        c.r1 := t.resize(w)
        history := False
      } otherwise {
        c.r1 := t(w+1 downto 2)
        c.r2 := t(1 downto 0) @@ q(w-1 downto 2)
        history := q(1)
        count := count + 1
      }
    }
  }
}
