package surov3

import spinal.core._

/** Iterative radix-4 Booth. H (r1) is the partial sum; Q (r2) starts with rs1 and
  * accumulates the low result as its multiplier bits are consumed. The
  * synchronous RF output holds the multiplicand rs2 for the entire loop.
  * An instance serves either one slot or a pair, including RV64 OP-32.
  */
class MulImpl(p: Pipeline, slots: IndexedSeq[IExContext]) extends InstImpl(p) with Area {
  override def opcode: Opcode.E = Opcode.Op
  override def getReadsS2(c: IExContext): Bits = regMask(rv.rs2(c.ir))
  override def getWritesS3(c: IExContext): Bits = regMask(rv.rd(c.ir))

  private val w = p.cfg.xlen
  private val rounds = w / 2
  private val count = Reg(UInt(log2Up(rounds) + 1 bits))
  private val narrow = Reg(Bool())
  private val one, two = Reg(Bits(slots.size bits))
  private val sub, correct = Reg(Bool())

  // Register the digit for the next add: lo + prev - 2*hi. Fold ownership
  // into the digit enables to avoid a slot mux in front of the ±M/±2M mux.
  private def digit(c: IExContext, hi: Bool, lo: Bool, prev: Bool): Unit = {
    val owner = B(1 << slots.indexOf(c), slots.size bits)
    val single = lo ^ prev
    one := owner.andMask(single)
    two := owner.andMask(!single && (hi ^ lo))
    sub := hi
  }

  // An async port can keep reading rs2 until writeback, except where another
  // slot in the group may overwrite the architectural source in the meantime.
  private val savedM = Option.when(!p.cfg.syncRF && p.cfg.issueWidth > 1)(Reg(UInt(w bits)))

  // S2 grants ownership through the last iteration. Keep the adder outside
  // getS3: the decoder elaborates that method once *per slot*.
  private val useSecond = Option.when(slots.size == 2)(Reg(Bool()))
  private val acc = useSecond.map(s => Mux(s, slots(1).r1, slots(0).r1)).getOrElse(slots.head.r1)
  private val b = slots.zipWithIndex.map { case (c, i) =>
    val m = savedM.getOrElse(c.rfData.asUInt)
    val signedM = rv.funct3(c.ir) === 1 // MULH; MULHSU has unsigned M
    val extended = ((m.msb && signedM) #* 2 ## m).asUInt
    extended.andMask(one(i)) | (extended |<< 1).andMask(two(i))
  }.reduce(_ | _)
  private val t = acc.asSInt.resize(w+2).asUInt + Mux(sub, ~b, b) + sub.asUInt
  val writingBack = count.msb && !correct

  private def word(c: IExContext): Bool = if (w == 64) c.ir(3) else False

  override def getS2(c: IExContext): Unit = {
    val x = rs1(c)
    val y = c.readReg(rv.rs2(c.ir)).asUInt
    savedM.foreach(_ := y)
    useSecond.foreach(_ := Bool(c.id == 1))
    c.r1 := 0
    c.r2 := x
    digit(c, x(1), x(0), False)
    // Booth treats Q as signed. Only MULHU with rs1's MSB set needs +M
    // added to H after the last shift.
    correct := x.msb && rv.funct3(c.ir) === 3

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

    when(writingBack) {
      // After half the rounds the low product straddles H and Q.
      val partial = h(w/2-1 downto 0) @@ q(w-1 downto w/2)
      val result = Mux(f3.orR, h, Mux(narrow, partial, q))
      val wb = if (w == 64) Mux(word(c), result(31 downto 0).asSInt.resize(w).asUInt, result) else result
      c.rf1.write(rv.rd(c.ir).resized, wb.asBits, guardZero = true)
      p.finish(c.id)
    } otherwise {
      if (!p.cfg.syncRF && p.cfg.issueWidth == 1) c.readReg(rv.rs2(c.ir))
      when(count.msb) {
        c.r1 := t.resize(w)
        correct := False
      } otherwise {
        c.r1 := t(w+1 downto 2)
        c.r2 := t(1 downto 0) @@ q(w-1 downto 2)
        when(count === rounds - 1) {
          // Prepare +M for the optional correction; otherwise go straight to WB.
          digit(c, False, True, False)
        } otherwise {
          // Decode before the shift: Q[1] is the next digit's history bit.
          digit(c, q(3), q(2), q(1))
        }
        count := count + 1
      }
    }
  }
}
