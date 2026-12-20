package surov3

import spinal.core._

/** Shared ALU: one adder (add/sub/compare), a multi-cycle shifter and the logic ops.
  *
  * Shifts move at most 3 bits per cycle. Right shifts bit-reverse the operand in the
  * first cycle, left-shift it, and reverse back in the last cycle, so a single left
  * shifter serves SLL/SRL/SRA. Only the shifter selects the previous step's
  * value and count. Keep this feedback mux off the adder inputs.
  *
  * sh{1,2,3}add (Zba) take two cycles: shift on the `start` cycle, add on the next.
  */
class Alu(xlen: Int) extends Component {
  val shamtBits = log2Up(xlen)
  val io = new Bundle {
    val start   = in Bool()
    val srcA    = in UInt(xlen bits)
    val srcB    = in UInt(xlen bits)
    val f3      = in Bits(3 bits)
    val arith   = in Bool()
    val shadd   = in Bool()
    val sub     = in Bool()
    val signedCmp = in Bool()
    val writeSum = in Bool()
    val sumOut  = out UInt(xlen bits)
    val result  = out UInt(xlen bits)
    val prevData = in UInt(xlen bits)
    val prevAmt = in UInt(shamtBits bits)
    val shiftOut = out UInt(xlen bits)
    val shamtOut = out UInt(shamtBits bits)
    val ready   = out Bool()
    val cmp     = out Bool() // branch condition for the branch funct3 in f3
  }
  import io._

  val pureAlu   = !shadd
  val pureShift = pureAlu && (f3 === rv.F3_SLL || f3 === rv.F3_SR)
  val logical   = pureAlu && (f3 === rv.F3_XOR || f3 === rv.F3_OR || f3 === rv.F3_AND)
  val setLess   = pureAlu && (f3 === rv.F3_SLT || f3 === rv.F3_SLTU)

  // Bit XLEN of a subtraction gives signed or unsigned less-than.
  val a = (signedCmp && srcA.msb) ## srcA
  val b = (signedCmp && srcB.msb) ## srcB
  val sum = (a.asUInt + Mux(sub, ~b, b).asUInt + sub.asUInt)
  val lt = sum.msb
  val eq = srcA === srcB
  cmp := Mux(f3(2), lt, eq) ^ f3(0)

  // Shifter
  val rightShift = f3 === rv.F3_SR
  val data = Mux(start, srcA, prevData)
  val shamtIn = Mux(shadd, f3(2 downto 1).asUInt.resize(shamtBits),
    Mux(start, srcB(shamtBits - 1 downto 0), prevAmt))
  // shiftCur = min(shamtIn, 3), or 0 on the reversing first cycle of a right shift, so
  // completion is decided from shamtIn alone, keeping the subtractor off the
  // reverse/ready paths.
  val upTo3 = shamtIn(shamtBits - 1 downto 2) === 0
  val reversing = start && rightShift
  val shiftCur = Mux(reversing, U(0, 2 bits), Mux(upTo3, shamtIn(1 downto 0), U(3, 2 bits)))
  // Only a non-final step consumes the remaining count: it shifts by
  // three, or by zero on the first (reversing) cycle of a right shift.
  shamtOut := Mux(reversing, shamtIn, shamtIn - 3)
  val lastStep = Mux(reversing, shamtIn === 0, upTo3)
  val fill = !start && arith && data(0)
  val extended = data.asBits ## Mux(fill, B"111", B"000")
  val shifted = (extended << shiftCur)(xlen + 2 downto 3)
  val reverse = rightShift && (start ^ lastStep)
  shiftOut := Mux(reverse, shifted.reversed, shifted).asUInt

  ready := True
  when(pureShift) { ready := lastStep }
  .elsewhen(shadd) { ready := !start }

  // Select the non-arithmetic result in parallel with the carry chain.
  // shNadd feeds shiftOut back directly, so only its final sum writes back.
  sumOut := sum(xlen - 1 downto 0)
  result := shiftOut
  when(setLess) { result := lt.asUInt.resized }
  when(logical) {
    switch(f3) {
      is(rv.F3_XOR) { result := srcA ^ srcB }
      is(rv.F3_OR)  { result := srcA | srcB }
      default       { result := srcA & srcB }
    }
  }
  when(writeSum) { result := sumOut }
}
