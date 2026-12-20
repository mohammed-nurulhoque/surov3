package surov3
import spinal.core._

object Utils {
    /** RV64 single-issue fetches one 32-bit instruction from a 64-bit RAM line.
      * Hold the selector alongside the SRAM response across fetch-idle cycles.
      */
    def connectFetch(mem: Mem[Bits], port: PortIF): Unit = {
        val lanes = mem.wordType().getWidth / port.dataWidth
        val laneBits = log2Up(lanes)
        val data = mem.readSync((port.addr >> laneBits).resized, enable = port.valid)
        port.readData := (if (lanes == 1) data else {
            val lane = RegNextWhen(port.addr(laneBits - 1 downto 0), port.valid)
            data.subdivideIn(port.dataWidth bits)(lane)
        })
    }

    /** Count number of set bits (population count) */
    def cpop(x: Bits): UInt = x.asBools.map(_.asUInt.resize(log2Up(x.getWidth + 1))).reduce(_ + _)

    /** Next value of a wide counter `r + inc` with the carry between its halves registered,
      * so no carry chain is longer than half the width. The upper half lags by one cycle
      * on a wrap of the lower half; reads within that cycle see the old upper half.
      */
    def splitIncrement(r: UInt, inc: UInt): UInt = {
        val half = r.getWidth / 2
        val lo = r(half - 1 downto 0).resize(half + 1) + inc.resize(half + 1)
        val carry = (RegNext(lo.msb) init(False)).setCompositeName(r, "carry")
        (r(r.getWidth - 1 downto half) + carry.asUInt) @@ lo(half - 1 downto 0)
    }
}
