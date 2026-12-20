package surov3

import java.io._
import java.io.FileInputStream
import scala.util.Try
import spinal.core._
import spinal.core.sim._
import upickle.default._

case class PipeSnap(
  id: Int,
  opcode: String,
  stage: String,
  start: Boolean,
  stall: Boolean,
  kill: Boolean,
  finished: Boolean,
  trap: Boolean,
  pc: Long,
  ir: Long,
  r1: Long,
  r2: Long
)

case class CycleSnap(
  n: Int,
  fetchedJump: Boolean,
  jumping: Boolean,
  jumped: Boolean,
  jumpPipeIdx: Int,
  pcBase: Long,
  pc2: Long,
  ir2: Long,
  pipes: Seq[PipeSnap],
  var regs: Seq[Long],
  instsRet: Int
)

object CycleSnap {
  implicit val pipeRw: ReadWriter[PipeSnap] = macroRW
  implicit val cycleRw: ReadWriter[CycleSnap] = macroRW
}

/** Runs ELF programs on SimDUT.
  *
  * Usage: Surov3CoreSim [--regCount=32 --dualPort=false --issueWidth=1 --syncRF=true --zba=false]
  *                      [--maxCycles=N] [--trace] [--wave] [--noOpt] prog.elf...
  *
  * --trace writes a per-cycle JSON log next to each ELF (for Surov3TraceTui), --wave dumps FST waves.
  */
object Surov3CoreSim extends App {
  import scala.util.control.Breaks._
  import sys.process._

  val SYS_EXIT  = 93
  val SYS_WRITE = 64

  val argMap = SurovConfig.parseOpts(args.toSeq)
  val cfg = SurovConfig.fromArgs(argMap)
  // The flat binary from objcopy starts at the lowest section address, which the
  // linker scripts place at the reset vector.
  val maxCycles = argMap.get("maxCycles").map(_.toLong).getOrElse(20000000L)
  val trace = argMap.get("trace").exists(_.toBoolean)
  val wave = argMap.get("wave").exists(_.toBoolean)
  val noOpt = argMap.get("noOpt").exists(_.toBoolean)
  println(s"Config: ${cfg.name} (regCount=${cfg.regCount} dualPort=${cfg.enableDualPort} " +
    s"issueWidth=${cfg.issueWidth} syncRF=${cfg.syncRF} zba=${cfg.enableZba})")

  val objcopy = sys.env.getOrElse("RISCV_PREFIX", "riscv-none-elf-") + "objcopy"
  val nm = sys.env.getOrElse("RISCV_PREFIX", "riscv-none-elf-") + "nm"

  /** Address of the riscv-tests `tohost` symbol, if the ELF has one. */
  def tohostAddr(elf: String): Option[Long] =
    Seq(nm, elf).!!.linesIterator.map(_.trim.split("\\s+")).collectFirst {
      case Array(addr, _, "tohost") => java.lang.Long.parseUnsignedLong(addr, 16)
    }

  def elf2bin(elf: String): String = {
    val bin = java.io.File.createTempFile("surov3_", ".bin")
    bin.deleteOnExit()
    val cmd = Seq(objcopy, "-O", "binary", elf, bin.getPath)
    require(cmd.! == 0, s"objcopy failed for $elf")
    bin.getPath
  }

  val elfFiles = args.filterNot(_.startsWith("--"))
  val elfFilesOrDefault = if (elfFiles.isEmpty) Array("hw/a.out") else elfFiles

  // Fallback opcode lookup using low 7 bits of the instruction.
  private val opcodeNames: Map[Int, String] = Map(
    0x33 -> "Op",
    0x13 -> "OpImm",
    0x3b -> "Op32",
    0x1b -> "OpImm32",
    0x17 -> "Auipc",
    0x37 -> "Lui",
    0x03 -> "Load",
    0x23 -> "Store",
    0x63 -> "Branch",
    0x6f -> "Jal",
    0x67 -> "Jalr",
    0x0f -> "Fence",
    0x73 -> "Sys"
  )

  private def opcodeName(ir: Long): String =
    opcodeNames.getOrElse((ir & 0x7fL).toInt, "???")

  sealed trait RunResult
  case class Success(file: String, instsRet: Long, cycles: Long, exitCode: Long) extends RunResult
  case class Failure(file: String, reason: String) extends RunResult

  // Spinal generates RAM initialization files in workspacePath/tmp/job_1 even
  // with distinct workspaceNames. Concurrent XLEN/RF variants must not share it.
  var simCfg = Config.sim.workspacePath(s"simWorkspace/${cfg.name}").workspaceName("SimDUT")
  if (wave) simCfg = simCfg.withFstWave
  if (noOpt) simCfg = simCfg.noOptimisation

  simCfg.compile(SimDUT(cfg)).doSim { dut =>
    val pl = dut.top.core.pipeline
    var results = List.empty[RunResult]
    val lineBytes = cfg.lineBytes
    val memBytes = dut.mem.wordCount * lineBytes
    val baseAddr = (cfg.resetVector % memBytes).toInt

    fork {
      while (true) {
        dut.clockDomain.clockToggle()
        sleep(5)
      }
    }

    def snapshot(cycle: Long): CycleSnap = {
      val trapBits = dut.trap.toLong
      val pipesSnap = pl.pipes.map { c =>
        PipeSnap(
          id = c.id,
          opcode = opcodeName(c.ir.toLong),
          stage = c.stage.toEnum.toString,
          start = pl.start(c.id).toBoolean,
          stall = pl.stall(c.id).toBoolean,
          kill = ((pl.kill.toLong >> c.id) & 1) == 1,
          finished = pl.finished(c.id).toBoolean,
          trap = ((trapBits >> c.id) & 1) == 1,
          pc = c.pc.toBigInt.toLong,
          ir = c.ir.toLong,
          r1 = c.r1.toBigInt.toLong,
          r2 = c.r2.toBigInt.toLong
        )
      }.toSeq
      CycleSnap(
        n = cycle.toInt,
        fetchedJump = pl.fetchedJump.toBoolean,
        jumping = pl.jumping.toBoolean,
        jumped = pl.jumped.toBoolean,
        jumpPipeIdx = pl.jumpPipeIdx.toInt,
        pcBase = pl.pcBase.toBigInt.toLong,
        pc2 = pl.pc2.toBigInt.toLong,
        ir2 = pl.ir2.toBigInt.longValue,
        pipes = pipesSnap,
        regs = Seq.empty,
        instsRet = pl.minstret.map(_.toBigInt.toInt).getOrElse(-1)
      )
    }

    for (elfPath <- elfFilesOrDefault) {
      println(s"\n=== Running $elfPath ===")
      val bytes = java.nio.file.Files.readAllBytes(java.nio.file.Paths.get(elf2bin(elfPath)))
      val pw = Option.when(trace)(new PrintWriter(new FileWriter(elfPath.replaceAll("\\.(elf|out)$", "") + ".log", false)))

      dut.clockDomain.assertReset()
      for (i <- 0 until dut.mem.wordCount) dut.mem.setBigInt(i, 0)
      require(bytes.length <= memBytes, s"$elfPath exceeds simulation RAM")
      val image = Array.fill[Byte](baseAddr % lineBytes)(0) ++ bytes
      for ((chunk, idx) <- image.grouped(lineBytes).zipWithIndex)
        dut.mem.setBigInt((baseAddr / lineBytes + idx) % dut.mem.wordCount,
          BigInt(0.toByte +: chunk.padTo(lineBytes, 0.toByte).reverse))
      dut.clockDomain.waitRisingEdge(2)
      dut.clockDomain.deassertReset()

      var cycles = 0L
      var runDone = false
      var runResult: RunResult = Failure(elfPath, s"Timeout after $maxCycles cycles")
      // riscv-tests env/p: a store to tohost ends the test, 1 = pass, else (testnum << 1) | 1
      val tohostWord = tohostAddr(elfPath).map(a => (a & (memBytes - 1)) / cfg.dataBytes)
      val dmem = dut.top.dmemIF

      while (cycles < maxCycles && !runDone) {
        val snap = pw.map(_ => snapshot(cycles))
        for (t <- tohostWord if dmem.valid.toBoolean && dmem.wren.get.toBoolean &&
             (dmem.addr.toLong % (memBytes / cfg.dataBytes)) == t) {
          val v = dmem.writeData.get.toBigInt.toLong
          val instret = pl.minstret.map(_.toBigInt.toLong).getOrElse(-1L)
          runResult = Success(elfPath, instret, cycles, if (v == 1) 0 else (v >>> 1).max(1L))
          runDone = true
        }
        dut.clockDomain.waitRisingEdge()
        cycles += 1
        for (s <- snap; w <- pw) {
          s.regs = (0 until cfg.regCount).map(i => dut.top.rf.getBigInt(i).toLong)
          w.println(write(s))
        }

        val trap = dut.trap.toInt
        if (trap != 0) {
          val c = pl.pipes(Integer.numberOfTrailingZeros(trap))
          if (c.stage.toEnum == Stage.S1 && !c.stall.toBoolean) {
            val pc = c.pc.toBigInt.toLong
            val ir = c.ir.toLong
            def reg(i: Int) = dut.top.rf.getBigInt(i).toLong
            if (ir == 0x73) {
              reg(15) match {
                case SYS_EXIT =>
                  val exitCode = reg(10)
                  val instret = pl.minstret.map(_.toBigInt.toLong).getOrElse(-1L)
                  println(s"Completed $instret instructions in $cycles cycles (CPI ${"%.3f".format(cycles.toDouble / instret)})")
                  println(s"EXIT STATUS: $exitCode")
                  runResult = Success(elfPath, instret, cycles, exitCode)
                  runDone = true
                case SYS_WRITE =>
                  val sb = new StringBuilder()
                  for (i <- 0L until reg(12)) {
                    val addr = (reg(11) + i) & (memBytes - 1)
                    val line = dut.mem.getBigInt(addr / lineBytes)
                    sb.append(((line >> ((addr % lineBytes).toInt * 8)) & 0xFF).toByte.toChar)
                  }
                  print(sb.toString)
                case n =>
                  println(f"Unhandled syscall #$n at PC $pc%08x")
                  runResult = Failure(elfPath, s"Unhandled syscall #$n")
                  runDone = true
              }
            } else {
              println(f"Unrecognized trap instruction $ir%08x at PC $pc%08x")
              runResult = Failure(elfPath, f"Unrecognized trap instruction $ir%08x at $pc%08x")
              runDone = true
            }
          }
        }
      }
      pw.foreach(_.close())
      if (!runDone) println(s"TIMEOUT: $elfPath didn't finish after $maxCycles cycles")
      results = results :+ runResult
    }

    println("\n" + "=" * 60)
    println(s"SIMULATION SUMMARY (${cfg.name})")
    println("=" * 60)
    var allSuccess = true
    results.foreach {
      case Success(file, insts, cyc, exit) =>
        println(s"RESULT ${if (exit == 0) "PASS" else "FAIL"} $file instret=$insts cycles=$cyc exit=$exit")
        if (exit != 0) allSuccess = false
      case Failure(file, reason) =>
        println(s"RESULT FAIL $file reason=$reason")
        allSuccess = false
    }
    println("=" * 60)

    if (allSuccess) simSuccess() else simFailure("Some tests failed")
  }
}

// Lightweight interactive TUI to browse the generated log (hw/a.log by default)
object Surov3TraceTui extends App {
  val logPath = args.headOption.getOrElse("hw/a.log")
  // Keep only non-empty JSON-looking lines; ignore trap/status text.
  val lines = scala.io.Source.fromFile(logPath).getLines().filter(_.trim.startsWith("{")).toVector
  println(s"[TUI] Read ${lines.length} JSON-like lines from $logPath")

  def parseCycle(line: String): Option[CycleSnap] =
    Try {
      read[CycleSnap](line)
    }.toOption

  val cycles = lines.zipWithIndex.flatMap { case (ln, idx) =>
    parseCycle(ln).orElse {
      println(s"[TUI] Parse failed at line $idx: $ln")
      None
    }
  }
  println(s"[TUI] Parsed ${cycles.length} cycles")

  val pcFirst = collection.mutable.HashMap.empty[Long, Int]
  cycles.foreach { c =>
    c.pipes.foreach { p =>
      if (!pcFirst.contains(p.pc)) pcFirst(p.pc) = c.n
    }
  }

  var cursor = 0
  def show(i: Int): Unit = {
    if (cycles.isEmpty) { println("No cycles parsed."); return }
    val c = cycles(i)
    val ir2Masked    = BigInt(c.ir2 & 0xffffffffffffffffL)
    val digits       = math.max(8, ((ir2Masked.bitLength max 32) + 3) / 4)
    val ir2HexPadded = {
      val s = ir2Masked.toString(16)
      ("0" * (digits - s.length)) + s
    }
    val ir2Chunks = ir2HexPadded.grouped(8).mkString("[", ", ", "]")

    println(f"[cycle ${c.n}] pcBase=${c.pcBase}%08x pc2=${c.pc2}%08x fetchedJump=${c.fetchedJump} jumping=${c.jumping} jumped=${c.jumped} jumpPipeIdx=${c.jumpPipeIdx} instsRet=${c.instsRet} ir2=${ir2Chunks}")

    def pipeBox(p: PipeSnap): (Seq[String], String) = {
      def b(v: Boolean) = if (v) "✓" else "✗"
      val header   = f"P${p.id} | ${p.stage} | ${p.opcode}"
      val pcLine   = f"pc=${p.pc}%08x"
      val irLine   = f"ir=${p.ir}%08x"
      val status   = f"start=${b(p.start)} stall=${b(p.stall)} kill=${b(p.kill)} fin=${b(p.finished)} trap=${b(p.trap)}"
      val regsLine = f"r1=${p.r1}%08x r2=${p.r2}%08x"
      val lines    = Seq(header, pcLine, irLine, status, regsLine)
      val width    = lines.map(_.length).max
      val border   = "+" + ("-" * (width + 2)) + "+"
      def row(text: String) = "| " + text + (" " * (width - text.length)) + " |"
      (border +: lines.map(row), border)
    }

    val boxes = c.pipes.map(pipeBox)
    val combinedLines = boxes.zipWithIndex.flatMap { case ((boxLines, border), idx) =>
      if (idx == boxes.size - 1) boxLines :+ border else boxLines
    }
    println(combinedLines.mkString("\n"))
  }

  def showRegs(i: Int): Unit = {
    if (cycles.isEmpty) { println("No cycles parsed."); return }
    val regs = cycles(i).regs
    val rows = regs.grouped(4).zipWithIndex.map { case (g, row) =>
      g.zipWithIndex.map { case (v, idx) =>
        val regIdx = row * 4 + idx
        f"x$regIdx%02d=0x${v & 0xffffffffffffffffL}%08x" // assume rv32
      }.mkString(" ")
    }
    println(rows.mkString("\n"))
  }

  def help(): Unit = {
    println("Commands: n/next, p/prev, c <num>, pc <hex>, r/regs, q, h")
  }

  help()
  show(cursor)
  Iterator.continually(scala.io.StdIn.readLine("> ")).takeWhile(_ != null).foreach {
    case null => ()
    case s if s == "q" => System.exit(0)
    case s if s == "n" || s == "next" =>
      cursor = (cursor + 1).min(cycles.size - 1); show(cursor)
    case s if s == "p" || s == "prev" =>
      cursor = (cursor - 1).max(0); show(cursor)
    case s if s.startsWith("c ") =>
      val n = s.split("\\s+")(1).toInt
      cycles.indexWhere(_.n == n) match {
        case -1 => println(s"cycle $n not found")
        case idx => cursor = idx; show(cursor)
      }
    case s if s.startsWith("pc ") =>
      val pc = java.lang.Long.parseLong(s.split("\\s+")(1).replace("0x",""), 16)
      pcFirst.get(pc) match {
        case Some(n) =>
          val idx = cycles.indexWhere(_.n == n)
          if (idx >= 0) { cursor = idx; show(cursor) } else println(s"pc 0x$pc not found in cycles")
        case None => println(s"pc 0x$pc not found")
      }
    case s if s == "r" || s == "regs" =>
      showRegs(cursor)
    case s if s == "h" || s == "help" => help()
    case other => println(s"unrecognized: $other"); help()
  }
}
