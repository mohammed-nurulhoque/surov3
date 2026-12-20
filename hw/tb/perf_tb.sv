// Common performance testbench: one core (selected with +define+CORE_<NAME>) on a
// 64 KB RAM with synchronous, single-cycle reads (data the cycle after the request,
// like FPGA block RAM / ASIC SRAM). Cores with separate instruction and data buses
// get one port each; single-bus cores use the data port only.
//
// I/O at 0x00F0_0000 (inside FemtoRV32's 24-bit address space):
//   +0x00 W  putchar          +0x04 W  exit(code)
//   +0x08 W  marker: 1 = start, 2 = stop (cycles and memory accesses between them are reported)
//   +0x0C R  cycle counter (low 32 bits)
//
// Run: ./Vtb +prog=program.hex   (one 32-bit little-endian word per line)
// +define+GATELEVEL: the core is a synthesized netlist (parameters already applied).
// +define+POWER: dump switching activity (+saif=file) between the markers, then stop.
// +define+PROFILE_MUL: single-issue Surov3 with RVFI, for scripts/perf/mul.py.
`timescale 1ns/1ps
module tb;
  localparam [31:0] IO_BASE = 32'h00F0_0000;

  logic clk = 0;
  always #5 clk = ~clk;
  logic reset = 1;

  logic [31:0] mem [0:16383];
  logic [63:0] cycle = 0;
  always @(posedge clk) cycle <= cycle + 1;

  // generic ports driven by the core adapter below
  logic        i_req;
  logic [31:0] i_addr;
  logic [31:0] i_rdata;
  logic        d_req, d_we;
  logic [3:0]  d_wmask;
  logic [31:0] d_addr, d_wdata;
  logic [31:0] d_rdata;

  longint reads = 0, writes = 0;
  longint m_cycle = 0, m_reads = 0, m_writes = 0;
  string prog, saif;

`ifdef PROFILE_MUL
  // Observe retirement, not fetch or the iterative ALU. Only count the
  // benchmark body; in particular, exclude libc's result formatting.
  bit measured = 0;
  longint retired = 0, last_fetch = 0;
  always @(posedge clk) begin
    // Single-issue MUL requests the next instruction exactly once, in S1.
    // Timing from the previous retirement would include e.g. a LUI fetch bubble.
    if (i_req) last_fetch <= cycle;
    if (core.rvfi_valid) begin
      if (core.rvfi_trap) $fatal(1, "trap at %08x", core.rvfi_pc_rdata);
      if (measured) begin
        retired <= retired + 1;
        if ((core.rvfi_insn & 32'hfe00407f) == 32'h02000033)
          $display("MUL %0d %0d %08x %08x %08x %08x", retired, cycle - last_fetch + 1,
                   core.rvfi_insn, core.rvfi_rs1_rdata, core.rvfi_rs2_rdata, core.rvfi_rd_wdata);
      end
    end
  end
`endif

  wire d_io = d_addr[31:20] == IO_BASE[31:20];

  always @(posedge clk) begin
    if (!reset && i_req) begin
      i_rdata <= mem[i_addr[15:2]];
      reads <= reads + 1;
    end
    if (!reset && d_req) begin
      if (d_we) begin
        if (d_io) begin
          case (d_addr[7:0])
            8'h00: begin $write("%c", d_wdata[7:0]); $fflush(); end
            8'h04: begin
              $display("PERF exit=%0d", d_wdata);
              $finish;
            end
            8'h08: begin
              if (d_wdata == 1) begin
                m_cycle = cycle; m_reads = reads; m_writes = writes;
`ifdef PROFILE_MUL
                measured <= 1;
`endif
`ifdef POWER
                $dumpfile(saif);
                $dumpvars(0, tb.core);
`endif
              end else begin
                $display("PERF cycles=%0d reads=%0d writes=%0d", cycle - m_cycle, reads - m_reads, writes - m_writes);
`ifdef PROFILE_MUL
                measured <= 0;
                $display("PERF retired=%0d", retired);
`endif
`ifdef POWER
                $finish;
`endif
              end
            end
            default: ;
          endcase
        end else begin
          for (int b = 0; b < 4; b++)
            if (d_wmask[b]) mem[d_addr[15:2]][8*b +: 8] <= d_wdata[8*b +: 8];
          writes <= writes + 1;
        end
      end else begin
        d_rdata <= d_io ? cycle[31:0] : mem[d_addr[15:2]];
        if (!d_io) reads <= reads + 1;
      end
    end
  end

  initial begin
    if (!$value$plusargs("prog=%s", prog)) begin
      $display("usage: +prog=file.hex");
      $finish;
    end
    if (!$value$plusargs("saif=%s", saif)) saif = "activity.saif";
    $readmemh(prog, mem);
    repeat (5) @(posedge clk);
    reset = 0;
    repeat (400_000_000) @(posedge clk);
    $display("PERF timeout");
    $finish;
  end

`ifdef CORE_PICORV32
  // Native interface: mem_ready the cycle after mem_valid, rdata held between transfers.
  logic mem_valid, mem_ready, mem_instr;
  logic [31:0] mem_addr, mem_wdata;
  logic [3:0] mem_wstrb;
  logic busy = 0;
  always @(posedge clk) busy <= mem_valid && !busy && !reset;
  assign mem_ready = busy;
  assign i_req = 0;
  assign i_addr = 0;
  assign d_req = mem_valid && !busy;
  assign d_we = |mem_wstrb;
  assign d_wmask = mem_wstrb;
  assign d_addr = mem_addr;
  assign d_wdata = mem_wdata;
  picorv32
`ifndef GATELEVEL
  #(
    .ENABLE_COUNTERS(0), .ENABLE_COUNTERS64(0), .LATCHED_MEM_RDATA(1),
    .TWO_STAGE_SHIFT(0), .CATCH_MISALIGN(0), .CATCH_ILLINSN(0)
  )
`endif
  core (
    .clk(clk), .resetn(!reset), .trap(),
    .mem_valid(mem_valid), .mem_instr(mem_instr), .mem_ready(mem_ready),
    .mem_addr(mem_addr), .mem_wdata(mem_wdata), .mem_wstrb(mem_wstrb), .mem_rdata(d_rdata),
    .mem_la_read(), .mem_la_write(), .mem_la_addr(), .mem_la_wdata(), .mem_la_wstrb(),
    .pcpi_valid(), .pcpi_insn(), .pcpi_rs1(), .pcpi_rs2(),
    .pcpi_wr(1'b0), .pcpi_rd(32'b0), .pcpi_wait(1'b0), .pcpi_ready(1'b0),
    .irq(32'b0), .eoi(), .trace_valid(), .trace_data()
  );
`elsif CORE_FEMTORV32
  // rstrb starts a read (data next cycle); a non-zero wmask writes in the same cycle.
  logic [31:0] mem_addr, mem_wdata;
  logic [3:0] mem_wmask;
  logic mem_rstrb;
  assign i_req = 0;
  assign i_addr = 0;
  assign d_req = mem_rstrb || |mem_wmask;
  assign d_we = |mem_wmask;
  assign d_wmask = mem_wmask;
  assign d_addr = mem_addr;
  assign d_wdata = mem_wdata;
  FemtoRV32 core (
    .clk(clk), .mem_addr(mem_addr), .mem_wdata(mem_wdata), .mem_wmask(mem_wmask),
    .mem_rdata(d_rdata), .mem_rstrb(mem_rstrb), .mem_rbusy(1'b0), .mem_wbusy(1'b0),
    .reset(!reset)
  );
`elsif CORE_SERV
  // Wishbone instruction and data buses, ack the cycle after cyc.
  logic ibus_cyc, dbus_cyc, dbus_we, iack = 0, dack = 0;
  logic [31:0] ibus_adr, dbus_adr, dbus_dat;
  logic [3:0] dbus_sel;
  always @(posedge clk) begin
    iack <= ibus_cyc && !iack && !reset;
    dack <= dbus_cyc && !dack && !reset;
  end
  assign i_req = ibus_cyc && !iack;
  assign i_addr = ibus_adr;
  assign d_req = dbus_cyc && !dack;
  assign d_we = dbus_we;
  assign d_wmask = dbus_sel;
  assign d_addr = dbus_adr;
  assign d_wdata = dbus_dat;
  serv_rf_top core (
    .clk(clk), .i_rst(reset), .i_timer_irq(1'b0),
    .o_ibus_adr(ibus_adr), .o_ibus_cyc(ibus_cyc), .i_ibus_rdt(i_rdata), .i_ibus_ack(iack),
    .o_dbus_adr(dbus_adr), .o_dbus_dat(dbus_dat), .o_dbus_sel(dbus_sel), .o_dbus_we(dbus_we),
    .o_dbus_cyc(dbus_cyc), .i_dbus_rdt(d_rdata), .i_dbus_ack(dack),
    .o_ext_rs1(), .o_ext_rs2(), .o_ext_funct3(), .i_ext_rd(32'b0), .i_ext_ready(1'b0), .o_mdu_valid()
  );
`elsif CORE_VEXRISCV
  logic icyc, istb, dcyc, dstb, dwe, iack = 0, dack = 0;
  logic [29:0] iadr, dadr;
  logic [31:0] dmosi;
  logic [3:0] dsel;
  always @(posedge clk) begin
    iack <= icyc && istb && !iack && !reset;
    dack <= dcyc && dstb && !dack && !reset;
  end
  assign i_req = icyc && istb && !iack;
  assign i_addr = {iadr, 2'b00};
  assign d_req = dcyc && dstb && !dack;
  assign d_we = dwe;
  assign d_wmask = dsel;
  assign d_addr = {dadr, 2'b00};
  assign d_wdata = dmosi;
  VexRiscv core (
    .externalResetVector(32'h0), .timerInterrupt(1'b0), .softwareInterrupt(1'b0),
    .externalInterruptArray(32'b0),
    .iBusWishbone_CYC(icyc), .iBusWishbone_STB(istb), .iBusWishbone_ACK(iack), .iBusWishbone_WE(),
    .iBusWishbone_ADR(iadr), .iBusWishbone_DAT_MISO(i_rdata), .iBusWishbone_DAT_MOSI(),
    .iBusWishbone_SEL(), .iBusWishbone_ERR(1'b0), .iBusWishbone_CTI(), .iBusWishbone_BTE(),
    .dBusWishbone_CYC(dcyc), .dBusWishbone_STB(dstb), .dBusWishbone_ACK(dack), .dBusWishbone_WE(dwe),
    .dBusWishbone_ADR(dadr), .dBusWishbone_DAT_MISO(d_rdata), .dBusWishbone_DAT_MOSI(dmosi),
    .dBusWishbone_SEL(dsel), .dBusWishbone_ERR(1'b0), .dBusWishbone_CTI(), .dBusWishbone_BTE(),
    .clk(clk), .reset(reset)
  );
`elsif CORE_SUROV3
  // Native synchronous ports (Surov3_RF_Top generated with resetVector=0).
  logic imem_valid, dmem_valid, dmem_wren;
  logic [29:0] imem_addr, dmem_addr;
  logic [31:0] dmem_wdata;
  logic [3:0] dmem_wmask;
  assign i_req = imem_valid;
  assign i_addr = {imem_addr, 2'b00};
  assign d_req = dmem_valid;
  assign d_we = dmem_wren;
  assign d_wmask = dmem_wmask;
  assign d_addr = {dmem_addr, 2'b00};
  assign d_wdata = dmem_wdata;
  Surov3_RF_Top core (
    .clk(clk), .reset(reset), .trap(),
    .imemIF_addr(imem_addr), .imemIF_valid(imem_valid), .imemIF_readData(i_rdata), .imemIF_ready(1'b1),
    .dmemIF_addr(dmem_addr), .dmemIF_valid(dmem_valid), .dmemIF_readData(d_rdata),
    .dmemIF_wren(dmem_wren), .dmemIF_writeData(dmem_wdata), .dmemIF_ready(1'b1), .dmemIF_wmask(dmem_wmask)
  );
`endif
endmodule
