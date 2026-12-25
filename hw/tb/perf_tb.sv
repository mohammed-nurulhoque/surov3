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
// -GISSUE_WIDTH=N: match Surov3's --issueWidth=N (1, 2 or 4). Only fetch widens.
// CORE_PARAMS overrides upstream RTL parameters for the RV32E comparison.
`ifndef CORE_PARAMS
  `define CORE_PARAMS
`endif
`timescale 1ns/1ps
module tb #(parameter int ISSUE_WIDTH = 1);
  localparam [31:0] IO_BASE = 32'h00F0_0000;
  localparam int FETCH_SHIFT = 2 + $clog2(ISSUE_WIDTH);

  logic clk = 0;
  always #5 clk = ~clk;
  logic reset = 1;

  logic [31:0] mem [0:16383];
  logic [63:0] cycle = 0;
  always @(posedge clk) cycle <= cycle + 1;

  // generic ports driven by the core adapter below
  logic        i_req;
  logic [31:0] i_addr;
  logic [32*ISSUE_WIDTH-1:0] i_rdata;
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
`ifdef CORE_HAZARD
  // AHB can accept a read address while the previous write data is valid.
  logic [31:0] ahb_addr;
  logic [1:0] ahb_trans;
  logic ahb_write;
  wire read_req = ahb_trans[1] && !ahb_write;
  wire [31:0] read_addr = ahb_addr;
`else
  wire read_req = d_req && !d_we;
  wire [31:0] read_addr = d_addr;
`endif

  always @(posedge clk) begin
    if (!reset && i_req) begin
      for (int lane = 0; lane < ISSUE_WIDTH; lane++)
        i_rdata[32*lane +: 32] <= mem[i_addr[15:2] + 14'(lane)];
    end
    if (!reset && d_req && d_we) begin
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
    end
    if (!reset && read_req) begin
      d_rdata <= read_addr[31:20] == IO_BASE[31:20] ? cycle[31:0] : mem[read_addr[15:2]];
`ifdef CORE_HAZARD
      if (d_we && !d_io && read_addr[31:2] == d_addr[31:2])
        for (int b = 0; b < 4; b++)
          if (d_wmask[b]) d_rdata[8*b +: 8] <= d_wdata[8*b +: 8];
`endif
    end
    // Preserve the archived metric: cycles with at least one RAM read.
    if (!reset && (i_req || (read_req && read_addr[31:20] != IO_BASE[31:20]))) reads <= reads + 1;
  end

  initial begin
    if (!$value$plusargs("prog=%s", prog)) begin
      $display("usage: +prog=file.hex");
      $finish;
    end
    if (!$value$plusargs("saif=%s", saif)) saif = "activity.saif";
    $readmemh(prog, mem);
`ifdef CORE_IBEX
    // Generate an actual asynchronous reset edge even when the core clock
    // is gated off at time zero (including one-hot recoded multiplier FFs).
    reset = 0;
    #1 reset = 1;
`endif
    repeat (5) @(posedge clk);
    reset = 0;
`ifdef EMBENCH
    // Includes warmup and verification; some kernels use software FP.
    repeat (1_000_000_000) @(posedge clk);
`elsif CORE_IBEX
    repeat (5_000_000) @(posedge clk);
`else
    repeat (400_000_000) @(posedge clk);
`endif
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
`ifdef EMBENCH
  `CORE_PARAMS
`elsif GATELEVEL
  // Parameters already applied.
`else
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
`elsif CORE_HAZARD
  logic [1:0] i_trans;
  logic [2:0] ahb_size;
  assign i_req = i_trans[1];
  assign d_req = d_we;
  always @(posedge clk) begin
    d_we <= !reset && ahb_trans[1] && ahb_write;
    d_addr <= ahb_addr;
    d_wmask <= (ahb_size == 0 ? 4'b0001 : ahb_size == 1 ? 4'b0011 : 4'b1111) << ahb_addr[1:0];
  end
  hazard3_cpu_2port `CORE_PARAMS core (
    .clk(clk), .clk_always_on(clk), .rst_n(!reset),
    .pwrup_ack(1'b1), .unblock_in(1'b0), .fence_rdy(1'b1),
    .i_haddr(i_addr), .i_htrans(i_trans), .i_hrdata(i_rdata), .i_hready(1'b1), .i_hresp(1'b0),
    .d_haddr(ahb_addr), .d_htrans(ahb_trans), .d_hwrite(ahb_write), .d_hsize(ahb_size),
    .d_hwdata(d_wdata), .d_hrdata(d_rdata), .d_hready(1'b1), .d_hresp(1'b0), .d_hexokay(1'b1),
    .dbg_req_halt('0), .dbg_req_halt_on_reset('0), .dbg_req_resume('0), .dbg_data0_rdata('0),
    .dbg_instr_data('0), .dbg_instr_data_vld('0), .dbg_sbus_addr('0), .dbg_sbus_write('0),
    .dbg_sbus_size('0), .dbg_sbus_vld('0), .dbg_sbus_wdata('0),
    .mhartid_val('0), .eco_version('0), .irq('0), .soft_irq('0), .timer_irq('0)
  );
`elsif CORE_OBI
  // OBI: accept every request, return the response on the next cycle.
  logic i_valid, d_valid;
  always @(posedge clk) begin
    i_valid <= !reset && i_req;
    d_valid <= !reset && d_req;
  end
`ifdef CORE_IBEX
  // Ibex starts at boot_addr + 0x80. One ROM jump at -128 reaches the
  // unchanged benchmark at zero, before the timed region.
  // Allow the gated clock to settle before changing synchronous responses
  // in zero-delay gate simulation. Keep one cycle of bus latency.
  logic boot_jump;
  logic [31:0] ibex_instr, ibex_data;
  logic ibex_iv, ibex_dv;
  always @(posedge clk) boot_jump <= i_req && i_addr == 32'hffff_ff80;
  assign #1 ibex_instr = boot_jump ? 32'h0800006f : i_rdata;
  assign #1 ibex_data = d_rdata;
  assign #1 ibex_iv = i_valid;
  assign #1 ibex_dv = d_valid;
  ibex_top `CORE_PARAMS core (
    .clk_i(clk), .rst_ni(!reset), .test_en_i(1'b0), .hart_id_i('0),
    .boot_addr_i(32'hffff_ff00), .fetch_enable_i(4'b0101), .ram_cfg_i('0),
    .instr_addr_o(i_addr), .instr_rdata_i(ibex_instr),
    .instr_rvalid_i(ibex_iv), .data_rvalid_i(ibex_dv), .data_rdata_i(ibex_data),
    .instr_err_i(1'b0), .instr_rdata_intg_i('0), .data_rdata_intg_i('0),
    .scramble_key_valid_i('0), .scramble_key_i('0), .scramble_nonce_i('0),
`else
  cve2_core `CORE_PARAMS core (
    .clk_i(clk), .rst_ni(!reset), .test_en_i(1'b0), .hart_id_i('0),
    .boot_addr_i('0), .fetch_enable_i(1'b1),
    .instr_addr_o(i_addr), .instr_rdata_i(i_rdata), .instr_err_i(1'b0),
    .instr_rvalid_i(i_valid), .data_rvalid_i(d_valid), .data_rdata_i(d_rdata),
    .x_issue_ready_i('0), .x_issue_resp_i('0), .x_result_valid_i('0), .x_result_i('0),
    .dm_halt_addr_i('0), .dm_exception_addr_i('0),
`endif
    .instr_req_o(i_req), .instr_gnt_i(1'b1),
    .data_req_o(d_req), .data_gnt_i(1'b1),
    .data_we_o(d_we), .data_be_o(d_wmask), .data_addr_o(d_addr),
    .data_wdata_o(d_wdata), .data_err_i(1'b0),
    .irq_software_i('0), .irq_timer_i('0), .irq_external_i('0),
    .irq_fast_i('0), .irq_nm_i('0), .debug_req_i('0)
  );
`elsif CORE_SUROV3
  // Native synchronous ports (Surov3_RF_Top generated with resetVector=0).
  logic imem_valid, dmem_valid, dmem_wren;
  logic [31-FETCH_SHIFT:0] imem_addr;
  logic [29:0] dmem_addr;
  logic [31:0] dmem_wdata;
  logic [3:0] dmem_wmask;
  assign i_req = imem_valid;
  assign i_addr = {imem_addr, {FETCH_SHIFT{1'b0}}};
  assign d_req = dmem_valid;
  assign d_we = dmem_wren;
  assign d_wmask = dmem_wmask;
  assign d_addr = {dmem_addr, 2'b00};
  assign d_wdata = dmem_wdata;
  Surov3_RF_Top core (
`ifdef SURO_TRAPS
    .irq_timer(1'b0), .irq_external(1'b0), .irq_software(1'b0),
`endif
    .clk(clk), .reset(reset), .trap(),
    .imemIF_addr(imem_addr), .imemIF_valid(imem_valid), .imemIF_readData(i_rdata), .imemIF_ready(1'b1),
    .dmemIF_addr(dmem_addr), .dmemIF_valid(dmem_valid), .dmemIF_readData(d_rdata),
    .dmemIF_wren(dmem_wren), .dmemIF_writeData(dmem_wdata), .dmemIF_ready(1'b1), .dmemIF_wmask(dmem_wmask)
  );
`endif
endmodule
