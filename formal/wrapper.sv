// riscv-formal wrapper for Surov3_RF_Top (generated with --rvfi=true).
// Memory ports follow the synchronous SRAM contract the core relies on: read data
// arrives the cycle after a request and holds until the next request; its value is
// otherwise chosen by the solver. SUROV3_TRAPS: interrupt inputs are unconstrained.
module rvfi_wrapper (
	input clock,
	input reset,
	`RVFI_OUTPUTS
);
	localparam XLEN = `RISCV_FORMAL_XLEN;
	localparam BYTES = XLEN / 8;
	(* keep *) wire [XLEN-3:0] imem_addr;
	(* keep *) wire        imem_valid;
	(* keep *) `rvformal_rand_reg [31:0] imem_next;
	(* keep *) reg  [31:0] imem_rdata;

	(* keep *) wire [XLEN-$clog2(BYTES)-1:0] dmem_addr;
	(* keep *) wire        dmem_valid;
	(* keep *) wire        dmem_wren;
	(* keep *) wire [XLEN-1:0] dmem_wdata;
	(* keep *) wire [BYTES-1:0] dmem_wmask;
	(* keep *) `rvformal_rand_reg [XLEN-1:0] dmem_next;
	(* keep *) reg  [XLEN-1:0] dmem_rdata;

	always @(posedge clock) begin
		if (imem_valid) imem_rdata <= imem_next;
		if (dmem_valid && !dmem_wren) dmem_rdata <= dmem_next;
	end

	// surov3 does not raise the misaligned load/store and instruction-address exceptions:
	// exclude exactly those executions (taken branches only; reserved encodings, which
	// define no such exception, stay unconstrained).
	wire [6:0]  opcode = rvfi_insn[6:0];
	wire [2:0]  funct3 = rvfi_insn[14:12];
	wire [XLEN-1:0] imm_i = $signed(rvfi_insn[31:20]);
	wire [XLEN-1:0] imm_s = $signed({rvfi_insn[31:25], rvfi_insn[11:7]});
	wire [XLEN-1:0] ld_addr = rvfi_rs1_rdata + imm_i;
	wire [XLEN-1:0] st_addr = rvfi_rs1_rdata + imm_s;
	wire [XLEN-1:0] jalr_target = rvfi_rs1_rdata + imm_i;
	function misaligned(input [XLEN-1:0] a, input [1:0] sz);
		misaligned = (sz == 2'd1 && a[0]) || (sz == 2'd2 && |a[1:0]) ||
		             (sz == 2'd3 && |a[2:0]);
	endfunction
	wire load_ok   = XLEN == 64 ? funct3 != 3'b111 : funct3 != 3'b011 && funct3[2:1] != 2'b11;
	wire store_ok  = !funct3[2] && (XLEN == 64 || funct3[1:0] != 2'b11);
	wire branch_ok = funct3[2:1] != 2'b01;
	wire eq  = rvfi_rs1_rdata == rvfi_rs2_rdata;
	wire lt  = $signed(rvfi_rs1_rdata) < $signed(rvfi_rs2_rdata);
	wire ltu = rvfi_rs1_rdata < rvfi_rs2_rdata;
	wire taken = (funct3[2] ? (funct3[1] ? ltu : lt) : eq) ^ funct3[0];
	always @* begin
		if (!reset && rvfi_valid) begin
			if (opcode == 7'b0000011 && load_ok)  assume (!misaligned(ld_addr, funct3[1:0]));
			if (opcode == 7'b0100011 && store_ok) assume (!misaligned(st_addr, funct3[1:0]));
			if (opcode == 7'b1100011 && branch_ok && taken) assume (!rvfi_insn[8]);  // imm_b[1]
			if (opcode == 7'b1101111) assume (!rvfi_insn[21]);                       // imm_j[1]
			if (opcode == 7'b1100111 && funct3 == 3'b000) assume (!jalr_target[1]);
		end
	end

`ifdef SUROV3_TRAPS
	(* keep *) `rvformal_rand_reg irq_timer;
	(* keep *) `rvformal_rand_reg irq_external;
	(* keep *) `rvformal_rand_reg irq_software;
`endif

	Surov3_RF_Top uut (
		.clk             (clock),
		.reset           (reset),
		.trap            (),
		.imemIF_addr     (imem_addr),
		.imemIF_valid    (imem_valid),
		.imemIF_readData (imem_rdata),
		.imemIF_ready    (1'b1),
		.dmemIF_addr     (dmem_addr),
		.dmemIF_valid    (dmem_valid),
		.dmemIF_readData (dmem_rdata),
		.dmemIF_wren     (dmem_wren),
		.dmemIF_writeData(dmem_wdata),
		.dmemIF_ready    (1'b1),
		.dmemIF_wmask    (dmem_wmask),
`ifdef SUROV3_TRAPS
		.irq_timer       (irq_timer),
		.irq_external    (irq_external),
		.irq_software    (irq_software),
`endif
		`RVFI_CONN
	);
endmodule
