# Builds riscv-tests ISA tests and benchmarks for the surov3 simulation harness.
#
#   make isa                               # integer, Zba and Zmmul ELFs in build/sw/isa
#   make dhrystone ARCH=rv32e_zicsr_zba    # build/sw/bench/dhrystone-<ARCH>.elf
#
# Requires scripts/fetch-deps.sh to have populated third_party/.

RISCV_PREFIX ?= riscv-none-elf-
CC      := $(RISCV_PREFIX)gcc
OBJDUMP := $(RISCV_PREFIX)objdump

ROOT   := $(abspath ..)
RT     := $(ROOT)/third_party/riscv-tests
BUILD  ?= $(ROOT)/build/sw
COMMON := $(ROOT)/sw/common
ISAENV := $(ROOT)/sw/isa-env

ARCH ?= rv32i_zicsr_zmmul
ABI  ?= $(if $(filter rv64%,$(ARCH)),lp64,ilp32)$(if $(filter rv32e% rv64e%,$(ARCH)),e)

# ---------------------------------------------------------------- ISA tests
XLEN ?= 32
ISA_BASE := rv$(XLEN)
ISA_ABI := $(if $(filter 64,$(XLEN)),lp64,ilp32)
ISA_MARCH  ?= $(ISA_BASE)i_zicsr_zifencei_zmmul_zba
ISA_SUITES ?= $(ISA_BASE)ui $(ISA_BASE)uzba $(ISA_BASE)um
# ma_data needs misaligned-access support.
ISA_SKIP   ?= $(ISA_BASE)ui-ma_data $(ISA_BASE)um-div% $(ISA_BASE)um-rem%

LDWARN := -Wl,--no-warn-rwx-segments
ISA_CFLAGS := -march=$(ISA_MARCH) -mabi=$(ISA_ABI) -static -nostdlib -nostartfiles $(LDWARN) \
              -I$(ISAENV) -I$(RT)/isa/macros/scalar -T $(COMMON)/link.ld
# Assemble with the E ISA so the assembler rejects any use of x16-x31.
ISA_E_CFLAGS := $(subst -mabi=$(ISA_ABI),-mabi=$(ISA_ABI)e,$(subst $(ISA_BASE)i,$(ISA_BASE)e,$(ISA_CFLAGS)))

define isa_suite
$(1)_TESTS := $$(filter-out $$(ISA_SKIP),$$(patsubst $(RT)/isa/$(1)/%.S,$(1)-%,$$(wildcard $(RT)/isa/$(1)/*.S)))
ISA_ELFS += $$(addprefix $(BUILD)/isa/,$$(addsuffix .elf,$$($(1)_TESTS)))
$(BUILD)/isa/$(1)-%.elf: $(RT)/isa/$(1)/%.S $(ISAENV)/riscv_test.h $(COMMON)/link.ld
	@mkdir -p $$(@D)
	$(CC) $(ISA_CFLAGS) $$< -o $$@
	$(OBJDUMP) -d $$@ > $$(@:.elf=.dump)
$(BUILD)/isa-e/$(1)-%.elf: $(RT)/isa/$(1)/%.S $(ISAENV)/riscv_test.h $(COMMON)/link.ld
	@mkdir -p $$(@D)
	$(CC) $(ISA_E_CFLAGS) $$< -o $$@
endef
$(foreach s,$(ISA_SUITES),$(eval $(call isa_suite,$(s))))

isa: $(ISA_ELFS) $(BUILD)/isa/$(ISA_BASE)-fence-group.elf
isa-e: $(subst /isa/,/isa-e/,$(ISA_ELFS)) $(BUILD)/isa-e/$(ISA_BASE)-mul-check.elf
$(BUILD)/isa/$(ISA_BASE)-fence-group.elf: $(ISAENV)/fence-group.S $(COMMON)/link.ld
	@mkdir -p $(@D)
	$(CC) $(ISA_CFLAGS) $< -o $@

FORWARD_ELFS := $(addprefix $(BUILD)/isa-e/$(ISA_BASE)-,forward.elf group-forward.elf)
isa-e: $(FORWARD_ELFS)
$(FORWARD_ELFS): $(BUILD)/isa-e/$(ISA_BASE)-%.elf: $(ISAENV)/%.S $(ISAENV)/riscv_test.h $(COMMON)/link.ld
	@mkdir -p $(@D)
	$(CC) $(ISA_E_CFLAGS) $< -o $@

isa-e: $(addprefix $(BUILD)/isa-e/$(ISA_BASE)-pair-,private.elf private-fwd.elf shared.elf shared-fwd.elf)
$(BUILD)/isa-e/$(ISA_BASE)-pair-%.elf: $(ISAENV)/issue-pair.S $(ISAENV)/riscv_test.h $(COMMON)/link.ld
	@mkdir -p $(@D)
	$(CC) $(ISA_E_CFLAGS) -DFWD=$(if $(findstring -fwd,$*),1,0) \
	  -DSHARED=$(if $(findstring shared,$*),1,0) $< -o $@

$(BUILD)/isa-e/$(ISA_BASE)-mul.inc: $(ISAENV)/mul-vectors.py
	@mkdir -p $(@D)
	python3 $< $(XLEN) > $@
$(BUILD)/isa-e/$(ISA_BASE)-mul-check.elf: $(ISAENV)/mul-check.S $(BUILD)/isa-e/$(ISA_BASE)-mul.inc \
                                        $(ISAENV)/riscv_test.h $(COMMON)/link.ld
	$(CC) $(ISA_E_CFLAGS) -I$(@D) $< -o $@

isa-list:
	@echo $(ISA_ELFS)

# Unmodified riscv-tests environment (env/p: mtvec/mret boot, tohost exit) for cores
# built with enableTraps; linked at the simulator's reset vector.
ISA_P_SUITES ?= $(ISA_BASE)ui $(ISA_BASE)mi $(ISA_BASE)um
ISA_P_CFLAGS := -march=$(ISA_BASE)i_zicsr_zifencei_zmmul -mabi=$(ISA_ABI) -static -nostdlib -nostartfiles $(LDWARN) \
                -I$(RT)/env/p -I$(RT)/isa/macros/scalar -T $(COMMON)/link.ld
define isa_p_suite
ISA_P_ELFS += $$(patsubst $(RT)/isa/$(1)/%.S,$(BUILD)/isa-p/$(1)-%.elf,$$(wildcard $(RT)/isa/$(1)/*.S))
$(BUILD)/isa-p/$(1)-%.elf: $(RT)/isa/$(1)/%.S $(COMMON)/link.ld
	@mkdir -p $$(@D)
	$(CC) $(ISA_P_CFLAGS) $$< -o $$@
	$(OBJDUMP) -d $$@ > $$(@:.elf=.dump)
endef
$(foreach s,$(ISA_P_SUITES),$(eval $(call isa_p_suite,$(s))))
isa-p: $(filter-out %ma_data.elf $(BUILD)/isa-p/$(ISA_BASE)um-div% $(BUILD)/isa-p/$(ISA_BASE)um-rem%,$(ISA_P_ELFS))
isa-p: $(BUILD)/isa-p/$(ISA_BASE)-zmmul-illegal.elf
$(BUILD)/isa-p/$(ISA_BASE)-zmmul-illegal.elf: $(ISAENV)/zmmul-illegal.S $(COMMON)/link.ld
	@mkdir -p $(@D)
	$(CC) $(ISA_CFLAGS) $< -o $@

ifeq ($(XLEN),64)
isa-p: $(BUILD)/isa-p/rv64i-machine.elf $(BUILD)/isa-p/rv64e-machine.elf
$(BUILD)/isa-p/rv64i-machine.elf: $(ISAENV)/rv64-machine.S $(COMMON)/link.ld
	@mkdir -p $(@D)
	$(CC) $(ISA_CFLAGS) $< -o $@
$(BUILD)/isa-p/rv64e-machine.elf: $(ISAENV)/rv64-machine.S $(COMMON)/link.ld
	@mkdir -p $(@D)
	$(CC) $(ISA_E_CFLAGS) $< -o $@
endif

# --------------------------------------------------------------- benchmarks
OPT ?= -O3
NUMBER_OF_RUNS ?= 200
BENCH_CFLAGS := $(OPT) -march=$(ARCH) -mabi=$(ABI) -static -nostartfiles -specs=nano.specs \
                -ffunction-sections -fdata-sections -Wl,--gc-sections $(LDWARN) -T $(COMMON)/link.ld \
                -I$(COMMON) -Wno-implicit-int -Wno-implicit-function-declaration -Wno-return-type
RUNTIME := $(COMMON)/crt0.S $(COMMON)/syscalls.c

DHRY_SRC := $(RT)/benchmarks/dhrystone
DHRY_GEN := $(BUILD)/bench/dhrystone-src

# Sources are copied so the patched header (NUMBER_OF_RUNS overridable) wins over
# the one next to the original .c files.
$(DHRY_GEN)/dhrystone.h: $(DHRY_SRC)/dhrystone.h
	@mkdir -p $(@D)
	perl -pe 's/^#define NUMBER_OF_RUNS.*/#ifndef NUMBER_OF_RUNS\n#define NUMBER_OF_RUNS 500\n#endif/' $< > $@
$(DHRY_GEN)/%.c: $(DHRY_SRC)/%.c
	@mkdir -p $(@D)
	cp $< $@

DHRY_ELF := $(BUILD)/bench/dhrystone-$(ARCH).elf
$(DHRY_ELF): $(DHRY_GEN)/dhrystone.h $(DHRY_GEN)/dhrystone.c $(DHRY_GEN)/dhrystone_main.c \
             $(ROOT)/sw/bench/dhrystone/harness.c $(ROOT)/sw/bench/dhrystone/util.h $(RUNTIME)
	$(CC) $(BENCH_CFLAGS) -std=gnu99 -DNUMBER_OF_RUNS=$(NUMBER_OF_RUNS) \
	  -I$(DHRY_GEN) -I$(ROOT)/sw/bench/dhrystone \
	  $(DHRY_GEN)/dhrystone.c $(DHRY_GEN)/dhrystone_main.c $(ROOT)/sw/bench/dhrystone/harness.c \
	  $(RUNTIME) -lc_nano -lgcc -o $@
	$(OBJDUMP) -d $@ > $(@:.elf=.dump)

dhrystone: $(DHRY_ELF)

# ------------------------------------------------------------ SuroSoc programs
#   make soc PROG=hello            # build/sw/soc/hello.{elf,bin} (hardware) and hello_sim.* (-DSIM)
# SOC_RAM and SOC_CLOCK_HZ are not file dependencies: rebuild with -B after changing them.
OBJCOPY := $(RISCV_PREFIX)objcopy
PROG ?= hello
SOC_RAM ?= 4096
SOC_CLOCK_HZ ?= 12000000
SOC_DIR := $(ROOT)/sw/soc
SOC_CFLAGS := -Os -march=$(ARCH) -mabi=$(ABI) -ffreestanding -nostdlib -nostartfiles -static \
              -ffunction-sections -fdata-sections -Wl,--gc-sections $(LDWARN) \
              -I$(COMMON) -I$(SOC_DIR) -T $(SOC_DIR)/link.ld -Wl,--defsym=__ram_size=$(SOC_RAM) \
              -DSOC_CLOCK_HZ=$(SOC_CLOCK_HZ)u
SOC_DEPS := $(COMMON)/crt0.S $(SOC_DIR)/runtime.c $(SOC_DIR)/soc.h $(SOC_DIR)/link.ld

$(BUILD)/soc/%_sim.elf: $(SOC_DIR)/%.c $(SOC_DEPS)
	@mkdir -p $(@D)
	$(CC) $(SOC_CFLAGS) -DSIM $(COMMON)/crt0.S $(SOC_DIR)/runtime.c $< -lgcc -o $@
	$(OBJDUMP) -d $@ > $(@:.elf=.dump)
$(BUILD)/soc/%.elf: $(SOC_DIR)/%.c $(SOC_DEPS)
	@mkdir -p $(@D)
	$(CC) $(SOC_CFLAGS) $(COMMON)/crt0.S $(SOC_DIR)/runtime.c $< -lgcc -o $@
	$(OBJDUMP) -d $@ > $(@:.elf=.dump)
$(BUILD)/soc/%.bin: $(BUILD)/soc/%.elf
	$(OBJCOPY) -O binary $< $@

.SECONDARY:
soc: $(BUILD)/soc/$(PROG).bin $(BUILD)/soc/$(PROG)_sim.bin

# ------------------------------------------- cross-core benchmarks (hw/tb/perf_tb.sv)
# One binary per benchmark and base ISA (build/sw/perf/<isa>/), runnable on every core
# implementing that ISA.
PERF_DIR := $(ROOT)/sw/perf
PERF_RUNS ?= 100
CM_ITERATIONS ?= 2
CM := $(ROOT)/third_party/coremark
PERF_CFLAGS = -O3 -march=$(1) -mabi=$(if $(filter rv32e%,$(1)),ilp32e,ilp32) -static -nostartfiles \
              -specs=nano.specs -ffunction-sections -fdata-sections -Wl,--gc-sections $(LDWARN) \
              -I$(COMMON) -I$(PERF_DIR) -T $(SOC_DIR)/link.ld -Wl,--defsym=__ram_size=65536
PERF_RUNTIME := $(COMMON)/crt0.S $(PERF_DIR)/syscalls.c
CM_SOURCES := $(CM)/core_list_join.c $(CM)/core_main.c $(CM)/core_matrix.c $(CM)/core_state.c $(CM)/core_util.c
DH_FLAGS := -std=gnu99 -DNUMBER_OF_RUNS=$(PERF_RUNS) -I$(DHRY_GEN) \
            -Wno-implicit-int -Wno-implicit-function-declaration -Wno-return-type
CM_FLAGS := -I$(CM) -I$(PERF_DIR)/coremark -DITERATIONS=$(CM_ITERATIONS) -DPERFORMANCE_RUN=1

# Both compilers use exactly the same startup, linker script and libraries.
ifdef PERF_CLANG
EMB_CLANG := $(PERF_CLANG)
EMB_TUNE := $(PERF_TUNE)
endif
ifdef EMB_CLANG
EMB_SYSROOT := $(shell $(CC) -print-sysroot)
endif
define clang_perf
	@mkdir -p $$@.obj
	cd $$@.obj && $(EMB_CLANG) --target=riscv32-unknown-elf --sysroot=$(EMB_SYSROOT) \
	  $(filter -O% -march=% -mabi=% -I% -ffunction-sections -fdata-sections,$(call PERF_CFLAGS,$(1))) \
	  $(2) $(EMB_TUNE) -c $$(filter %.c,$$^)
	$(CC) $(call PERF_CFLAGS,$(1)) $$(filter %.S,$$^) \
	  $$(addprefix $$@.obj/,$$(notdir $$(patsubst %.c,%.o,$$(filter %.c,$$^)))) \
	  -lc_nano $(3) -lgcc -o $$@
endef

define perf_isa
$(BUILD)/perf/$(1)/dhrystone.elf: $(DHRY_GEN)/dhrystone.h $(DHRY_GEN)/dhrystone.c $(DHRY_GEN)/dhrystone_main.c \
                                  $(PERF_DIR)/util.h $(PERF_RUNTIME)
ifdef PERF_CLANG
$(call clang_perf,$(1),$(DH_FLAGS))
else
	@mkdir -p $$(@D)
	$(CC) $(call PERF_CFLAGS,$(1)) $(DH_FLAGS) \
	  $(DHRY_GEN)/dhrystone.c $(DHRY_GEN)/dhrystone_main.c $(PERF_RUNTIME) -lc_nano -lgcc -o $$@
endif

$(BUILD)/perf/$(1)/coremark.elf: $(CM_SOURCES) $(PERF_DIR)/coremark/core_portme.c $(PERF_DIR)/coremark/core_portme.h $(PERF_RUNTIME)
ifdef PERF_CLANG
$(call clang_perf,$(1),$(CM_FLAGS) -DCOMPILER_VERSION='"Clang " __clang_version__' -DFLAGS_STR='"-O3 -march=$(1) $(PERF_TUNE)"')
else
	@mkdir -p $$(@D)
	$(CC) $(call PERF_CFLAGS,$(1)) $(CM_FLAGS) -DFLAGS_STR='"-O3 -march=$(1)"' \
	  $(CM_SOURCES) \
	  $(PERF_DIR)/coremark/core_portme.c $(PERF_RUNTIME) -lc_nano -lgcc -o $$@
endif
endef
$(foreach isa,rv32i rv32e rv32i_zmmul rv32e_zmmul,$(eval $(call perf_isa,$(isa))))

# Use the upstream Embench-IoT 1.0 inputs, scale factors and checks. Only
# benchmark() is inside the markers, excluding warmup and verification.
EMB := $(ROOT)/third_party/embench-iot
EMB_KERNELS := aha-mont64 crc32 cubic edn huffbench matmult-int minver nbody nettle-aes nettle-sha256 \
               nsichneu picojpeg qrduino sglib-combined slre st statemate ud wikisort
MUL_EMB_KERNELS := crc32 edn huffbench matmult-int picojpeg qrduino sglib-combined slre statemate wikisort
MUL_BASE ?= rv32e
MUL_ARCHS := $(MUL_BASE) $(MUL_BASE)_zmmul
MUL_KERNELS := controller filter-q31 dhrystone coremark $(MUL_EMB_KERNELS)
define fixed_point
$(BUILD)/perf/$(1)/controller.elf $(BUILD)/perf/$(1)/filter-q31.elf: $(PERF_DIR)/fixed.c $(PERF_DIR)/perf_io.h $(PERF_RUNTIME)
	@mkdir -p $$(@D)
	$(CC) $(call PERF_CFLAGS,$(1)) $$(if $$(filter filter-q31.elf,$$(@F)),-DFILTER_Q31) \
	  $$< $(PERF_RUNTIME) -lc_nano -lgcc -o $$@
endef
$(foreach isa,$(MUL_ARCHS),$(eval $(call fixed_point,$(isa))))

EMB_FLAGS := -std=gnu11 -I$(EMB)/support -DCPU_MHZ=1 -DWARMUP_HEAT=1
define embench_rule
$(BUILD)/perf/$(1)/$(2).elf: $(wildcard $(EMB)/src/$(2)/*.c) $(EMB)/support/main.c $(EMB)/support/beebsc.c \
                             $(PERF_DIR)/embench.c $(PERF_DIR)/perf_io.h $(PERF_RUNTIME)
	@mkdir -p $$(@D)
ifdef EMB_CLANG
$(call clang_perf,$(1),$(EMB_FLAGS),-lm)
else
	$(CC) $(call PERF_CFLAGS,$(1)) $(EMB_FLAGS) $$(filter %.S %.c,$$^) -lc_nano -lm -lgcc -o $$@
endif
endef
$(foreach isa,$(MUL_ARCHS),$(foreach kernel,$(EMB_KERNELS),$(eval $(call embench_rule,$(isa),$(kernel)))))

.PHONY: embench embench-list
embench: $(addprefix $(BUILD)/perf/$(MUL_BASE)_zmmul/,$(addsuffix .hex,$(EMB_KERNELS)))
embench-list:
	@echo $(EMB_KERNELS)

$(BUILD)/perf/%.hex: $(BUILD)/perf/%.elf
	$(OBJCOPY) -O binary $< $(@:.hex=.bin)
	python3 $(ROOT)/scripts/perf/bin2hex.py $(@:.hex=.bin) $@

perf: $(foreach isa,rv32i rv32e,$(BUILD)/perf/$(isa)/dhrystone.hex $(BUILD)/perf/$(isa)/coremark.hex)
mulbench: $(foreach isa,$(MUL_ARCHS),$(addprefix $(BUILD)/perf/$(isa)/,$(addsuffix .hex,$(MUL_KERNELS))))
mulbench-list:
	@echo $(MUL_KERNELS)

clean:
	rm -rf $(BUILD)

.PHONY: isa isa-list isa-e isa-p dhrystone soc perf mulbench mulbench-list clean
