# -----------------------------------------------------------------------------
# Benchmarks of WardRV (targets sim_*bench_*, tb_WardRV TEST_ENV = "BENCH") :
#   dhrystone/dhrystone<V>_fw.hex (.lst) : Dhrystone 2.1, 100 runs
#   coremark/coremark<V>_fw.hex   (.lst) : CoreMark, ITERATIONS iterations
# One program per instruction set, <V> :
#   (none) : RV32I + Zicsr          (default generics)
#   _zmmul : RV32I + Zmmul + Zicsr  (generic ZMMUL)
#   _m     : RV32IM + Zicsr         (generic M)
#   _c     : RV32IC + Zicsr         (generic C)
#   _mc    : RV32IMC + Zicsr        (generics M and C)
# The outputs are committed : the simulation does not need the toolchain
# -----------------------------------------------------------------------------
RISCV_PREFIX ?= riscv64-unknown-elf-
CC           = $(RISCV_PREFIX)gcc
OBJCOPY      = $(RISCV_PREFIX)objcopy
OBJDUMP      = $(RISCV_PREFIX)objdump

# Without M : the divisions (and the multiplications without Zmmul) call libgcc
ARCH         = -march=rv32i_zicsr       -mabi=ilp32
ARCH_zmmul   = -march=rv32i_zmmul_zicsr -mabi=ilp32
ARCH_m       = -march=rv32im_zicsr      -mabi=ilp32
ARCH_c       = -march=rv32ic_zicsr      -mabi=ilp32
ARCH_mc      = -march=rv32imc_zicsr     -mabi=ilp32
VARIANTS     = _zmmul _m _c _mc

OPT          = -O2
CFLAGS       = $(OPT)
CFLAGS      += -ffreestanding -fno-tree-loop-distribute-patterns  # no C library (memset loop kept)
LDFLAGS      = -nostdlib -T common/link.ld -Wl,--no-relax -Wl,--no-warn-rwx-segments
LIBS         = -lgcc

ITERATIONS  ?= 1

BUILD_DIR    = build
COMMON       = common/start.S common/bench.c

# Dhrystone of PicoRV32 : K&R C, main renamed (dhry_port.c checks the results)
DHRY_SRC     = dhrystone/dhry_1.c dhrystone/dhry_2.c
DHRY_FLAGS   = -std=gnu89 -DTIME -DRISCV -DUSE_MYSTDLIB -Dmain=dhry_main -w

# CoreMark : unmodified files and the port (coremark/port)
CM_SRC       = coremark/core_list_join.c coremark/core_main.c coremark/core_matrix.c \
               coremark/core_state.c coremark/core_util.c coremark/port/core_portme.c
CM_FLAGS     = -Icoremark -Icoremark/port -DPERFORMANCE_RUN=1 -DITERATIONS=$(ITERATIONS)

PROGS        = $(foreach v,_ $(VARIANTS),dhrystone/dhrystone$(v:_=) coremark/coremark$(v:_=))
all: $(addsuffix _fw.hex,$(PROGS)) $(addsuffix _fw.lst,$(PROGS))

# Programs of one variant : $(1) suffix, $(2) -march / -mabi
define PROGRAMS
$(BUILD_DIR)/dhrystone$(1).elf: $(COMMON) $(DHRY_SRC) dhrystone/dhry_port.c dhrystone/dhry.h common/link.ld | $(BUILD_DIR)
	$(CC) $(2) $(CFLAGS) -c dhrystone/dhry_1.c -o $(BUILD_DIR)/dhry_1$(1).o $(DHRY_FLAGS)
	$(CC) $(2) $(CFLAGS) -c dhrystone/dhry_2.c -o $(BUILD_DIR)/dhry_2$(1).o $(DHRY_FLAGS)
	$(CC) $(2) $(CFLAGS) $(LDFLAGS) -o $$@ $(COMMON) dhrystone/dhry_port.c $(BUILD_DIR)/dhry_1$(1).o $(BUILD_DIR)/dhry_2$(1).o $(LIBS)

$(BUILD_DIR)/coremark$(1).elf: $(COMMON) $(CM_SRC) coremark/coremark.h coremark/port/core_portme.h common/link.ld | $(BUILD_DIR)
	$(CC) $(2) $(CFLAGS) $(CM_FLAGS) -DFLAGS_STR='"$(2) $(OPT)"' $(LDFLAGS) -o $$@ $(COMMON) $(CM_SRC) $(LIBS)
endef

$(eval $(call PROGRAMS,,$(ARCH)))
$(foreach v,$(VARIANTS),$(eval $(call PROGRAMS,$(v),$(ARCH$(v)))))

$(BUILD_DIR)/%.bin: $(BUILD_DIR)/%.elf
	$(OBJCOPY) -O binary $< $@

# One 32-bit word per line (format read by tb_WardRV)
dhrystone/%_fw.hex: $(BUILD_DIR)/%.bin
	hexdump -v -e '1/4 "%08x\n"' $< > $@
coremark/%_fw.hex: $(BUILD_DIR)/%.bin
	hexdump -v -e '1/4 "%08x\n"' $< > $@

dhrystone/%_fw.lst: $(BUILD_DIR)/%.elf
	$(OBJDUMP) -d $< > $@
coremark/%_fw.lst: $(BUILD_DIR)/%.elf
	$(OBJDUMP) -d $< > $@

$(BUILD_DIR):
	mkdir -p $@

clean:
	rm -fr $(BUILD_DIR)

.PHONY: all clean
.SECONDARY:
