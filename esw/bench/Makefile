# -----------------------------------------------------------------------------
# Benchmarks of WardRV (targets sim_bench_*, tb_WardRV TEST_ENV = "BENCH") :
#   dhrystone/dhrystone_fw.hex (.lst) : Dhrystone 2.1, 100 runs
#   coremark/coremark_fw.hex   (.lst) : CoreMark, ITERATIONS iterations
# The outputs are committed : the simulation does not need the toolchain
# -----------------------------------------------------------------------------
RISCV_PREFIX ?= riscv64-unknown-elf-
CC           = $(RISCV_PREFIX)gcc
OBJCOPY      = $(RISCV_PREFIX)objcopy
OBJDUMP      = $(RISCV_PREFIX)objdump

# RV32I + Zicsr without M : the multiplications and divisions call libgcc
ARCH         = -march=rv32i_zicsr -mabi=ilp32
OPT          = -O2
CFLAGS       = $(ARCH) $(OPT)
CFLAGS      += -ffreestanding -fno-tree-loop-distribute-patterns  # no C library (memset loop kept)
LDFLAGS      = $(ARCH) -nostdlib -T common/link.ld -Wl,--no-relax -Wl,--no-warn-rwx-segments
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
CM_FLAGS     = -Icoremark -Icoremark/port -DPERFORMANCE_RUN=1 -DITERATIONS=$(ITERATIONS) \
               -DFLAGS_STR='"$(ARCH) $(OPT)"'

all: dhrystone/dhrystone_fw.hex dhrystone/dhrystone_fw.lst coremark/coremark_fw.hex coremark/coremark_fw.lst

$(BUILD_DIR)/dhrystone.elf: $(COMMON) $(DHRY_SRC) dhrystone/dhry_port.c dhrystone/dhry.h common/link.ld | $(BUILD_DIR)
	$(CC) $(CFLAGS) -c dhrystone/dhry_1.c -o $(BUILD_DIR)/dhry_1.o $(DHRY_FLAGS)
	$(CC) $(CFLAGS) -c dhrystone/dhry_2.c -o $(BUILD_DIR)/dhry_2.o $(DHRY_FLAGS)
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@ $(COMMON) dhrystone/dhry_port.c $(BUILD_DIR)/dhry_1.o $(BUILD_DIR)/dhry_2.o $(LIBS)

$(BUILD_DIR)/coremark.elf: $(COMMON) $(CM_SRC) coremark/coremark.h coremark/port/core_portme.h common/link.ld | $(BUILD_DIR)
	$(CC) $(CFLAGS) $(CM_FLAGS) $(LDFLAGS) -o $@ $(COMMON) $(CM_SRC) $(LIBS)

$(BUILD_DIR)/%.bin: $(BUILD_DIR)/%.elf
	$(OBJCOPY) -O binary $< $@

# One 32-bit word per line (format read by tb_WardRV)
dhrystone/dhrystone_fw.hex: $(BUILD_DIR)/dhrystone.bin
	hexdump -v -e '1/4 "%08x\n"' $< > $@
coremark/coremark_fw.hex: $(BUILD_DIR)/coremark.bin
	hexdump -v -e '1/4 "%08x\n"' $< > $@

dhrystone/dhrystone_fw.lst: $(BUILD_DIR)/dhrystone.elf
	$(OBJDUMP) -d $< > $@
coremark/coremark_fw.lst: $(BUILD_DIR)/coremark.elf
	$(OBJDUMP) -d $< > $@

$(BUILD_DIR):
	mkdir -p $@

clean:
	rm -fr $(BUILD_DIR)

.PHONY: all clean
