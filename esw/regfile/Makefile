# -----------------------------------------------------------------------------
# Firmware of the register file tests (sim_rv32i_regfile, sim_rv32e_regfile) :
# regfile.S -> regfile_rv32i.hex, regfile_rv32e.hex (and .lst)
# The outputs are committed : the simulation does not need the toolchain
# -----------------------------------------------------------------------------
RISCV_PREFIX ?= riscv64-unknown-elf-
CC           = $(RISCV_PREFIX)gcc
OBJCOPY      = $(RISCV_PREFIX)objcopy
OBJDUMP      = $(RISCV_PREFIX)objdump

BUILD_DIR    = build
BASES        = rv32i rv32e
HEXS         = $(BASES:%=regfile_%.hex)
LSTS         = $(BASES:%=regfile_%.lst)

ABI_rv32i    = ilp32
ABI_rv32e    = ilp32e

CFLAGS       = -nostdlib -nostartfiles   # No library, no startup file
CFLAGS      += -Wl,-Ttext=0x80000000     # Reset address of tb_WardRV

.SECONDARY:

all: $(HEXS) $(LSTS)

$(BUILD_DIR)/regfile_%.elf: regfile.S | $(BUILD_DIR)
	$(CC) -march=$*_zicsr -mabi=$(ABI_$*) $(CFLAGS) -o $@ $<

$(BUILD_DIR)/%.bin: $(BUILD_DIR)/%.elf
	$(OBJCOPY) -O binary $< $@

# One 32-bit word per line (format read by tb_WardRV)
%.hex: $(BUILD_DIR)/%.bin
	hexdump -v -e '1/4 "%08x\n"' $< > $@

%.lst: $(BUILD_DIR)/%.elf
	$(OBJDUMP) -d $< > $@

$(BUILD_DIR):
	mkdir -p $@

clean:
	rm -fr $(BUILD_DIR)
