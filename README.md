<!--
  README MODEL (common to every Asylum IP, keep the same headings)
  ----------------------------------------------------------------
  Regenerate from the sources, never from the previous README text alone:
    hdl/*.vhd (entities, generics, ports), <IP>.core (VLNV, targets, depends),
    mk/targets.txt, sim/, syn/, esw/.
  Sections, in this order (CPU variant: Instruction Set instead of Registers):
    badges / title + one-line pitch / Overview / Features / Block Diagram /
    Getting Started / Hardware Interfaces / Configuration / Resources /
    Theory of Operation / Instruction Set / Programmer's Guide /
    Design Verification / Dependencies and Related IPs / License
  Rules:
    - English, short and factual: every statement backed by the sources.
    - No VLNV line: the version badge shows it.
    - Badges: first line version, license; second line CI, lint, sim, syn;
      CPU: third line ISA extensions and debug, fourth line architecture
      test suites (groups of .github/badges.json).
    - Block diagram and FSM: pages Overview and FSM of doc/<NAME>.drawio, exported to
      doc/<NAME>-Overview.png and doc/<NAME>-FSM.png (make -C doc).
    - Tables: Configuration = Name|Type|Default|Description,
      Hardware Interfaces = Name|Direction|Type|Description, grouped by interface.
    - A section with nothing to say is one line, never removed.
-->
[![Version](https://img.shields.io/github/v/tag/deuskane/asylum-processor-WardRV?filter=asylum-processor-WardRV-*&label=version&color=blue)](https://github.com/deuskane/asylum-processor-WardRV/tags)
[![License](https://img.shields.io/github/license/deuskane/asylum-processor-WardRV)](LICENSE)

[![CI](https://github.com/deuskane/asylum-processor-WardRV/actions/workflows/ci.yml/badge.svg)](https://github.com/deuskane/asylum-processor-WardRV/actions/workflows/ci.yml)
[![lint](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Flint.json)](https://github.com/deuskane/asylum-processor-WardRV/actions/workflows/ci.yml)
[![sim](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fsim.json)](https://github.com/deuskane/asylum-processor-WardRV/actions/workflows/ci.yml)
[![syn](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fsyn.json)](https://github.com/deuskane/asylum-processor-WardRV/actions/workflows/ci.yml)

[![RISC-V](https://img.shields.io/badge/RISC--V-RV32I%20%7C%20RV32E-blue)](#instruction-set)
[![Zicsr](https://img.shields.io/badge/extension-Zicsr-blue)](#instruction-set)
[![Zmmul](https://img.shields.io/badge/extension-Zmmul-blue)](#instruction-set)
[![M](https://img.shields.io/badge/extension-M-blue)](#instruction-set)
[![C](https://img.shields.io/badge/extension-C-blue)](#instruction-set)
[![Privileged](https://img.shields.io/badge/privileged-machine%20mode-blue)](#traps-and-csrs)
[![Debug](https://img.shields.io/badge/debug-1.0%20(Sdext%2C%20Sdtrig)-blue)](#debug-unit)

[![ACT3 RV32I](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_rv32i.json)](#architecture-tests)
[![ACT3 RV32E](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_rv32e.json)](#architecture-tests)
[![ACT3 Zmmul](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_zmmul.json)](#architecture-tests)
[![ACT3 M](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_m.json)](#architecture-tests)
[![ACT3 C](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_c.json)](#architecture-tests)
[![ACT4 RV32I](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_rv32i.json)](#architecture-tests)
[![ACT4 RV32E](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_rv32e.json)](#architecture-tests)
[![ACT4 Zicsr](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_zicsr.json)](#architecture-tests)
[![ACT4 Zmmul](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_zmmul.json)](#architecture-tests)
[![ACT4 M](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_m.json)](#architecture-tests)
[![ACT4 C](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_c.json)](#architecture-tests)

# WardRV

**A small, readable 32-bit RISC-V processor in VHDL: RV32I or RV32E + Zicsr in machine mode, optional extensions Zmmul, M and C, one multi-cycle FSM around a single shared ALU, an optional RISC-V Debug 1.0 unit for GDB + OpenOCD, verified with the RISC-V architecture tests.**

Part of the [Asylum project](https://github.com/deuskane/asylum-project), a collection of small IP cores, written to be read and learned from.

## Table of Contents

1. [Overview](#overview)
2. [Features](#features)
3. [Block Diagram](#block-diagram)
4. [Getting Started](#getting-started)
5. [Hardware Interfaces](#hardware-interfaces)
6. [Configuration](#configuration)
7. [Resources](#resources)
8. [Theory of Operation](#theory-of-operation)
9. [Instruction Set](#instruction-set)
10. [Programmer's Guide](#programmers-guide)
11. [Design Verification](#design-verification)
12. [Dependencies and Related IPs](#dependencies-and-related-ips)
13. [License](#license)

## Overview

WardRV is a RISC-V processor written for teaching and for the Asylum SoC ([PicoSoC](https://github.com/deuskane/asylum-soc-picosoc)). Its core, `WardRV_fsm`, executes one instruction at a time: a finite state machine walks each instruction through FETCH_DECODE, EXECUTE, (BRANCH or MEMORY), WRITEBACK, and reuses one ALU (pc + 4, the operation, the address, the comparison then the target of a branch). Each state computes from registers: the decoded instruction, the operands and the result are kept from one state to the next, which keeps the paths short. Nothing is pipelined, so every signal of the datapath can be followed cycle by cycle.

- `sbi_WardRV_fsm` is the top level used in a SoC: an instruction port for a ROM and the 8-bit SBI bus (the simple bus of Asylum) for the data, through the `dmem2sbi` bridge. It has the same ports as the other Asylum CPU, so PicoSoC can select one or the other.
- `WardRV_debug` (optional) is a RISC-V debug unit (Debug Specification 1.0, JTAG transport): with it, GDB + OpenOCD can halt, step, read and write the registers and the memory, and set hardware breakpoints and watchpoints.

## Features

- RV32I base instructions: LUI, AUIPC, JAL, JALR, BEQ / BNE / BLT / BGE / BLTU / BGEU, LB / LH / LW / LBU / LHU, SB / SH / SW, the arithmetic, logic, shift and compare instructions with a register or an immediate
- Optional RV32E base (generic `RV32E`): the same instructions with 16 registers instead of 32, one third less area in an ASIC (see [Resources](#resources))
- Optional Zicsr (generic `ZICSR`, on by default): without it, no CSR, no trap and no debug unit, the CSR instructions, MRET and ECALL are NOPs and no instruction traps (illegal or misaligned ones included); 241 flip-flops instead of 361
- Optional multiplication and division (generics `ZMMUL`, `M`): Zmmul (MUL, MULH, MULHSU, MULHU) or the M extension (and DIV, DIVU, REM, REMU) by a multi-cycle unit without adder: it drives the ALU, one bit per ALU operation, 33 to 36 operations of `S_EXECUTE` per instruction
- Optional compressed instructions (generic `C`): the C extension of RV32 without floating point (Zca), expanded to their 32-bit instruction by the fetch unit, which keeps the upper half of the last word read (no read for a compressed instruction that follows one in the low half, one more read for a 32-bit instruction across two words); about 20 % less code for CoreMark
- Configurable ALU width (generic `ALU_WIDTH`): 8 or 32 bits computed per cycle, a smaller ALU for more cycles per instruction (32: one cycle); with 8 bits, the data accesses are made byte by byte and `sbi_WardRV_fsm` needs no bridge to the SBI bus
- Configurable shifter (generic `SHIFT_STEP`): at most 1, 2, 4, 8, 16 or 32 bits per pass of the ALU, a smaller shifter for slower shifts (32: one pass)
- Zicsr: CSRRW / CSRRS / CSRRC and their immediate forms; MRET
- Machine mode: `mstatus`, `mie`, `mip`, `mtvec` (direct mode), `mscratch`, `mepc`, `mcause`, `mtval`, `mhartid`; machine external interrupt (`interrupt_i`) and machine timer interrupt (`timer_interrupt_i`, from a timer outside the core); exceptions: illegal instruction (an encoding outside RV32I / Zicsr, a CSR that does not exist, the write of a read-only CSR), misaligned load / store / jump target (no jump target is misaligned with `C`), environment call (ECALL)
- Multi-cycle FSM with one shared ALU, which every state uses from registers (decoded instruction, operands, result)
- Register file with two read ports (`ram_2r1w`: `rs1` and `rs2` read when the instruction arrives) or one (generic `RF_READ_PORTS`, `ram_1r1w`: `rs2` read in a cycle of its own, a smaller register file in an ASIC), `x0` read as 0
- Byte, half-word and word loads and stores with sign / zero extension
- Configurable reset address and width / alignment of the instruction address
- Optional debug unit, every option a generic and off by default (the core is then unchanged): JTAG TAP and DTM, Debug Module (halt, resume, single step, abstract register access, program buffer, System Bus Access), triggers (hardware breakpoints / watchpoints, optionally address ranges), breakpoint exception, halt on reset
- Simulation only: execution trace (`exec_fsm.log`) and instruction statistics
- Verified with the RISC-V architecture tests (ACT3 with signature comparison: 39 tests RV32I, 37 tests RV32E, 8 tests M, 28 tests C; self-checking ACT4: 45 tests RV32I and Zicsr, 39 tests RV32E, 12 tests M and Zmmul, 32 tests C), a C test, a test of the fetch of the compressed instructions, interrupt (external, timer), exception and environment call tests, Dhrystone and CoreMark, unit and system tests of the debug unit and an OpenOCD + GDB co-simulation

## Block Diagram

![Datapath of sbi_WardRV_fsm](doc/WardRV-Overview.png)

The FSM of the core (see [FSM](#fsm)):

![FSM of WardRV_fsm](doc/WardRV-FSM.png)

## Getting Started

The cores of the Asylum IPs are published in the FuseSoC library [asylum-cores](https://github.com/deuskane/asylum-cores) (with the UVVM core used by the testbenches):

```bash
pip install fusesoc
fusesoc library add https://github.com/deuskane/asylum-cores
fusesoc run --target sim_basic asylum:processor:WardRV                  # C test program, needs GHDL
fusesoc run --target sim_compliance_act4_i_add_00 asylum:processor:WardRV
```

To use the processor in your design, add `asylum:processor:WardRV` to the `depend` list of your core and instantiate `sbi_WardRV_fsm` (library `asylum`), here with a ROM of 1024 words:

```vhdl
library asylum;
use     asylum.sbi_pkg.all;

  ins_cpu : entity asylum.sbi_WardRV_fsm
    generic map
    ( HARTID           => x"00000000"
     ,RESET_ADDR       => x"00000000"
     ,IADDR_WIDTH      => 10                -- 1024 instructions
     ,IADDR_ALIGN_BITS => 2                 -- word address
    )
    port map
    ( clk_i           => clk
     ,cke_i           => '1'
     ,arstn_i         => arst_b
     ,ics_o           => inst_cs
     ,iaddr_o         => inst_addr          -- (9 downto 0)
     ,idata_i         => inst_data          -- (31 downto 0), one cycle after ics_o
     ,sbi_ini_o       => sbi_ini            -- data bus, 8-bit
     ,sbi_tgt_i       => sbi_tgt
     ,interrupt_i     => it
     ,interrupt_ack_o => open
    );
```

The program comes from a ROM generated by the `rvcc_gen` generator of [asylum-utils-generators](https://github.com/deuskane/asylum-utils-generators): it compiles a C or assembly file with the RISC-V GCC toolchain (`RISCV_PREFIX`, default `riscv64-unknown-elf-`, `-march=rv32i_zicsr -mabi=ilp32`) and writes a ROM entity (default `WardRV_ROM`). In the core of your SoC:

```yaml
generate:
  gen_rom_user:
    generator : rvcc_gen
    parameters:
      file         : esw/main.c
      type         : c
      entity       : ROM_user
      logical_name : asylum
```

[PicoSoC](https://github.com/deuskane/asylum-soc-picosoc) is a complete example (`cpu_wrapper`, `CPU_MODEL = "WardRV_fsm"`, `IADDR_ALIGN_BITS = 2`, `rvcc_gen` ROMs). Without FuseSoC, [esw/testcase/Makefile](esw/testcase/Makefile) shows the same flow by hand (`start.S`, `main.c`, `link.ld` -> `.elf` -> `.hex`).

To add the debug unit, instantiate `WardRV_debug` next to the core: [syn/WardRV_wrapper.vhd](syn/WardRV_wrapper.vhd) connects it as in a SoC (see [Debug unit on a board](#debug-unit-on-a-board)).

## Hardware Interfaces

`sbi_WardRV_fsm` ([hdl/fsm/sbi_WardRV_fsm.vhd](hdl/fsm/sbi_WardRV_fsm.vhd)):

### Clock and Reset

| Name | Direction | Type | Description |
|------|-----------|------|-------------|
| `clk_i` | in | std_logic | Clock |
| `cke_i` | in | std_logic | Clock enable, only used to qualify the instruction ready (`ready = cke_i and ics_r`, then no new request in this cycle) |
| `arstn_i` | in | std_logic | Asynchronous reset, active low |

### Instruction

| Name | Direction | Type | Description |
|------|-----------|------|-------------|
| `ics_o` | out | std_logic | Instruction fetch request, held until the instruction is ready (one read per instruction: not set in the cycle the answer is accepted); it goes out in the cycle that writes the pc, `iaddr_o` is then the new pc. With `C`, the reads are aligned on words: none for an instruction in the buffer of the fetch unit, two for a 32-bit instruction across two words (the second one in the cycle after the first answer) |
| `iaddr_o` | out | std_logic_vector(IADDR_WIDTH-1 downto 0) | Instruction address, `pc(IADDR_WIDTH-1+IADDR_ALIGN_BITS downto IADDR_ALIGN_BITS)` |
| `idata_i` | in | std_logic_vector(31 downto 0) | Instruction, sampled one cycle after `ics_o`: a synchronous memory (ROM, block RAM) is required, the core reads `rs1` and `rs2` from `idata_i` (an asynchronous memory would close a combinational loop) |

### Bus (SBI)

| Name | Direction | Type | Description |
|------|-----------|------|-------------|
| `sbi_ini_o` | out | sbi_ini_t | SBI request of `dmem2sbi`: one byte access per enabled byte (`cs`, `re`, `we`, `addr` = word address & byte index, 8-bit `wdata`) |
| `sbi_tgt_i` | in | sbi_tgt_t | SBI response (`ready`, 8-bit `rdata`) |

### Interrupt

| Name | Direction | Type | Description |
|------|-----------|------|-------------|
| `interrupt_i` | in | std_logic | Machine external interrupt request (`mip.MEIP`), a level |
| `interrupt_ack_o` | out | std_logic | Not implemented, tied to `'0'` |
| `timer_interrupt_i` | in | std_logic | Machine timer interrupt request (`mip.MTIP`), a level, `'0'` by default: the timer (`mtime >= mtimecmp`, cleared by a write of `mtimecmp`) is a peripheral of the SoC |

### Debug (`DEBUG_ENABLE`)

| Name | Direction | Type | Description |
|------|-----------|------|-------------|
| `dbg_hart_req_i` | in | dbg_hart_req_t | Halt requests of `WardRV_debug` (`haltreq`, `resethaltreq`), default `DBG_HART_REQ_NULL` |
| `dbg_mem_ini_o` | out | dmem_ini_t | Accesses of the core to the debug memory (debug mode only) |
| `dbg_mem_tgt_i` | in | dmem_tgt_t | Debug memory response, default `DMEM_TGT_NULL` |

### WardRV_debug

`WardRV_debug` ([hdl/debug/WardRV_debug.vhd](hdl/debug/WardRV_debug.vhd)), the debug unit:

| Name | Direction | Type | Description |
|------|-----------|------|-------------|
| `jtag_ini_i` | in | jtag_ini_t | TCK, TMS, TDI, TRST* (TCK domain); record of `jtag_pkg` ([asylum-debug-jtag](https://github.com/deuskane/asylum-debug-jtag)) |
| `jtag_tgt_o` | out | jtag_tgt_t | TDO, `tdo_en` (TDO driven only in Shift-IR / Shift-DR); record of `jtag_pkg` |
| `clk_i` | in | std_logic | Clock of the core |
| `arst_b_i` | in | std_logic | Power-on reset of the debug unit (never `ndmreset_o`) |
| `hart_rst_b_i` | in | std_logic | Reset of the core (`dmstatus.havereset`, `unavail`) |
| `dbg_hart_req_o` | out | dbg_hart_req_t | To the core: `haltreq`, `resethaltreq` |
| `dbg_mem_ini_i` / `dbg_mem_tgt_o` | in / out | dmem_ini_t / dmem_tgt_t | Debug memory, from / to the core |
| `ndmreset_o` | out | std_logic | Reset request of the system (core and peripherals, not the debug unit) |
| `sba_dmem_ini_o` / `sba_dmem_tgt_i` | out / in | dmem_ini_t / dmem_tgt_t | System Bus Access, 32-bit requests with byte enables (`dmem2sbi` converts them for an SBI bus) |

## Configuration

`sbi_WardRV_fsm`:

| Name | Type | Default | Description |
|------|------|---------|-------------|
| `HARTID` | std_logic_vector(31 downto 0) | `(others => '0')` | Value of `mhartid` |
| `RESET_ADDR` | std_logic_vector(31 downto 0) | `(others => '0')` | pc after reset |
| `RV32E` | boolean | `false` | RV32E base: 16 registers (`x0` to `x15`) instead of 32; the program must be compiled for it (`-march=rv32e_zicsr -mabi=ilp32e`) |
| `ZICSR` | boolean | `true` | Zicsr: the machine CSRs and the interrupt. `false`: no CSR, `interrupt_i` and `timer_interrupt_i` are ignored, the CSR instructions, MRET and ECALL are NOPs; needed by `DEBUG_ENABLE` and `EBREAK_EXCEPTION` (assertion) |
| `ZMMUL` | boolean | `false` | Zmmul: MUL, MULH, MULHSU, MULHU (multi-cycle, 33 or 34 ALU operations in `S_EXECUTE`); `false`: illegal instructions. The program may be compiled with `-march=rv32i_zmmul_zicsr` |
| `M` | boolean | `false` | M extension: the multiplications of Zmmul and DIV, DIVU, REM, REMU (multi-cycle, 33 to 36 ALU operations), `misa.M` = 1; `false`: the divisions are illegal instructions (the multiplications too without `ZMMUL`). The program may be compiled with `-march=rv32im_zicsr` |
| `C` | boolean | `false` | C extension (Zca: the compressed instructions of RV32 without F / D, 16 bits), expanded by `WardRV_fsm_fetch` (see [Fetch of the compressed instructions](#fetch-of-the-compressed-instructions)); IALIGN = 16 (no misaligned jump target), `misa.C` = 1, `mepc(1)` and `dpc(1)` writable; `false`: the compressed instructions are illegal. The program may be compiled with `-march=rv32ic_zicsr` (`rv32imc_zicsr` with `M`) |
| `ALU_WIDTH` | positive | `32` | Bits computed by the ALU per cycle: 8 or 32 (assertion). With 8, an operation of the ALU lasts one cycle per byte of the operands (`S_EXECUTE`, `S_BRANCH`, and `S_PC_SEQ` for pc + 4), and the data accesses are made byte by byte (see [FSM](#fsm)) |
| `SHIFT_STEP` | positive | `32` | Largest shift of a pass: 1, 2, 4, 8, 16 or 32 (assertion), limited to `ALU_WIDTH`. A shift of `n` bits makes `P = max(1, ceil(n / STEP))` passes of the ALU, `STEP = min(SHIFT_STEP, ALU_WIDTH)` (`S_EXECUTE` lasts `P` times longer); the shifter of the ALU has `log2(SHIFT_STEP) + 1` stages (5 for 16 and 32: 16 saves nothing with a 32-bit ALU; 1: one multiplexer per bit) |
| `RF_READ_PORTS` | positive | `2` | Read ports of the register file: 2 or 1. With 2, `rs1` and `rs2` are read when the instruction arrives. With 1, `rs2` is read in a cycle of its own (`S_RS2`: one cycle more for the instructions that read `rs2`; with `ALU_WIDTH = 8`, in `S_PC_SEQ`, no cycle more): one read multiplexer less (see [Resources](#resources)) |
| `IADDR_WIDTH` | natural | `32` | Width of `iaddr_o` |
| `IADDR_ALIGN_BITS` | natural | `0` | pc LSBs dropped on `iaddr_o` (2 = word address); `IADDR_WIDTH + IADDR_ALIGN_BITS <= 32` |
| `DEBUG_ENABLE` | boolean | `false` | Debug mode and debug memory port, for `WardRV_debug` |
| `NB_TRIGGERS` | natural | `0` | Number of triggers (hardware breakpoints / watchpoints), needs `DEBUG_ENABLE` |
| `EBREAK_EXCEPTION` | boolean | `false` | `ebreak` (without `dcsr.ebreakm`) raises a breakpoint exception (`mcause = 3`) instead of being a NOP |
| `RESETHALTREQ_ENABLE` | boolean | `false` | Halt before the first instruction after reset on request of the debug unit |
| `TRIGGER_RANGE_ENABLE` | boolean | `false` | Triggers: match `>=` / `<` and `chain` (address ranges), needs `NB_TRIGGERS` |

`WardRV_fsm` also has `VERBOSE` (boolean, default `true`): simulation trace in `exec_fsm.log`, and the output `debug_o` (record `wardrv_debug_t` of `WardRV_pkg`, information for a testbench): `instret` is `'1'` in the last cycle of each instruction retired (out of the debug mode; an instruction abandoned by an exception does not retire), with its instruction `inst` (expanded) and `compressed`; `sbi_WardRV_fsm` forwards neither (no logic for `debug_o`).

`WardRV_debug`:

| Name | Type | Default | Description |
|------|------|---------|-------------|
| `IDCODE_VALUE` | std_logic_vector(31 downto 0) | `x"10000001"` | JTAG IDCODE (bit 0 = 1, manufacturer 0x7F forbidden: assertion) |
| `TRST_ENABLE` | boolean | `true` | Use TRST* |
| `DTM_IDLE_CYCLES` | natural | `5` | `dtmcs.idle`: Run-Test/Idle cycles advised to the debugger between two DMI scans |
| `RV32E` | boolean | `false` | Same value as the core: an abstract command on `x16` to `x31` fails (`cmderr` 3) |
| `PROGBUF_SIZE` | natural | `2` | Program buffer words (0 to 16; 0: register access only, `postexec` not supported); the word after the program buffer is always an `ebreak` (`impebreak`) |
| `DATA_COUNT` | positive | `2` | Data registers (1 to 12) |
| `SBA_ENABLE` | boolean | `false` | System Bus Access (memory access without the core, also while it runs) |
| `RESETHALTREQ_ENABLE` | boolean | `false` | `setresethaltreq` / `clrresethaltreq` (with the same generic in the core) |
| `AARPOSTINCREMENT_ENABLE` | boolean | `false` | `aarpostincrement` of the Access Register command (otherwise `cmderr` 2) |

## Resources

Figures of the `syn_*` targets (`make nonreg_syn`, see [Targets](#targets)): [syn/WardRV_wrapper.vhd](syn/WardRV_wrapper.vhd) (`sbi_WardRV_fsm` with flat ports, word address of the 32-bit space, and `WardRV_debug` with `DEBUG_ENABLE`) with the generics of each configuration, synthesized by Yosys and its GHDL plugin (`yosys_synth` 2.1.0 of asylum-utils-generators); the reports are in the build directory of each target. Two technologies, each with two objectives, `speed` (the fastest netlist) and `area` (the smallest): one table per technology, each cell gives the figure of the speed objective, then the one of the area objective below it. The area and the maximum frequency of an objective come from the same netlist: the wrapper between registers (one on each port, clock `clk_i`), its cells alone.

**SkyWater sky130, version 1.8.15**¹

| Rule | Description | Objective | Area (µm²) | kGE | Fmax (MHz) |
|---|---|---|---|---|---|
| `syn_default` | Default generics (core, no debug unit) | speed<br>area | 72348<br>70433 | 19.27<br>18.76 | 169.5<br>116.1 |
| `syn_zmmul` | `ZMMUL = true` (multi-cycle multiplier on the ALU) | speed<br>area | 75049<br>72779 | 19.99<br>19.39 | 165.4<br>137.7 |
| `syn_m` | `M = true` (multi-cycle multiplier and divider on the ALU) | speed<br>area | 76575<br>74285 | 20.40<br>19.79 | 162.0<br>134.7 |
| `syn_c` | `C = true` (compressed instructions, halfword buffer in the fetch unit) | speed<br>area | 75557<br>72681 | 20.13<br>19.36 | 174.5<br>114.5 |
| `syn_rf1` | `RF_READ_PORTS = 1` (register file with one read port) | speed<br>area | 65449<br>64088 | 17.44<br>17.07 | 177.2<br>140.4 |
| `syn_alu8` | `ALU_WIDTH = 8` | speed<br>area | 69311<br>66872 | 18.46<br>17.82 | 235.4<br>180.9 |
| `syn_alu8_zmmul` | `ALU_WIDTH = 8`, `ZMMUL = true` | speed<br>area | 72204<br>69946 | 19.24<br>18.63 | 228.9<br>173.5 |
| `syn_alu8_m` | `ALU_WIDTH = 8`, `M = true` | speed<br>area | 73544<br>71321 | 19.59<br>19.00 | 244.3<br>192.2 |
| `syn_alu8_c` | `ALU_WIDTH = 8`, `C = true` | speed<br>area | 72961<br>68904 | 19.44<br>18.36 | 229.7<br>166.9 |
| `syn_rv32e` | `RV32E = true` | speed<br>area | 48687<br>45995 | 12.97<br>12.25 | 172.8<br>115.9 |
| `syn_nozicsr` | `ZICSR = false` | speed<br>area | 65300<br>64010 | 17.40<br>17.05 | 167.6<br>130.5 |
| `syn_rv32e_nozicsr` | `RV32E = true`, `ZICSR = false` | speed<br>area | 42019<br>40660 | 11.19<br>10.83 | 167.8<br>113.7 |
| `syn_rv32e_nozicsr_shift1` | `RV32E = true`, `ZICSR = false`, `SHIFT_STEP = 1` | speed<br>area | 40996<br>39703 | 10.92<br>10.58 | 173.9<br>135.2 |
| `syn_rv32e_nozicsr_alu8` | `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8` (data accesses byte by byte, no `dmem2sbi`) | speed<br>area | 39005<br>37734 | 10.39<br>10.05 | 254.3<br>197.8 |
| `syn_rv32e_nozicsr_alu8_rf1` | `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8`, `RF_READ_PORTS = 1` (the smallest core in sky130) | speed<br>area | 35446<br>34467 | 9.44<br>9.18 | 237.2<br>183.1 |
| `syn_debug` | `DEBUG_ENABLE = true` (debug unit: program buffer 2, 2 data, no trigger, no SBA) | speed<br>area | 102657<br>97485 | 27.35<br>25.97 | 155.4<br>113.5 |
| `syn_debug_max` | `DEBUG_ENABLE = true`, `NB_TRIGGERS = 8`, `PROGBUF_SIZE = 16`, `DATA_COUNT = 12`, `SBA_ENABLE`, `EBREAK_EXCEPTION`, `RESETHALTREQ_ENABLE`, `AARPOSTINCREMENT_ENABLE` = `true` | speed<br>area | 184738<br>174776 | 49.22<br>46.56 | 161.7<br>103.2 |

**Lattice ECP5, version 1.8.15**²

| Rule | Description | Objective | LUT4 | FF | CCU2C | LUTRAM | MUX | BRAM | DSP | Fmax (MHz) |
|---|---|---|---|---|---|---|---|---|---|---|
| `syn_default` | Default generics (core, no debug unit) | speed<br>area | 2184<br>1705 | 361<br>361 | 17<br>17 | 32<br>32 | 680<br>169 | 0<br>0 | 0<br>0 | 100.5<br>86.8 |
| `syn_zmmul` | `ZMMUL = true` (multi-cycle multiplier on the ALU) | speed<br>area | 2400<br>1865 | 408<br>408 | 20<br>20 | 32<br>32 | 734<br>170 | 0<br>0 | 0<br>0 | 99.3<br>84.2 |
| `syn_m` | `M = true` (multi-cycle multiplier and divider on the ALU) | speed<br>area | 2653<br>1980 | 415<br>415 | 20<br>20 | 32<br>32 | 888<br>206 | 0<br>0 | 0<br>0 | 90.7<br>84.9 |
| `syn_c` | `C = true` (compressed instructions, halfword buffer in the fetch unit) | speed<br>area | 2779<br>2069 | 380<br>380 | 17<br>17 | 32<br>32 | 900<br>220 | 0<br>0 | 0<br>0 | 77.4<br>55.6 |
| `syn_rf1` | `RF_READ_PORTS = 1` (register file with one read port) | speed<br>area | 2222<br>1684 | 368<br>368 | 17<br>17 | 16<br>16 | 697<br>162 | 0<br>0 | 0<br>0 | 100.1<br>88.1 |
| `syn_alu8` | `ALU_WIDTH = 8` | speed<br>area | 1804<br>1435 | 364<br>364 | 10<br>10 | 32<br>32 | 505<br>138 | 0<br>0 | 0<br>0 | 78.2<br>60.4 |
| `syn_alu8_zmmul` | `ALU_WIDTH = 8`, `ZMMUL = true` | speed<br>area | 1954<br>1602 | 413<br>413 | 13<br>13 | 32<br>32 | 501<br>155 | 0<br>0 | 0<br>0 | 75.0<br>63.2 |
| `syn_alu8_m` | `ALU_WIDTH = 8`, `M = true` | speed<br>area | 2187<br>1686 | 420<br>420 | 13<br>13 | 32<br>32 | 635<br>175 | 0<br>0 | 0<br>0 | 72.8<br>62.8 |
| `syn_alu8_c` | `ALU_WIDTH = 8`, `C = true` | speed<br>area | 2483<br>1796 | 383<br>383 | 25<br>25 | 32<br>32 | 875<br>179 | 0<br>0 | 0<br>0 | 72.0<br>54.4 |
| `syn_rv32e` | `RV32E = true` | speed<br>area | 2185<br>1636 | 360<br>360 | 17<br>17 | 16<br>16 | 721<br>128 | 0<br>0 | 0<br>0 | 97.9<br>91.4 |
| `syn_nozicsr` | `ZICSR = false` | speed<br>area | 1756<br>1308 | 241<br>241 | 17<br>17 | 32<br>32 | 605<br>133 | 0<br>0 | 0<br>0 | 100.9<br>89.0 |
| `syn_rv32e_nozicsr` | `RV32E = true`, `ZICSR = false` | speed<br>area | 1726<br>1276 | 240<br>240 | 17<br>17 | 16<br>16 | 604<br>132 | 0<br>0 | 0<br>0 | 101.4<br>91.8 |
| `syn_rv32e_nozicsr_shift1` | `RV32E = true`, `ZICSR = false`, `SHIFT_STEP = 1` | speed<br>area | 1454<br>1114 | 246<br>246 | 20<br>20 | 16<br>16 | 449<br>97 | 0<br>0 | 0<br>0 | 116.0<br>98.7 |
| `syn_rv32e_nozicsr_alu8` | `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8` (data accesses byte by byte, no `dmem2sbi`) | speed<br>area | 1395<br>1005 | 243<br>243 | 10<br>10 | 16<br>16 | 480<br>99 | 0<br>0 | 0<br>0 | 75.7<br>59.9 |
| `syn_rv32e_nozicsr_alu8_rf1` | `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8`, `RF_READ_PORTS = 1` (the smallest core in sky130) | speed<br>area | 1424<br>1017 | 249<br>249 | 10<br>10 | 8<br>8 | 509<br>103 | 0<br>0 | 0<br>0 | 74.0<br>58.4 |
| `syn_debug` | `DEBUG_ENABLE = true` (debug unit: program buffer 2, 2 data, no trigger, no SBA) | speed<br>area | 4515<br>3249 | 863<br>863 | 62<br>62 | 32<br>32 | 1645<br>302 | 0<br>0 | 0<br>0 | 82.4<br>64.5 |
| `syn_debug_max` | `DEBUG_ENABLE = true`, `NB_TRIGGERS = 8`, `PROGBUF_SIZE = 16`, `DATA_COUNT = 12`, `SBA_ENABLE`, `EBREAK_EXCEPTION`, `RESETHALTREQ_ENABLE`, `AARPOSTINCREMENT_ENABLE` = `true` | speed<br>area | 8161<br>7843 | 2095<br>2095 | 359<br>359 | 32<br>32 | 975<br>579 | 0<br>0 | 0<br>0 | 50.6<br>38.5 |

¹ SkyWater sky130 `sky130_fd_sc_hd`, typical corner (tt, 25 °C, 1.80 V), Yosys 0.33 `synth` + `dfflibmap` + `abc -liberty`, best of 4 ABC scripts: `area`, the smallest area (fanout limited to 20 by buffers, gates downsized); `speed`, the highest frequency (buffers, gates sized for the delay). kGE: thousands of NAND2 gate equivalents (`sky130_fd_sc_hd__nand2_1` = 3.7536 µm²). Fmax: OpenSTA before placement (ideal clock, wire load model of the liberty, no clock tree): a figure to compare configurations and versions, not a sign-off. The register file becomes flip-flops (no SRAM macro).

² Lattice ECP5 `LFE5U-85F`, speed grade 6, Yosys 0.33 `synth_ecp5` (`area`: area-oriented LUT mapping, `if -a`; `speed`: the default delay-oriented mapping), Fmax after place and route by `nextpnr-ecp5` 0.6 out of context (no I/O), best of 4 seeds. `LUTRAM`: `TRELLIS_DPR16X4` (16 words of 4 bits: the register file), `CCU2C`: carry chain of 2 bits, `MUX`: `PFUMX` + `L6MUX21` (LUTs of 5 to 7 inputs).

What each generic costs, from the rows of these tables (the sky130 areas with the area objective, the ECP5 cells and every maximum frequency with the speed objective):

- The register file is the largest part of the core: 1024 flip-flops, their write multiplexers and two read multiplexers in sky130 (about 60 % of `syn_default`), 32 `TRELLIS_DPR16X4` on ECP5 (16 per read port). `RV32E` halves it: 35 % less area in sky130. `RF_READ_PORTS = 1` removes one read multiplexer: 9 % less area in sky130, 16 `TRELLIS_DPR16X4` less on ECP5, for 11 % more cycles (see [Performance](#performance)).
- `ZICSR = false`: 120 flip-flops less (the CSRs, the exceptions and the interrupts), 9 % less area in sky130.
- `ZMMUL`: 47 flip-flops (`acc_r`, the step counter, the phase and the signs) and 3 % of area in sky130; `M`: 54 flip-flops and 5.5 %. No adder: the multiplier and the divider use the ALU.
- `C`: 19 flip-flops (`half_r`, `second_r`, the flags) and 3 % of area in sky130; the expansion of the compressed instructions comes in front of the decoder and of the register file read: 77 MHz instead of 100 MHz on ECP5.
- `ALU_WIDTH = 8`: 5 % less area in sky130, 17 % less LUT4 on ECP5 (a narrower ALU, but the slices need multiplexers, a counter, the carry and the shifted bits), for 3.2 to 3.4 times the cycles; the data accesses byte by byte remove `dmem2sbi` and the alignment of the data. The maximum frequency goes up in sky130 (235 MHz instead of 170) and down on ECP5 (78 MHz instead of 100).
- `SHIFT_STEP = 1` (one multiplexer per bit instead of a shifter of 5 stages): 16 % less LUT4 on ECP5, where the maximum frequency reaches 116 MHz, and 2 % less area in sky130, for 6 flip-flops (the bits left to shift) and one cycle per bit shifted.
- The smallest core in sky130 (`syn_rv32e_nozicsr_alu8_rf1`) is 9.2 kGE; on ECP5, about 1000 LUT4 with the area objective.
- The debug unit (`syn_debug`): 502 flip-flops and 38 % of area in sky130; the maximum frequency goes from 100 to 82 MHz on ECP5.

Every state computes from registers (the decoded instruction, `rs2_r`, `pc_seq_next_r`), a branch computes its target in a state of its own (`S_BRANCH`) and a CSR is read in `S_CSR`. Before these registers (the decoder, a register file with one read port and the ALU in the cycle of `S_EXECUTE`), the same flow gave 107 MHz in sky130 and 40 MHz on ECP5 for `syn_default` (speed objective), with 101 flip-flops less, 15 % less area in sky130 and 8 % fewer cycles on CoreMark.

Two netlists of the same logic do not give the same figures: ABC moves the sky130 area by up to about 2.5 % and the sky130 maximum frequency by about 4 % when unrelated parts of the RTL change, and the mean of 8 seeds of `nextpnr-ecp5` moves by up to 2.5 MHz. Smaller differences between two versions mean nothing: compare the flip-flops, a synthesis that keeps the hierarchy, or a formal equivalence.


### Performance

Measured in simulation: `tb_WardRV` (`TEST_ENV = "BENCH"`) answers each request in one cycle (the cycles per instruction of the core alone, not of a SoC) and counts the clock cycles and the instructions retired (`debug_o.instret` of the core). The programs of [esw/bench](esw/bench) are compiled by GCC 13.2 with `-march=rv32i_zicsr -mabi=ilp32 -O2` (with `ZMMUL`: `rv32i_zmmul_zicsr`, with `M`: `rv32im_zicsr`, with `C`: `rv32ic_zicsr`, with `M` and `C`: `rv32imc_zicsr`), without C library: the multiplications and divisions that the core does not execute are calls to libgcc.

**Version 1.8.15**

| Rule | Description | Benchmark | Score | Cycles per instruction |
|---|---|---|---|---|
| `sim_bench_dhrystone` | Default generics (`ALU_WIDTH = 32`) | Dhrystone 2.1 | 0.385 DMIPS/MHz | 3.67 |
| `sim_bench_coremark` | Default generics (`ALU_WIDTH = 32`) | CoreMark | 0.382 CoreMark/MHz | 3.45 |
| `sim_alu8_bench_dhrystone` | `ALU_WIDTH = 8` | Dhrystone 2.1 | 0.114 DMIPS/MHz | 12.3 |
| `sim_alu8_bench_coremark` | `ALU_WIDTH = 8` | CoreMark | 0.120 CoreMark/MHz | 10.9 |
| `sim_rf1_bench_dhrystone` | `RF_READ_PORTS = 1` | Dhrystone 2.1 | 0.348 DMIPS/MHz | 4.06 |
| `sim_rf1_bench_coremark` | `RF_READ_PORTS = 1` | CoreMark | 0.343 CoreMark/MHz | 3.85 |
| `sim_zmmul_bench_dhrystone` | `ZMMUL = true`, program `-march=rv32i_zmmul_zicsr` | Dhrystone 2.1 | 0.385 DMIPS/MHz | 3.67 |
| `sim_zmmul_bench_coremark` | `ZMMUL = true`, program `-march=rv32i_zmmul_zicsr` | CoreMark | 0.693 CoreMark/MHz | 4.58 |
| `sim_m_bench_dhrystone` | `M = true`, program `-march=rv32im_zicsr` | Dhrystone 2.1 | 0.395 DMIPS/MHz | 3.88 |
| `sim_m_bench_coremark` | `M = true`, program `-march=rv32im_zicsr` | CoreMark | 0.693 CoreMark/MHz | 4.58 |
| `sim_alu8_zmmul_bench_dhrystone` | `ALU_WIDTH = 8`, `ZMMUL = true`, program `-march=rv32i_zmmul_zicsr` | Dhrystone 2.1 | 0.114 DMIPS/MHz | 12.3 |
| `sim_alu8_zmmul_bench_coremark` | `ALU_WIDTH = 8`, `ZMMUL = true`, program `-march=rv32i_zmmul_zicsr` | CoreMark | 0.204 CoreMark/MHz | 15.6 |
| `sim_alu8_m_bench_dhrystone` | `ALU_WIDTH = 8`, `M = true`, program `-march=rv32im_zicsr` | Dhrystone 2.1 | 0.116 DMIPS/MHz | 13.2 |
| `sim_alu8_m_bench_coremark` | `ALU_WIDTH = 8`, `M = true`, program `-march=rv32im_zicsr` | CoreMark | 0.204 CoreMark/MHz | 15.6 |
| `sim_c_bench_dhrystone` | `C = true`, program `-march=rv32ic_zicsr` | Dhrystone 2.1 | 0.359 DMIPS/MHz | 3.95 |
| `sim_c_bench_coremark` | `C = true`, program `-march=rv32ic_zicsr` | CoreMark | 0.366 CoreMark/MHz | 3.60 |
| `sim_m_c_bench_dhrystone` | `M = true`, `C = true`, program `-march=rv32imc_zicsr` | Dhrystone 2.1 | 0.375 DMIPS/MHz | 4.10 |
| `sim_m_c_bench_coremark` | `M = true`, `C = true`, program `-march=rv32imc_zicsr` | CoreMark | 0.645 CoreMark/MHz | 4.92 |
| `sim_alu8_c_bench_dhrystone` | `ALU_WIDTH = 8`, `C = true`, program `-march=rv32ic_zicsr` | Dhrystone 2.1 | 0.112 DMIPS/MHz | 12.6 |
| `sim_alu8_c_bench_coremark` | `ALU_WIDTH = 8`, `C = true`, program `-march=rv32ic_zicsr` | CoreMark | 0.119 CoreMark/MHz | 11.1 |
| `sim_alu8_m_c_bench_dhrystone` | `ALU_WIDTH = 8`, `M = true`, `C = true`, program `-march=rv32imc_zicsr` | Dhrystone 2.1 | 0.114 DMIPS/MHz | 13.4 |
| `sim_alu8_m_c_bench_coremark` | `ALU_WIDTH = 8`, `M = true`, `C = true`, program `-march=rv32imc_zicsr` | CoreMark | 0.199 CoreMark/MHz | 15.9 |

- Dhrystone 2.1: 100 runs, DMIPS = Dhrystones per second / 1757; `strcpy` and `strcmp` copy and compare a word per access once the pointers are aligned (the files come from PicoRV32, see [License](#license)); the final values of the global variables are checked.
- Zmmul and M: a multiplication or a division takes 35 to 38 cycles (33 to 36 ALU operations in `S_EXECUTE`; 137 to 149 cycles with `ALU_WIDTH = 8`) instead of a call to libgcc (a loop of instructions). The timed part of CoreMark (matrix products, about 9500 multiplications) has no division: Zmmul and M give the same figure, 81 % more than RV32I (69 % with `ALU_WIDTH = 8`, where a step of a multiplication takes 4 cycles). In Dhrystone the multiplications are by constants (shifts and additions): the program for Zmmul runs the same instructions as for RV32I, M executes its divisions (3 % more, 1 % with `ALU_WIDTH = 8`).
- C: the code is smaller (`.text`, with the runtime and libgcc: CoreMark 17592 to 14096 bytes, -19.9 %, 14940 to 11916 with M, -20.2 %; Dhrystone 7204 to 6116 bytes, -15.1 %, 6628 to 5692 with M, -14.1 %) for a few cycles more: the program executes the same instructions (Dhrystone: 40131 for RV32I and RV32IC), a 32-bit instruction across two words takes one more cycle (two after a jump), the compressed instructions take as many cycles as the 32-bit ones (CoreMark: 3.60 cycles per instruction instead of 3.45). CoreMark -4.1 % (-7.0 % with M), Dhrystone -7.0 % (-5.3 % with M); with `ALU_WIDTH = 8`, -1.3 % to -2.2 %.
- `RF_READ_PORTS = 1`: the instructions that read `rs2` take one cycle more (`S_RS2`), 11 % more cycles for both benchmarks.
- CoreMark: the files of EEMBC unchanged, the port in [esw/bench/coremark/port](esw/bench/coremark/port) (the time is the counter of cycles at a notional 1 MHz), one iteration (each one does the same work: 10 give the same figure), the CRCs of the list, matrix and state algorithms are checked. A simulation runs far less than the 10 s of the run rules of CoreMark (the program prints an error about it, ignored by the testbench): these figures are not valid CoreMark scores in the sense of EEMBC.

## Theory of Operation

### Hierarchy

| File | Unit | Role |
|------|------|------|
| [hdl/fsm/sbi_WardRV_fsm.vhd](hdl/fsm/sbi_WardRV_fsm.vhd) | `sbi_WardRV_fsm` | Top level: `WardRV_fsm` + `dmem2sbi` (wires only with `ALU_WIDTH = 8`), instruction port for a synchronous ROM |
| [hdl/fsm/WardRV_fsm.vhd](hdl/fsm/WardRV_fsm.vhd) | `WardRV_fsm` | The core: FSM, pc, the registers of the datapath (`alu_res_r`, `rs2_r`, `pc_seq_next_r`, `branch_taken_r`) and its multiplexers, instances below |
| [hdl/fsm/WardRV_fsm_fetch.vhd](hdl/fsm/WardRV_fsm_fetch.vhd) | `WardRV_fsm_fetch` | Instruction request (`imem`) and instruction register `inst_r`; `rs1_re_o` / `rs1_addr_o`, `rs2_re_o` / `rs2_addr_o`: `rs1` and `rs2` of the instruction that arrives (bypass of `inst_r`); with `C`, the buffer of a halfword, the second read and the expansion of the compressed instructions (`expand_c` of `WardRV_decode_pkg`) |
| [hdl/fsm/WardRV_fsm_decode.vhd](hdl/fsm/WardRV_fsm_decode.vhd) | `WardRV_fsm_decode` | Decoder with registered outputs: the instruction that arrives is decoded in `S_FETCH_DECODE`, its immediate, register addresses and control signals are kept until the next one; the registers of the ALU controls are loaded again for each use of the ALU (`pc + 4`, the instruction, the target of a branch, each operation of a multiplication / division) |
| [hdl/fsm/WardRV_fsm_regfile.vhd](hdl/fsm/WardRV_fsm_regfile.vhd) | `WardRV_fsm_regfile` | 32 x 32-bit register file with two read ports (`ram_2r1w`: one storage, two read multiplexers) or one (`RF_READ_PORTS = 1`, `ram_1r1w`), 16 x 32 bits with `RV32E`, reads of `x0` return 0 |
| [hdl/fsm/WardRV_fsm_alu.vhd](hdl/fsm/WardRV_fsm_alu.vhd) | `WardRV_fsm_alu` | Multi-cycle 32-bit ALU (ADD, SUB, SLL, XOR, SRL, SRA, OR, AND; each source can be inverted) with the flags equal and carry (the comparison `src_a < src_b`, unsigned or signed), and the sum before the result multiplexer: one slice of `ALU_WIDTH` bits per cycle (slice counter, carry, shifted bits and equality kept from one slice to the next), one pass of the slices per `SHIFT_STEP` bits of a shift, `done_o` in the last cycle; one adder, one shifter of 0 to `SHIFT_STEP` bits. Without register (one cycle) with `ALU_WIDTH = SHIFT_STEP = 32` |
| [hdl/fsm/WardRV_fsm_muldiv.vhd](hdl/fsm/WardRV_fsm_muldiv.vhd) | `WardRV_fsm_muldiv` | Multi-cycle multiplier and divider (`ZMMUL`, `M`): no adder, it drives the ALU (sources and their inversions, through the control registers of the decoder), one bit per ALU operation; the high word `acc_r`, a step counter, the phase and the signs; the low word is `alu_res_r` of `WardRV_fsm`, `rs2` stays in `rs2_r` (see [Datapath](#datapath)) |
| [hdl/fsm/WardRV_fsm_memory.vhd](hdl/fsm/WardRV_fsm_memory.vhd) | `WardRV_fsm_memory` | Data request (`dmem`), registered at the end of `S_EXECUTE`: byte enables shifted by `addr(1:0)`, store data replicated on the byte lanes (a byte on the four lanes, a half-word on both halves), load data selected by `addr(1:0)`, sign / zero extended, not registered (`WardRV_fsm` writes it in `alu_res_r` with the ready); `BYTE_ACCESS` (`ALU_WIDTH = 8`): one request per byte of the access (one byte enable, the byte on every lane), no shifter, the bytes before the last one registered |
| [hdl/fsm/WardRV_fsm_csr.vhd](hdl/fsm/WardRV_fsm_csr.vhd) | `WardRV_fsm_csr` | Machine CSRs (only their implemented bits), trap entry, MRET, interrupt request |
| [hdl/fsm/WardRV_fsm_debug.vhd](hdl/fsm/WardRV_fsm_debug.vhd), [WardRV_fsm_trigger.vhd](hdl/fsm/WardRV_fsm_trigger.vhd), [WardRV_fsm_debug_bus.vhd](hdl/fsm/WardRV_fsm_debug_bus.vhd) | `WardRV_fsm_debug`, `_trigger`, `_debug_bus` | Debug support of the core (`DEBUG_ENABLE`), see [Debug unit](#debug-unit) |
| [hdl/bridge/dmem2sbi.vhd](hdl/bridge/dmem2sbi.vhd) | `dmem2sbi` | 32-bit `dmem` request to 8-bit SBI accesses (one per enabled byte); the initiator holds its request until `ready`, the bridge keeps only the bytes read |
| [hdl/bridge/imem2sbi.vhd](hdl/bridge/imem2sbi.vhd) | `imem2sbi` | 32-bit `imem` request to four 8-bit SBI reads (not instantiated in this repository) |
| [hdl/debug/WardRV_debug.vhd](hdl/debug/WardRV_debug.vhd) | `WardRV_debug` | Debug unit: `WardRV_dbg_jtag` (TAP `jtag_tap` of [asylum-debug-jtag](https://github.com/deuskane/asylum-debug-jtag), DTM, DMI CDC) + `WardRV_dbg_dm` (Debug Module, debug memory, System Bus Access) |
| [hdl/RV_pkg.vhd](hdl/RV_pkg.vhd), [WardRV_pkg.vhd](hdl/WardRV_pkg.vhd), [WardRV_stats_pkg.vhd](hdl/WardRV_stats_pkg.vhd), [fsm/WardRV_decode_pkg.vhd](hdl/fsm/WardRV_decode_pkg.vhd), [debug/WardRV_debug_pkg.vhd](hdl/debug/WardRV_debug_pkg.vhd) | packages | RISC-V encodings and CSR addresses, interface records (`imem`, `dmem`; the JTAG records are in `jtag_pkg` of asylum-debug-jtag) and their majority vote (below), trace and statistics, decoder selections, debug constants and records |

`WardRV_pkg` gives the majority vote of three copies of each interface record, for a triple modular redundancy (TMR) of the core (three cores in lockstep, e.g. the safety CPU of PicoSoC): `vote(i0, i1, i2)` for `imem_ini_t`, `imem_tgt_t`, `dmem_ini_t` and `dmem_tgt_t`, each bit of each field takes the value of at least two copies. Each field is voted by the TMR decoder of `ft_pkg` ([asylum-utils-pkg](https://github.com/deuskane/asylum-utils-pkg)): `decode(i2.<field> & i1.<field> & i0.<field>, FT_TMR).data`, a `std_logic` field as a vector of 1 bit.

### FSM

| State | Action | Next |
|-------|--------|------|
| `S_RESET` | `imem` request at the reset address | `S_FETCH_DECODE` (debug: `S_DEBUG` on a halt on reset request) |
| `S_FETCH_DECODE` | Waits for the instruction: the `imem` request went out in the previous cycle, it is held until the instruction is ready. When it arrives, it is decoded (the decoder keeps its immediate and its control signals in registers until the next instruction) and written in `inst_r`; `rs1` is read with its bits 19..15 (given by `WardRV_fsm_fetch`; `reads_rs1` of `WardRV_decode_pkg`: not for LUI, AUIPC, JAL, the CSR immediate forms) and kept in `alu_res_r`, `rs2` with its bits 24..20 (`reads_rs2`) and kept in `rs2_r` (two read ports); the ALU computes `pc + 4`, kept in `pc_seq_next_r`. With `C`, the instruction that arrives is the 32-bit one (a compressed instruction is expanded), from the buffer of the fetch unit or after two reads (see [Fetch of the compressed instructions](#fetch-of-the-compressed-instructions)) | When the instruction is ready: `S_PC_SEQ` (`ALU_WIDTH = 8`), `S_RS2` (`RF_READ_PORTS = 1`, an instruction that reads `rs2`), `S_CSR` (CSR instruction, MRET), else `S_EXECUTE` |
| `S_PC_SEQ` | `ALU_WIDTH = 8` only: the three other slices of `pc + 4` (the first one is computed when the instruction arrives); with one read port, `rs2` is read here into `rs2_r` | When the ALU is done: `S_CSR` (CSR instruction, MRET), else `S_EXECUTE` |
| `S_RS2` | `RF_READ_PORTS = 1` only (`ALU_WIDTH = 32`): `rs2` is read on the read port and kept in `rs2_r` | `S_EXECUTE` |
| `S_CSR` | CSR instruction, MRET: the CSR is read at the address of the registered decoder, its value kept in `rs2_r` (these instructions do not read `rs2`) and its existence in `csr_valid_r`; CSRRWI / CSRRSI / CSRRCI: `zimm` is loaded in `alu_res_r` (the operand, as `rs1`) | `S_EXECUTE` |
| `S_EXECUTE` | The ALU executes the instruction on `alu_res_r` (`rs1`) or the pc, and `rs2_r` or the immediate, result kept in `alu_res_r` (value, address, jump target); lasts until the ALU is done (`alu_done`: the slices with `ALU_WIDTH = 8`, the passes of a shift of more than `SHIFT_STEP` bits, which shifts `alu_res_r` again); a branch, SLT / SLTU / SLTI / SLTIU: the ALU computes `rs1 - rs2`, the result of the comparison is kept in `branch_taken_r` (BEQ / BNE: equal; the others: the carry of a signed or an unsigned comparison); a multiplication or a division (`ZMMUL`, `M`): `WardRV_fsm_muldiv` drives the ALU, 33 to 36 ALU operations, result in `alu_res_r`. In the last cycle, the exception of the instruction is kept in `exc_r` and the `dmem` request of a load / store is registered | `S_EXECUTE` (ALU or `WardRV_fsm_muldiv` not done), `S_BRANCH` (branch), `S_MEMORY` (load / store), else `S_WRITEBACK`; debug: `S_TRAP` on a breakpoint exception, `S_DEBUG` on a debug mode entry / exit or on an exception in debug mode (the instruction is abandoned) |
| `S_BRANCH` | A branch, taken or not: the ALU computes the target `pc + imm`, kept in `alu_res_r` (the next state of `S_EXECUTE` does not wait for the comparison, which comes at the end of the adder); a taken branch to a misaligned target sets `exc_r` | `S_WRITEBACK` when the ALU is done |
| `S_MEMORY` | `dmem` request at `alu_res_r`, the data of a store is `rs2_r`; `ALU_WIDTH = 8`: one request per byte. An exception of the instruction (`exc_r`): no request. With triggers, a load / store trigger is evaluated in the first cycle, on the address in `alu_res_r`: when it fires, the request stays off the bus | `S_WRITEBACK` when the data is ready (of the last byte); a load writes its data in `alu_res_r` (the address is no longer needed); `S_TRAP` on an exception of the instruction or a breakpoint exception of a trigger; debug: `S_DEBUG` on a trigger |
| `S_WRITEBACK` | One cycle, from registers, without the ALU: register write (`alu_res_r`: the ALU result or the load data; `pc_seq_next_r`: the link of JAL / JALR; `branch_taken_r`: SLT / SLTU / SLTI / SLTIU; `rs2_r`: the old value of a CSR), CSR write, pc update; `imem` request at the next pc. An exception of the instruction (`exc_r`): nothing is written | `S_TRAP` on an exception of the instruction or if an interrupt is pending, else `S_FETCH_DECODE`; debug: `S_DEBUG` on a debug mode entry |
| `S_TRAP` | `pc <= mtvec`, `mepc <= pc` (the next instruction after an interrupt, the instruction itself after an exception: illegal instruction, misaligned address, ECALL, breakpoint), `mcause`, `mstatus` updated; `imem` request at `mtvec` | `S_FETCH_DECODE`; debug: `S_DEBUG` on a debug mode entry |
| `S_DEBUG` | After a debug mode entry / exit (rare: one cycle more): the pc and the debug mode have changed, `imem` request at the new pc (the debug mode selects the memory); after an exception in debug mode (`S_EXECUTE`), the debug unit writes the pc in this cycle (exception entry of the ROM, from a register: the exception condition does not reach the request) | `S_FETCH_DECODE` |

Next pc (`S_WRITEBACK`, from registers): `mtvec` on a trap; `alu_res_r` with bits 1..0 cleared for JAL / JALR, MRET (the ALU computes `x0 + mepc` in `S_EXECUTE`) and a taken branch (the target of `S_BRANCH`); else `pc_seq_next_r`, `pc + 4`. With `C`, only bit 0 is cleared, and the next pc of a compressed instruction is `pc + 2`, without another addition: the ALU always adds 4, bit 1 of `pc_seq_next_r` is `pc(1) xor compressed`, and its other bits are those of the pc (a compressed instruction in the low half: the same word) or of `pc + 4` (the flag of the compressed instruction, known late, selects after the adder).

Cycles per instruction: the `imem` request goes out in the cycle that writes the pc (WRITEBACK, or TRAP), so FETCH_DECODE lasts until the instruction is ready: one cycle in `sbi_WardRV_fsm` (and in the testbench), where the instruction comes one cycle after the request. FETCH_DECODE, EXECUTE and WRITEBACK take one cycle each, so an ALU or jump instruction takes 3 cycles; a branch, taken or not (`S_BRANCH`), a CSR instruction and MRET (`S_CSR`) take 4; a shift of `n` bits takes `P - 1` more cycles (`P = max(1, ceil(n / STEP))` passes, see `SHIFT_STEP`). With `RF_READ_PORTS = 1`, an instruction that reads `rs2` (register-register operation, branch, store) takes one cycle more (`S_RS2`).

With `ALU_WIDTH = 8`, the ALU computes one slice of 8 bits per cycle (`WardRV_fsm_alu` counts the slices and gives `alu_slice_en`, one bit per slice, and `alu_done` to `WardRV_fsm`): an operation lasts `N = 32 / ALU_WIDTH = 4` cycles. `pc + 4` takes the cycle in which the instruction arrives and `S_PC_SEQ` (3 cycles), `S_EXECUTE` and `S_BRANCH` last 4 cycles each (a pass of a shift as well), `S_WRITEBACK` one: an ALU or jump instruction takes `1 + 3 + 4 + 1 = 9` cycles. The slices go from the low one to the high one, from the high one for SRL / SRA; the carry, the bits shifted out of the slice (`SHIFT_STEP` at most) and the equality are kept for the next slice, the flags of the high slice decide a branch and SLT / SLTU. Each slice of the result is written in `alu_res_r`, each slice of `pc + 4` in `pc_seq_next_r`; the effects of the instruction (register, CSR, pc, debug) take place in `S_WRITEBACK`.

MEMORY lasts the data access. The request is held until `ready`, with its address, write flag, byte enables and write data: a target may read them during the whole transfer. In `sbi_WardRV_fsm`, `dmem2sbi` makes one step per byte lane (an enabled lane waits for the SBI `ready`, a disabled one is skipped) between a first cycle that sees the request and a last one that answers (6 cycles with a target that answers at once); it keeps no copy of the request, only the bytes read. With `ALU_WIDTH = 8`, the core makes one request per byte of the access (address `addr + n`: the access is aligned), held until `ready`, then one cycle without request; `sbi_WardRV_fsm` connects it to the SBI bus without bridge: 2 cycles per byte with a target that answers at once (the cycle without request of the last byte is `S_WRITEBACK`).

Cycles with a memory that answers at once (`N = 32 / ALU_WIDTH` slices, `P` passes of a shift, `k` bytes of a data access):

| Instruction | States | `ALU_WIDTH = 32` | `ALU_WIDTH = 8` |
|---|---|---|---|
| ALU, jump | FETCH_DECODE, (PC_SEQ), EXECUTE, WRITEBACK | 3 | 9 |
| Branch, taken or not | and BRANCH | 4 | 13 |
| CSR instruction, MRET | and CSR | 4 | 10 |
| Shift of `n` bits | EXECUTE: `P` passes | `2 + P` | `5 + 4P` (13 bits, `SHIFT_STEP = 4`: 21) |
| Load / store | and MEMORY | 4 (9 through `dmem2sbi`) | `8 + 2k` (LW: 16) |
| Multiplication, division (`ZMMUL`, `M`): `K` ALU operations, 33 (MUL, DIVU), 34 (MULH, MULHSU, MULHU), 35 (DIV, REMU), 36 (REM) | EXECUTE: `K` operations | `2 + K` (35 to 38) | `5 + 4K` (137 to 149) |
| Exception: ECALL, illegal, misaligned | the first cycle of MEMORY or WRITEBACK, then TRAP | 4 (5 through CSR or BRANCH) | 10 (11 through CSR, 14 through BRANCH) |
| Interrupt (after the instruction) | and TRAP | `+ 1` | `+ 1` |
| `RF_READ_PORTS = 1`: instruction that reads `rs2` | and RS2 | `+ 1` | `+ 0` (read in PC_SEQ) |
| `C`: 32-bit instruction across two words (`pc(1) = 1`), after the previous instruction / after a jump, a taken branch, a trap or MRET | FETCH_DECODE: one read more | `+ 1` / `+ 2` | `+ 1` / `+ 2` |

The sources of the ALU are registers, and `alu_res_r` is written slice by slice: in `S_EXECUTE`, slice `i` of `alu_res_r` is read and overwritten in the same cycle (a shift of several passes reads its own result): each slice is read once. `pc + 4` and the target of a branch read the pc, which is written in one cycle, in `S_WRITEBACK`.

### Fetch of the compressed instructions

With `C`, an instruction starts on any halfword, the memory still gives words: `WardRV_fsm_fetch` makes aligned requests and keeps the upper half of the last word read in `half_r` (16 flip-flops). The low bits of the first half of an instruction tell its size (`11`: 32 bits, else a compressed instruction).

- `pc(1) = 0`: one read; a compressed instruction in the low half, or a 32-bit instruction (the word).
- `pc(1) = 1`, the instruction follows the previous one (`pc + 2` or `pc + 4` of `S_WRITEBACK`: the previous instruction was a compressed one in the low half of this word, or a 32-bit one that ended in it): the word was read last, its upper half is in `half_r`, no read (the request of the cycle that writes the pc is not made). Else (after a jump, a taken branch, a trap, MRET or the debug mode), one read.
- A 32-bit instruction on an upper half continues in the next word: a second read (`second_r`) at the address of the next word, bits 31..2 of `pc + 4`: the sum that the ALU computes during `S_FETCH_DECODE` (no adder in the fetch unit; with `ALU_WIDTH = 8`, where the ALU gives one slice per cycle, an incrementer of 30 bits). The instruction is its low half & `half_r`. When the first half comes from `half_r`, the second read goes out in the first cycle of `S_FETCH_DECODE`; after a read, in the cycle after its answer (no request in the cycle of an answer).

The instruction that arrives is expanded to its 32-bit instruction (`expand_c` of [WardRV_decode_pkg](hdl/fsm/WardRV_decode_pkg.vhd), the table of the unprivileged specification): the decoder, the register file reads of `rs1` and `rs2` and the trace see a 32-bit instruction, `compressed_o` tells the FSM that the next pc is `pc + 2` (also the link of C.JAL / C.JALR; no other addition, see [FSM](#fsm)). A reserved encoding (the word 0, an immediate 0 where it must not be, C.LWSP / C.JR with `x0`, a shift of 32 or more) and the instructions of the other extensions (F, D, Zcb, RV64) expand to the word 0: an illegal instruction. The `FETCH_DECODE` of a compressed instruction lasts one cycle as before, a 32-bit instruction across two words one cycle more after the previous instruction, two after a jump; a sequence of compressed instructions makes one read per word. No instruction comes from a word fetched before its own `S_FETCH_DECODE` (no prefetch): a store to the code is seen by the next instruction, except in the halfword of `half_r` (FENCE.I, Zifencei, is not implemented).

### Datapath

The ALU computes from registers in every state. Source A is `alu_res_r` (`rs1`, read when the instruction arrives; `zimm` of a CSR instruction, loaded in `S_CSR`) or the pc; source B is `rs2_r` (`rs2`, or the value of a CSR, read in `S_CSR`), the immediate of the instruction (the decoder selects it by the format: I, S, B, U or J, so the ALU sees one immediate) or 4. The operation, the two selections and the inversions of the sources come straight from registers of the decoder, which hold the controls of the cycle: those of `pc + 4` (loaded in the states that go to `S_FETCH_DECODE`), of the instruction (when it arrives), of the target of a branch (end of its `S_EXECUTE`), of each operation of a multiplication / division. No multiplexer by the state of the FSM sits in front of the adder (but with `ALU_WIDTH = 8`, for the slices of `pc + 4` in `S_PC_SEQ`). Each use of the ALU has its register: `alu_res_r` (value, address, target), `pc_seq_next_r` (`pc + 4`), `branch_taken_r` (comparison). The register file is read asynchronously when the instruction arrives, written in WRITEBACK. CSRRS / CSRRSI use the ALU operation OR, CSRRC / CSRRCI an AND with the source A inverted (`csr and not rs1`); CSRRW / CSRRWI need no ALU operation: the new value of the CSR is the operand already in `alu_res_r`.

The ALU has one adder and one shifter, shared by the operations:

- ADD and SUB use the adder: `src_a - src_b = src_a + not src_b + 1` (the source B inverted). The comparison of a branch and of SLT / SLTU / SLTI / SLTIU is this subtraction, with one flag, the carry (`src_a < src_b`): unsigned as it is (SLTU, BLTU / BGEU), signed (SLT, BLT / BGE) with the most significant bits of both operands inverted in front of the adder. BEQ / BNE use the equality, from `src_a xor src_b`. SLT / SLTU do not write the result of the ALU: the comparison kept in `branch_taken_r` is written to `rd` in WRITEBACK, so the carry does not cross the result multiplexer.
- SLL, SRL and SRA use one arithmetic right shift of `link & operand` (`L + ALU_WIDTH` bits; 33 bits with a 32-bit ALU, where the link is one fill bit): the fill bit is the sign of the operand for SRA and 0 for SRL; SLL shifts the bit-reversed operand and reverses the result (`a << n = reverse(reverse(a) >> n)`). The operand is `alu_res_r` itself (`rs1`, then the result of the previous pass), not the source A behind its multiplexer. With `SHIFT_STEP = 1`, a pass is one multiplexer per bit (its bit, the bit below for SLL, the bit above for SRL / SRA), without the bit reversals.
- The sum also leaves the ALU before the result multiplexer: its bits 1..0 decide the misaligned address exceptions, and `WardRV_fsm_muldiv` reads it.

The multiplications and divisions (`ZMMUL`, `M`) use the ALU: `WardRV_fsm_muldiv` has no adder, it gives the sources of the ALU in `S_EXECUTE`, one bit of `rs1` per ALU operation (`N` cycles each), on the 64-bit register `{acc_r, alu_res_r}`. `alu_res_r` holds `rs1` at the start and `rs2` stays in `rs2_r`: the unit adds the high word `acc_r`, a step counter, the phase and the signs (of `rs1`, of the remainder). Every operation is a sum: source A is `acc_r` (`ALU_SRC_A_MULDIV`) or `alu_res_r`, source B is `rs2` or 0 (the immediate of an R-type instruction), and a subtraction is the inversion of one source (`a - b`: source B inverted; `b - a`, the negations: source A inverted). The ALU gets its controls from the registers of the decoder, as for every instruction: at the end of each ALU operation, the unit gives the controls of the next one, and nothing is computed in front of the adder.

- Start: the result of the ALU is not used; the controls of the first operation are loaded (they depend on `rs1`).
- Setup (DIV, REM): `alu_res_r <= 0 - rs1` when `rs1` is negative, the division works on `|rs1|`.
- 32 steps, multiplication (shift and add, the low bit of `rs1` first): `acc_r + (lo(0) ? rs2 : 0)`, then `{acc_r, lo} >> 1`. The shift costs nothing: `acc_r` is written shifted by one bit as the slices come (bit 0 of slice `k` goes to the bit above slice `k - 1`, already read), the bit 32 of the sum comes from the carry out of the ALU, bit 0 goes to `lo(31)` at the end of the step. In the last step, `rs1(31)` weighs `-2^31` when `rs1` is signed (MULH, MULHSU): `rs2` is subtracted; with a signed `rs2` (MULH), `acc_r` and `rs2` are sign extended to 33 bits. After 32 steps `{acc_r, lo}` is the 64-bit product.
- 32 steps, division (non-restoring, the high bit first): the remainder `R` (33 bits: `acc_r` and its sign) becomes `2R + lo(31) - |rs2|` when `R >= 0`, else `2R + lo(31) + |rs2|` (a negative signed `rs2` is added instead of subtracted); the bit of the quotient, 1 when the new `R >= 0`, goes straight from the carry out of the ALU to `lo(0)`. A restoring division chooses between `2R` and `2R - |rs2|` when the sign is known, after the high slice: too late with `ALU_WIDTH = 8`, the low slices are already written. `acc_r` holds `2R + lo(31)`, the source A of the next step: the result of a step is written already shifted by one bit, with the next bit of `lo` below it (its bit 31, shifted out, is kept in `r31_r`), so no shifted source sits in front of the adder; with slices, the high bit of slice `k` is written in bit 0 of slice `k + 1` one cycle later, once this slice is read (`link_r`). The last step writes `R` as it is. After 32 steps `lo` is the quotient of `|rs1| / |rs2|`.
- Fix (REM, REMU): `acc_r <= R + |rs2|` when `R < 0`, the remainder.
- Result (MULH, MULHSU, MULHU, DIV, REM, REMU): `alu_res_r <=` `lo` (DIV) or `acc_r`, negated (source A inverted) for a signed division (the quotient when the signs differ, not for a division by zero; the remainder when `rs1` is negative). MUL and DIVU have no result phase: `lo` is the result. A division by zero gives a quotient of all ones and the remainder `rs1`, the overflow `-2^31 / -1` the quotient `-2^31` and the remainder 0, as the M extension defines them (no trap).

### Traps and CSRs

- Interrupts: `interrupt_i` is registered in `mip.MEIP`, `timer_interrupt_i` in `mip.MTIP`; the trap is taken at the end of WRITEBACK when `mstatus.MIE` is set and `mip.MEIP` and `mie.MEIE` (external), or `mip.MTIP` and `mie.MTIE` (timer), are set; the external interrupt first when both are (`mcause = 0x8000000B`, else `0x80000007` for the timer). The enables written by the instruction itself count at once: no trap after the instruction that clears `MIE` / `MEIE`, a trap right after the one that sets them while the interrupt is pending, MRET included (`MIE <= MPIE`: the trap is taken before the instruction at `mepc`, which stays the return address).
- Exceptions, found in the last cycle of EXECUTE and kept in `exc_r` (not masked by `mstatus.MIE`; a taken branch to a misaligned target: found in BRANCH): the next state (MEMORY or WRITEBACK) goes to TRAP in its first cycle, without request on the data bus, the instruction is abandoned (no register, memory nor CSR write), `mepc` = its address, `mtval` = 0; to go on after it, the handler returns with `mepc + 4` (`mepc + 2` after a compressed instruction, with `C`: the low bits of its first half are not `11`). In debug mode (abstract command, program buffer) they do not trap: the instruction is abandoned the same way and the core goes to the exception entry of the debug ROM, the command ends with `abstractcs.cmderr` = 3 (see [Debug unit](#debug-unit)); without Zicsr they are not raised. By priority:
  - illegal instruction, `mcause = 2`: an opcode outside RV32I and Zicsr (A, F, a compressed instruction without `C`, the word 0 ...; with `C`, a reserved compressed encoding; the divisions without `M`, the multiplications without `ZMMUL` or `M`), a reserved funct3 / funct7 (SLLI with `shamt(5)`, LD / SD, FENCE.I ...), a SYSTEM instruction other than ECALL, EBREAK, MRET, WFI, DRET (`rs1` and `rd` = 0), DRET out of the debug mode, an access to a CSR that does not exist (the table below; the trigger CSRs with triggers), the write of a read-only CSR (address bits 11..10 = 11: CSRRW, or CSRRS / CSRRC with `rs1` /= `x0`). The legal encodings are in `is_illegal` of [WardRV_decode_pkg](hdl/fsm/WardRV_decode_pkg.vhd).
  - environment call (ECALL), `mcause = 11`, or instruction address misaligned, `mcause = 0`: target of JAL / JALR (bit 1; JALR clears bit 0 only) or of a taken branch not aligned on 4 bytes (a branch not taken does not trap); never with `C` (IALIGN = 16).
  - load address misaligned, `mcause = 4`, store address misaligned, `mcause = 6`: LH / LHU / SH on an odd address, LW / SW not on a multiple of 4.
- Trap entry: `mepc` = pc of the next instruction (interrupt) or of the instruction (exception), `mcause`, `MPIE <= MIE`, `MIE <= 0`, `pc <= mtvec` (direct mode: `mtvec.MODE` reads 0).
- The CSRs keep only their implemented bits; the other bits read 0 and ignore writes (WARL): `mstatus` = MIE, MPIE and MPP read-only 3 (machine mode only), `mie` = MEIE and MTIE, `mip` = MEIP and MTIP, `mcause` = Interrupt and the Exception Code (bits 4..0, WLRL: holds 0 to 31), `mtval` read-only 0 (no trap writes a non-zero value). For example `csrw mstatus, -1` reads back `0x00001888`.
- MRET (applied once, in WRITEBACK): `MIE <= MPIE`, `MPIE <= 1`, `pc <= mepc` (`mepc` read in `S_CSR`, `x0 + mepc` by the ALU in EXECUTE, then the jump target).
- With `EBREAK_EXCEPTION`, `ebreak` (without `dcsr.ebreakm`) and a trigger of M-mode trap from EXECUTE (a load / store trigger: from the first cycle of MEMORY, the access is not made): `mcause = 3`, `mepc` = address of the instruction.
- Not implemented: software interrupt (`mip.MSIP`, for several harts), counters (`mcycle`, `minstret`: a read is an illegal instruction), access faults (no bus error). FENCE, WFI and EBREAK (without `EBREAK_EXCEPTION` nor `dcsr.ebreakm`) execute as NOPs. With `RV32E`, the instructions that name `x16` to `x31` are not illegal (see [Instruction Set](#instruction-set)).

### Debug unit

RISC-V Debug Specification 1.0, execution-based (the core executes the debug code itself), for GDB + OpenOCD on the JTAG port. Two parts, both optional:

- in the core (`DEBUG_ENABLE`): debug mode and the debug CSRs (`WardRV_fsm_debug`), triggers (`WardRV_fsm_trigger`, `NB_TRIGGERS`), the debug memory window (`WardRV_fsm_debug_bus`: the instruction answer comes from the memory of the request, kept in one flip-flop, not from the current address, which depends on the next pc: no combinational loop), breakpoint exception (`EBREAK_EXCEPTION`), halt on reset (`RESETHALTREQ_ENABLE`);
- outside the core, `WardRV_debug`: JTAG transport and Debug Module.

```
            TCK domain                     |                 clk domain
 JTAG   +-------------+  user  +-----------+  dmi_req   +----------------------+
 pins ->| jtag_tap    |  DR    | dbg_dtm + |----------->| WardRV_dbg_dm        |--> ndmreset_o (reset of the system)
        | (1149.1)    |<------>| dmi_cdc   |<-----------| dbg_dm_mem, dbg_sba  |--> sba_dmem   (System Bus Access)
        +-------------+        +-----------+  dmi_rdata +----------------------+
         WardRV_dbg_jtag                                   | dbg_hart_req   ^ dbg_mem (debug memory, 0xFFFF_F800)
                                                           v                |
                                                  +----------------------------------+
                                                  | WardRV_fsm                       |
                                                  |   WardRV_fsm_debug (+ _trigger)  |
                                                  |   WardRV_fsm_debug_bus           |
                                                  +----------------------------------+
```

The TAP is `jtag_tap` of [asylum-debug-jtag](https://github.com/deuskane/asylum-debug-jtag) (IEEE 1149.1, IR of `JTAG_IR_WIDTH` = 5 bits, IDCODE `00001` selected after reset, BYPASS). `WardRV_dbg_dtm` decodes its two user instructions, DTMCS (`10000`) and DMI (`10001`), next to their data registers: its `tdo_en_o`, wired by `WardRV_dbg_jtag` to `user_tdo_en_i` of the TAP, selects its TDO; every other opcode is BYPASS.

How a debugger uses it:

1. **Halt**: the Debug Module raises `haltreq`. At the end of the current instruction the core enters debug mode: `dpc` = next pc, `dcsr.cause` = 3, pc = `0xFFFF_F800`, the debug ROM. The ROM saves `s0` in `dscratch0`, writes HALTED (`dmstatus.allhalted` = 1) and waits for GO or RESUME.
2. **Register access** (abstract command): the Debug Module writes a small program (for example `sw x5, data0(zero)` to read `x5`) and sets GO. The ROM jumps to it; the program ends with an `ebreak`, back to the ROM, and HALTED ends the command. With `postexec` the program runs on into the program buffer (instructions written by the debugger, for example a memory access), which also ends with an `ebreak`. An instruction that raises an exception (illegal instruction, CSR that does not exist, misaligned access) is abandoned and the core jumps to the exception entry of the ROM (`0xFFFF_F830`): the ROM writes EXCEPTION (`abstractcs.cmderr` = 3, end of the command) and waits again; `s0` of the program stays in `dscratch0`.
3. **Resume**: the Debug Module sets RESUME, the ROM writes RESUMING (`dmstatus.allresumeack`) and executes `dret`: pc = `dpc`, debug mode left.

Debug mode entries of the core:

| Entry | `dcsr.cause` | When | `dpc` |
|-------|--------------|------|-------|
| trigger with `dmode` = 1 | 2 | EXECUTE (load / store trigger: first cycle of MEMORY, the access is not made), the instruction is abandoned | pc |
| `ebreak` with `dcsr.ebreakm` | 1 | EXECUTE, the instruction is abandoned | pc |
| `resethaltreq` / `haltreq` at reset | 5 / 3 | RESET, before the first instruction | `RESET_ADDR` |
| `haltreq` | 3 | end of WRITEBACK, or TRAP when an interrupt is taken | next pc (`mtvec` in TRAP) |
| step (`dcsr.step`) | 4 | same, one instruction after `dret` | next pc |

In debug mode interrupts are masked (also during a step when `dcsr.stepie` = 0), triggers do not fire, `ebreak` goes back to the ROM and `dret` leaves at `dpc`; an exception goes to the exception entry of the ROM (no trap, no write: `cmderr` 3, as the Debug Spec 4.1 asks), so a debugger sees that a CSR does not exist. `dcsr`, `dpc` and `dscratch0` exist in debug mode only (an illegal instruction out of it).

Triggers (Sdtrig, type mcontrol6): match on the address of the instruction (execute) or of a load / store, timing before, M-mode. Priority (priv spec 3.1.15): an execute trigger comes before every exception of the instruction, a load / store trigger before a misaligned load / store (it is evaluated in the first cycle of MEMORY, on the registered address, and keeps the request off the data bus); an illegal instruction of the LOAD / STORE opcodes (LD, SD ...) makes no access, so no load / store trigger fires on it (illegal instruction exception). The match is "equal"; with `TRIGGER_RANGE_ENABLE` also `>=` (2) and `<` (3) and `chain`: a chain fires only when all its triggers match, so two chained triggers `>= A` and `< B` stop on the range [A, B). `action` = `dmode`: a trigger of the debugger (`dmode` = 1, writable in debug mode only) enters debug mode, a trigger of M-mode software (`dmode` = 0) raises a breakpoint exception and can only fire with `EBREAK_EXCEPTION`. `tinfo` = `0x01000040`.

Debug Module: `data0..`, `dmcontrol`, `dmstatus`, `hartinfo`, `abstractcs`, `command`, `abstractauto`, `progbuf0..`, `sbcs` / `sbaddress0` / `sbdata0`, `haltsum0`. Access Register commands (`aarsize` 2) of the GPRs (`0x1000-0x101F`) and CSRs (`0x0000-0x0FFF`); `cmderr` 2 for another command type, `aarsize`, `aarpostincrement` without `AARPOSTINCREMENT_ENABLE` or `postexec` without program buffer, 3 for a register that does not exist, 4 if the core is not halted, 1 for an access during a command. The DTM sets a sticky busy status when the debugger scans again before the end of a request (cleared by `dmireset`); the DMI crosses from TCK to `clk` with a 4-phase handshake (`sync2dffrn`).

Debug memory, 2 KB at `0xFFFF_F800`, seen by the core in debug mode only (synchronous: two wait states, the address and the read data are registered, an access takes place in the cycle of `ready`):

| Offset | Content | Core access |
|--------|---------|-------------|
| `0x000` | Debug ROM ([esw/debug_rom/debug_rom.S](esw/debug_rom/debug_rom.S)), halt entry | R |
| `0x030` | Exception entry of the ROM | R |
| `0x100` / `0x104` | HALTED / RESUMING | W |
| `0x108` / `0x10C` | GO / RESUME flags | R |
| `0x110` | EXCEPTION (an exception ended the command: `cmderr` 3) | W |
| `0x200` | Abstract command program (5 words) | R |
| `0x214` | Program buffer (`PROGBUF_SIZE` words), then `ebreak` | R |
| `0x300` | Data registers (`DATA_COUNT` words) | R/W |

The ROM package [hdl/debug/WardRV_dbg_rom_pkg.vhd](hdl/debug/WardRV_dbg_rom_pkg.vhd) is generated by `make` in `esw/debug_rom` (RISC-V toolchain, then `rom_pkg.awk`); the `.hex`, `.lst` and the package are committed.

What GDB + OpenOCD can do in each configuration (checked by the `sim_dbg_openocd_*` co-simulations, OpenOCD 0.12.0, GDB 15.1):

| Program buffer | SBA | Triggers | Memory, core halted | Memory, core running | `break` | `hbreak` / `watch` | `stepi` / `next` | Halt, resume, registers, `monitor step` |
|---|---|---|---|---|---|---|---|---|
| 0 | no | 0 | no (error) | no | no (error) | no (error) | no (GDB steps in software, it reads the instruction) | yes |
| 0 | no | 2 | no (error) | no | no (error) | `hbreak` yes; `watch` stops the core but GDB sees a SIGTRAP | no | yes |
| 0 | yes | 0 / 2 | yes (System Bus Access) | yes | yes | yes with triggers, else refused | yes | yes |
| 2 | no | 0 / 2 | yes (program buffer) | no (error) | yes | yes with triggers, else refused | yes | yes |
| 2 | yes | 0 / 2 | yes (both) | yes (SBA) | yes | yes with triggers, else refused | yes | yes |
| 16, 12 data, `aarpostincrement` | yes | 8 with ranges | yes (both) | yes (SBA) | yes | yes, several together | yes | yes |

OpenOCD 0.12 uses neither `aarpostincrement` nor the range triggers: the co-simulation only checks that they do not disturb it.

### Debug unit on a board

1. Integration in the SoC (as [syn/WardRV_wrapper.vhd](syn/WardRV_wrapper.vhd) with `DEBUG_ENABLE = true`): `sbi_WardRV_fsm` with `DEBUG_ENABLE` (and `NB_TRIGGERS`, ...) and `WardRV_debug` on the same `clk_i`, `dbg_hart_req`, `dbg_mem_ini`, `dbg_mem_tgt` connected; `arst_b_i` of `WardRV_debug` = power-on reset; the core and the peripherals reset by the power-on reset or `ndmreset_o`, also on `hart_rst_b_i`; JTAG on 4 (5 with TRST*) pins, pull-ups on TMS, TDI and TRST*, TDO tri-stated by `tdo_en`; TCK is a clock (its own constraint, the CDC paths are false paths or quasi-static); with `SBA_ENABLE`, `sba_dmem` through a `dmem2sbi` to an extra master port of the interconnect.
2. OpenOCD: take [sim/openocd/wardrv.cfg](sim/openocd/wardrv.cfg), replace the `remote_bitbang` lines by the JTAG probe (for example `adapter driver ftdi`) and an `adapter speed`, set `-expected-id` to `IDCODE_VALUE`. If TCK is fast compared to `clk_i`, raise `DTM_IDLE_CYCLES` (OpenOCD also retries on busy).
3. GDB: `gdb-multiarch firmware.elf`, `target extended-remote localhost:3333`, `monitor reset halt`, `load`, `break main`, `continue`, `hbreak`, `watch`, `x`, `set var`, `monitor step`.

## Instruction Set

RV32I (unprivileged ISA 2.1), or RV32E (2.0, generic `RV32E`: the same instructions, registers `x0` to `x15`), Zicsr (2.0, optional: generic `ZICSR`), Zmmul (1.0, optional: generic `ZMMUL`) or M (2.0, optional: generic `M`), C without floating point (Zca 1.0, optional: generic `C`) in machine mode, IALIGN = 32 (16 with `C`). With `RV32E`, the instructions that name `x16` to `x31` are reserved: the core ignores bit 4 of the register address (`x16` is `x0`, `x17` is `x1` ...), and a simulation reports an error:

| Group | Instructions |
|-------|--------------|
| Upper immediates | LUI, AUIPC |
| Jumps | JAL, JALR (JALR clears bit 0 of the target; bit 1 set: misaligned exception, without `C`) |
| Branches | BEQ, BNE, BLT, BGE, BLTU, BGEU |
| Loads / stores | LB, LH, LW, LBU, LHU, SB, SH, SW |
| Register-immediate | ADDI, SLTI, SLTIU, XORI, ORI, ANDI, SLLI, SRLI, SRAI |
| Register-register | ADD, SUB, SLL, SLT, SLTU, XOR, SRL, SRA, OR, AND |
| Multiplications (`ZMMUL` or `M`) | MUL, MULH, MULHSU, MULHU |
| Divisions (`M`) | DIV, DIVU, REM, REMU |
| Compressed (`C`) | C.ADDI4SPN, C.LW, C.SW, C.NOP, C.ADDI, C.JAL, C.LI, C.ADDI16SP, C.LUI, C.SRLI, C.SRAI, C.ANDI, C.SUB, C.XOR, C.OR, C.AND, C.J, C.BEQZ, C.BNEZ, C.SLLI, C.LWSP, C.JR, C.MV, C.EBREAK, C.JALR, C.ADD, C.SWSP (the hints, `rd` = `x0`, execute) |
| Zicsr | CSRRW, CSRRS, CSRRC, CSRRWI, CSRRSI, CSRRCI |
| Privileged | ECALL, MRET; DRET (in debug mode, else illegal) and EBREAK with the debug unit; FENCE, WFI execute as NOPs |

Machine CSRs (an access to an other CSR address is an illegal instruction; `mstatush`, `mvendorid`, `marchid`, `mimpid` and `mconfigptr` exist and read 0; in each CSR, the bits not listed read 0 and ignore writes):

| CSR | Address | Reset | Notes |
|-----|---------|-------|-------|
| `misa` | `0x301` | `0x40000100` | Read-only: MXL 1 (32 bits), extension I; `0x40000010` (extension E) with `RV32E`; extension M (bit 12) with `M` (Zmmul has no bit), C (bit 2) with `C` |
| `mstatus` | `0x300` | `0x00001800` | MIE (bit 3), MPIE (bit 7), updated on trap and MRET; MPP (bits 12..11) read-only 11 |
| `mie` | `0x304` | `0` | MEIE (bit 11) enables the external interrupt, MTIE (bit 7) the timer interrupt |
| `mtvec` | `0x305` | `0` | Trap address, MODE (bits 1..0) read-only 0 (direct mode only) |
| `mscratch` | `0x340` | `0` | Scratch |
| `mepc` | `0x341` | `0` | Return address of MRET, bits 1..0 read-only 0 (bit 0 with `C`) |
| `mcause` | `0x342` | `0` | Interrupt (bit 31) and Exception Code (bits 4..0, WLRL); `0x8000000B` on the external interrupt, `0x80000007` on the timer interrupt, 11 on ECALL, 3 on a breakpoint exception, 2 on an illegal instruction, 0 / 4 / 6 on a misaligned jump target / load / store |
| `mtval` | `0x343` | `0` | Read-only 0 |
| `mip` | `0x344` | `0` | MEIP (bit 11) = `interrupt_i`, MTIP (bit 7) = `timer_interrupt_i` (registered), read-only |
| `mhartid` | `0xF14` | `HARTID` | Read-only |

Debug CSRs (`DEBUG_ENABLE`, in debug mode only, otherwise read 0): `dcsr` (`0x7B0`, reset `0x40000003`: debugver 4, `ebreakm` (15), `stepie` (11), `cause` (8:6), `step` (2), prv 3), `dpc` (`0x7B1`), `dscratch0` (`0x7B2`). Trigger CSRs (`NB_TRIGGERS` > 0, also in M-mode): `tselect` (`0x7A0`), `tdata1` (`0x7A1`, mcontrol6, reset `0x60000000`), `tdata2` (`0x7A2`), `tdata3` (`0x7A3`, 0), `tinfo` (`0x7A4`).

## Programmer's Guide

Build programs with `-march=rv32i_zicsr -mabi=ilp32`, or `-march=rv32e_zicsr -mabi=ilp32e` for an `RV32E` core (no M, no C extension), freestanding, with a `start.S` that sets the stack pointer and a `link.ld` for the memory map of the SoC (examples: [esw/testcase/](esw/testcase/), the templates of `rvcc_gen`). The data accesses of `sbi_WardRV_fsm` go to the SBI bus, byte by byte (by `dmem2sbi`, or by the core itself with `ALU_WIDTH = 8`): software sees the registers of the Asylum peripherals at their SBI addresses.

### Example: count external interrupts

```c
#include <stdint.h>

// Machine CSRs of WardRV (mstatus.MIE = bit 3, mie.MEIE = bit 11)
#define MSTATUS_MIE  (1u << 3)
#define MIE_MEIE     (1u << 11)

#define csr_read(csr)       ({ uint32_t v; __asm__ volatile ("csrr %0, " #csr : "=r"(v)); v; })
#define csr_write(csr, v)   __asm__ volatile ("csrw " #csr ", %0" :: "r"(v))
#define csr_set(csr, v)     __asm__ volatile ("csrs " #csr ", %0" :: "r"(v))
#define csr_clear(csr, v)   __asm__ volatile ("csrc " #csr ", %0" :: "r"(v))

volatile uint32_t nb_irq;

// Trap handler : the only trap without EBREAK_EXCEPTION is the external
// interrupt (mcause = 0x8000000B). The source (meip_i) must be cleared here,
// for example in the interrupt controller, before mret.
__attribute__((interrupt("machine"), aligned(4)))
void trap_handler(void)
{
  if (csr_read(mcause) == 0x8000000Bu)
    nb_irq++;
}

int main(void)
{
  csr_write(mtvec, (uint32_t)&trap_handler);  // direct mode (MODE is read-only 0)
  csr_set  (mie,     MIE_MEIE);               // enable the external interrupt
  csr_set  (mstatus, MSTATUS_MIE);            // enable the interrupts

  while (nb_irq < 3)
    ;

  csr_clear(mstatus, MSTATUS_MIE);
  return 0;
}
```

Compiles with `riscv64-unknown-elf-gcc -march=rv32i_zicsr -mabi=ilp32 -O2 -ffreestanding -Wall -Wextra -c` (toolchain of the asylum-env image). `interrupt_i` is a level: the handler must clear the source before `mret`, else the trap is taken again at once. [esw/irq/irq.S](esw/irq/irq.S) shows the same in assembly, with the corner cases of the interrupt enables.

## Design Verification

### Testbenches

| Directory | DUT | Description |
|-----------|-----|-------------|
| [sim/wardrv/](sim/wardrv/) | `WardRV_fsm` | `tb_WardRV` runs a firmware (`FIRMWARE_FILE`: hex, one word per line, `@<byte address>` to move) from a memory answering one cycle after each request; the memory covers the 32-bit address space, its pages are allocated by their first write, a word never written reads 0, or NOP as an instruction (the sparse program files skip the runs of NOP that a test may run through) ([tb_WardRV_mem_pkg](sim/common/tb_WardRV_mem_pkg.vhd)). `TEST_ENV = "ACT3"` (default): memory at `0x80000000`, the program writes `tohost` (`0x80200000`): 1 = TEST PASSED; with `SIGNATURE_FILE` and `GOLDEN_FILE`, the signature area is dumped and compared word by word with the reference (`TB_ERROR` on the first mismatch); timeout 500 µs (`x 32 / ALU_WIDTH`). `TEST_ENV = "ACT3_RV32E"`: the same with `tohost` at `0x81000000`. `TEST_ENV = "ACT4"`: program at `0x00004000`, console at `0x10000000`, PASS / FAIL written at `0x20000000`; timeout 10 ms (`x 32 / ALU_WIDTH`). `TEST_ENV = "BENCH"` (benchmarks of [esw/bench](esw/bench)): program at `0x80000000`, the console and PASS / FAIL of ACT4, counters read at `0x80300008` (clock cycles) and `0x8030000C` (instructions retired: `debug_o.instret` of the core), latched by the read of byte 0; a console line with `ERROR` fails the test (but the 10 s rule of CoreMark); timeout 200 ms (`x 32 / ALU_WIDTH`). A store at `0x80300000` (`0x80300004`) drives `meip_i` (`mtip_i`) from the next instruction fetch. The special words (`tohost`, PASS / FAIL, `meip_i`, `mtip_i`) also accept a store byte by byte (`ALU_WIDTH = 8`): they act on its last byte (byte 0 for `meip_i` and `mtip_i`). |
| [sim/dbg_jtag/](sim/dbg_jtag/) | `WardRV_dbg_jtag` | JTAG BFM, fake Debug Module (128 registers), monitors of TDO (changes on the falling edge of TCK only) and of the Capture-IR value, clk period `CLK_PERIOD_NS` |
| [sim/dbg_dm/](sim/dbg_dm/) | `WardRV_dbg_dm` (SBA, `PROGBUF_SIZE` 2 or 0, `AARPOSTINCREMENT_ENABLE`) | The sequencer is the debugger (DMI) and the hart (debug memory accesses, abstract programs checked against the GNU as encodings); SBA memory with a wait state |
| [sim/dbg_system/](sim/dbg_system/) | `WardRV_fsm` (2 triggers) + `WardRV_debug` | System test: a debugger on the JTAG port, the core runs [esw/debug/debug_fw.S](esw/debug/debug_fw.S) (loaded again by each reset pulse) |
| [sim/openocd/](sim/openocd/) | `WardRV_fsm` + `WardRV_debug` | OpenOCD + GDB co-simulation, see below |
| [sim/pkg/](sim/pkg/) | functions of `WardRV_pkg` | `tb_pkg`, no DUT, scenarios chosen by `TESTS_LIST`: `vote` (96 checks), two values with every bit of every field different, the three copies equal then each copy in turn different from the two others in every field, for both values: the 8 cases of a majority of three bits on every bit of every field of the four records |
| [sim/bridge/](sim/bridge/) | `imem2sbi` + `sbi_ram` | Two instances (`sbi_ram` with asynchronous and synchronous read): the RAM is filled through SBI, then the bridge fetches aligned, unaligned and out-of-range words; `cs` of the bridge must equal `re` |

The JTAG testbenches drive the debug unit with the JTAG BFM `jtag_bfm_pkg` of [asylum-verification-uvvm](https://github.com/deuskane/asylum-verification-uvvm) (TDO tri-stated by `tdo_en`, as at the pad): TRST* pulse alone (`jtag_trst`), scans, and the monitor `jtag_ir_capture_monitor`, which checks the full Capture-IR value `00001` of every IR scan (`jtag_write_ir` checks its two LSBs `01`). Shared code in [sim/common/](sim/common/): `WardRV_vips` (reset pulses; the configuration of the JTAG BFM, TCK 50 ns and 5-bit IR, without TRST* for `jtag_reset` by TMS only and with TRST* for `jtag_trst`; the DTM procedures with the busy retry of a debugger, nothing of the JTAG protocol itself) and `tb_WardRV_pkg` (memory model, hex loading, signature dump and comparison).

### Architecture tests

The RISC-V architecture tests ([riscv-arch-test](https://github.com/riscv/riscv-arch-test)), one `sim_compliance_*` target and one CI job per test, all passing:

| Suite | Targets | Tests | Check |
|-------|---------|-------|-------|
| ACT3 RV32I (riscv-arch-test 3.10.0, `rv32i_m/I`) | `sim_compliance_act3_<test>` | 39 | `tohost = 1` and signature identical to the Sail reference model |
| ACT3 RV32E (riscv-arch-test 3.10.0, `rv32e_m/E`) | `sim_compliance_act3e_<test>` | 37 | the same, core with `RV32E`, signatures of Sail with `base.E` |
| ACT3 M (riscv-arch-test 3.10.0, `rv32i_m/M`) | `sim_m_act3m_<test>`, `sim_zmmul_act3m_<test>` | 8, 4 | the same, core with `M` (the 8 tests), with `ZMMUL` (the 4 multiplications), signatures of Sail with the M extension; also with `ALU_WIDTH = 8` (`sim_alu8_m_act3m_<test>`, `sim_alu8_zmmul_act3m_<test>`) |
| ACT3 C (riscv-arch-test 3.10.0, `rv32i_m/C`) | `sim_c_act3c_<test>` | 28 | the same, core with `C`, signatures of Sail with Zca; the Zcb tests and `cebreak-01` (breakpoint exception) are not built; also with `ALU_WIDTH = 8` (`sim_alu8_c_act3c_<test>`) |
| ACT4 RV32I (riscv-arch-test 4.1.0) | `sim_compliance_act4_i_<instruction>_00` | 39 | self-checking program, PASS written at `0x20000000` |
| ACT4 RV32E (riscv-arch-test 4.1.0, `rv32e/E`) | `sim_compliance_act4e_<instruction>_00` | 39 | the same, core with `RV32E`, expected values of Sail with `base.E` |
| ACT4 Zicsr (riscv-arch-test 4.1.0) | `sim_compliance_act4_zicsr_<instruction>_00` | 6 | self-checking program |
| ACT4 M (riscv-arch-test 4.1.0, `rv32i/M`, `rv32i/Zmmul`) | `sim_m_act4_m_<instruction>_00`, `sim_zmmul_act4_zmmul_<instruction>_00` | 8, 4 | the same, core with `M` (the 8 tests of M), with `ZMMUL` (the 4 tests of Zmmul), expected values of Sail with the M extension; also with `ALU_WIDTH = 8` (`sim_alu8_m_act4_m_<instruction>_00`, `sim_alu8_zmmul_act4_zmmul_<instruction>_00`) |
| ACT4 C (riscv-arch-test 4.1.0, `rv32i/Zca`, `rv32i/Zicsr`) | `sim_c_act4_zca_<instruction>_00`, `sim_c_act4_zicsr_<instruction>_00` | 26, 6 | the same, core with `C`, expected values of Sail with Zca: the 26 tests of Zca (also with `ALU_WIDTH = 8`, `sim_alu8_c_act4_zca_<instruction>_00`) and the 6 tests of Zicsr, which differ from those of a core without C (they write `mepc`, whose bit 1 is writable with C); the `MisalignZca` tests need a core that makes the misaligned accesses and are not built |

The RV32I and RV32E suites (154 tests) were also run once, outside the CI, on cores without Zicsr: they all pass (they use no CSR). Every suite and `sim_basic` (161 tests) also passes with each `SHIFT_STEP` (1, 2, 4, 8, 16, 32), and with `ALU_WIDTH = 8` (`SHIFT_STEP` 8, 4 and 1); in the CI, the `sim_shift1_*` targets cover `SHIFT_STEP = 1`, the `sim_alu8_*` targets `ALU_WIDTH = 8`.

The M suite of ACT3 is built by `make full EXT=m` in [esw/compliance_act3](esw/compliance_act3/) (results in `benchs_m`), the C suite by `make full EXT=c` (results in `benchs_c`, sparse files as RV32E). The same commands in [esw/compliance_act4](esw/compliance_act4/) build the M and C suites of ACT4 (`benchs_m`, `benchs_c`: sparse files without `.lst`, 10 MB), each from a copy of the configuration of the core with the extension added for UDB and Sail.

The programs of the RV32E suites (`make full BASE=rv32e` in each directory, results in `benchs_rv32e`, 10 MB) are sparse files: [bin2hex_sparse.py](esw/bin2hex_sparse.py) skips the long runs of 0 and `nop` that are never executed, with a line `@<byte address>` before the next word. `jal-01` of ACT3 (jumps of 1 MB: 15 MB of filler for 1205 useful words) is the only test that checks the high bits of the JAL offset on an `RV32E` core. ACT4 4.1.0 does not fully support the base E: the [Makefile](esw/compliance_act4/Makefile) validates the configuration with the base I, then selects the tests of `rv32e/E`, and corrects the failure report of the tests, which uses `x16` to `x31`.

The programs and reference signatures are committed in `esw/compliance_act3/benchs` and `esw/compliance_act4/benchs`: a simulation needs neither a toolchain nor Sail. `make full` in [esw/compliance_act3](esw/compliance_act3/) or [esw/compliance_act4](esw/compliance_act4/) downloads the pinned tools (xPack GCC, Sail 0.13.1, riscv-arch-test) and rebuilds them, byte identical; their `docker/` directory builds an Ubuntu 24.04 image with these tools for a generation without network.

### Firmware tests

| Target | Firmware | Description |
|--------|----------|-------------|
| `sim_basic` | [esw/testcase/](esw/testcase/) (`start.S`, `main.c`) | Arithmetic, shifts, comparisons, immediates, loads / stores of every width in C, `tohost` = 1 or the failing check |
| `sim_rv32i_regfile`, `sim_rv32e_regfile` | [esw/regfile/regfile.S](esw/regfile/regfile.S) | Every register of the base (`x1` to `x31`, or `x1` to `x15` with `RV32E`) holds its own value at the same time, then its complement; `x0`; `misa` read-only |
| `sim_rv32e_basic` | [esw/testcase/](esw/testcase/) | The program of `sim_basic` compiled for `rv32e` / `ilp32e`, on an `RV32E` core |
| `sim_nozicsr_csr` | [esw/nozicsr/nozicsr.S](esw/nozicsr/nozicsr.S) | Core without Zicsr: the six CSR instructions, MRET and ECALL do not change `rd` nor the program flow, `meip_i` and `mtip_i` pending are ignored |
| `sim_irq` | [esw/irq/irq.S](esw/irq/irq.S) | `meip_i` pending during `csrci mstatus` / `csrc mie` (no trap) and during `csrsi mstatus` / `csrs mie` (trap right after: `mepc`, `mcause`, `mstatus.MPIE`), `mtvec.MODE` read back as 0, `mret` with `MPIE = 0`, `mstatus` / `mie` / `mtval` written with all ones read back only their implemented bits |
| `sim_irq_mret` | [esw/irq_mret/irq_mret.S](esw/irq_mret/irq_mret.S) | `meip_i` pending during `mret` with `MPIE = 1` (`MIE = 0` before it: no trap): trap right after the `mret`, before the instruction at its target (`mepc` = target, `mcause`, `mstatus.MPIE = 1`, `MIE = 0`) |
| `sim_ecall` | [esw/ecall/ecall.S](esw/ecall/ecall.S) | `ecall` with `mstatus.MIE` = 1 and 0: one trap each (not masked), `mcause` = 11, `mepc` = address of the `ecall`, `mstatus` in the handler and after `mret`, return after the `ecall` (`mepc + 4`), `mtval` = 0 |
| `sim_mtip` | [esw/mtip/mtip.S](esw/mtip/mtip.S) | `mtip_i` pending with `mie.MTIE` = 0: no trap, `mip.MTIP` = 1; `csrs mie, MTIE`: trap right after (`mcause = 0x80000007`, `mepc`); `meip_i` and `mtip_i` pending together: external first, then the timer; `mie` written with all ones reads back MEIE and MTIE |
| `sim_bench_dhrystone` | [esw/bench/dhrystone](esw/bench/dhrystone) | Dhrystone 2.1, 100 runs: cycles, instructions, DMIPS/MHz (see [Performance](#performance)), final values checked |
| `sim_bench_coremark` | [esw/bench/coremark](esw/bench/coremark) | CoreMark, 1 iteration: cycles, instructions, CoreMark/MHz, CRCs checked |
| `sim_zmmul_bench_dhrystone`, `sim_zmmul_bench_coremark`, `sim_m_bench_dhrystone`, `sim_m_bench_coremark`, `sim_c_bench_*`, `sim_m_c_bench_*` | [esw/bench](esw/bench) | The same programs compiled for `rv32i_zmmul` (core with `ZMMUL`), for `rv32im` (core with `M`), for `rv32ic` (core with `C`) and for `rv32imc` (core with `M` and `C`); `sim_alu8_zmmul_bench_*`, `sim_alu8_m_bench_*`, `sim_alu8_c_bench_*`, `sim_alu8_m_c_bench_*` with `ALU_WIDTH = 8` |
| `sim_illegal` | [esw/illegal/illegal.S](esw/illegal/illegal.S) | One trap each (`mcause` = 2, `mepc`): the word 0, MUL, a compressed instruction, SLLI with `shamt(5)`, SLL with funct7 = 0100000, LD, SD, branch funct3 = 010, FENCE.I, SYSTEM funct3 = 100, read of `mcycle` (`rd` not written), write of `mhartid`, DRET out of debug mode, SRET, ECALL with `rd` /= 0; no trap: FENCE, WFI, `mvendorid` / `marchid` / `mimpid` / `mstatush` read 0, read of `mhartid` without write; `mtval` = 0 |
| `sim_zmmul` | [esw/zmmul/zmmul.S](esw/zmmul/zmmul.S) | Core with `ZMMUL`: MUL, MULH, MULHSU, MULHU of limit values (`-2^31 x -2^31`, `-1 x 0xFFFFFFFF` ...), `rd` = `rs1` = `rs2`, `rd` = `x0`, dependent products; DIV, DIVU, REM, REMU are illegal (`mcause` = 2, `rd` not written); `misa.M` = 0 |
| `sim_m` | [esw/m/m.S](esw/m/m.S) | Core with `M`: DIV and REM of the 4 combinations of signs, DIVU / REMU with bit 31 set, division by zero, overflow `-2^31 / -1`, divisor `-2^31`, `rd` = `rs1` = `rs2`, `rd` = `x0`, a division right after a multiplication; `misa.M` = 1 |
| `sim_c` | [esw/c/c.S](esw/c/c.S) | Core with `C`, the cases of the fetch: compressed and 32-bit instructions on every alignment (32-bit instructions across two words, from the buffer), jumps (JAL, C.J) and taken branches (BEQ, C.BEQZ, C.BNEZ) to a compressed or a 32-bit instruction on an upper half, a branch on an upper half, links of C.JAL / C.JALR (`pc + 2`) and of JAL / JALR on an upper half (`pc + 4`), JALR to a target with bits 1..0 = 11 (no exception), a loop of compressed instructions, ECALL on an upper half (`mepc`), 20 reserved or foreign compressed encodings on both halves (illegal, `mepc`), an interrupt during a sequence of compressed and 32-bit instructions (each one executed once), MRET to a 32-bit instruction on an upper half, `misa.C`, `mepc(1)` writable; `sim_alu8_c` with `ALU_WIDTH = 8` |
| `sim_misalign` | [esw/misalign/misalign.S](esw/misalign/misalign.S) | LH / LHU / LW misaligned (`mcause` = 4, `rd` not written), SH / SW (`mcause` = 6, memory not written), JALR target bit 1, JAL and taken branch with an offset of 6 (`mcause` = 0, `rd` not written); no trap: byte accesses, LH / SH at +2, JALR target bit 0 (cleared), branch with an offset of 6 not taken |
| `sim_rf1_basic`, `sim_rf1_irq`, `sim_rf1_misalign`, `sim_rf1_m`, `sim_rf1_c`, `sim_rf1_bench_dhrystone`, `sim_rf1_bench_coremark` | the programs of `sim_basic`, `sim_irq`, `sim_misalign`, `sim_m`, `sim_c` and the benchmarks | Core with `RF_READ_PORTS = 1`: `rs2` read in `S_RS2`; `sim_alu8_rf1_basic` with `ALU_WIDTH = 8` (`rs2` read in `S_PC_SEQ`) |

The firmwares are built by the `Makefile` of their directory with the RISC-V toolchain; the `.hex` / `.lst` are committed.

### Scenarios of the debug testbenches (`TESTS_LIST`)

The scenarios are chosen at run time with the generic `TESTS_LIST`: names separated by `,` without space, a name may be repeated. The sequencer first checks every name (an unknown name, or a scenario that does not apply to the generics, is a `TB_ERROR` before any scenario runs), then for each scenario drives a reset pulse (and TRST*), logs `TEST <i>/<N> : <name>` and runs it: each scenario starts from reset. The empty list (default) only compiles and elaborates the testbench. One package per scenario (`<tb>_<name>_pkg`), shared helpers in `<tb>_bfm_pkg`, names and dispatch in `<tb>_tests_pkg`. Checks are the `=> OK` lines of the log of each scenario.

`tb_WardRV_dbg_jtag` (`sim_dbg_jtag_<name>`, clk 10 ns, TCK 50 ns):

| Name | Checks | Description |
|------|--------|-------------|
| `reset` | 3 | After TRST*: IDCODE selected, `dtmcs` (idle 5, abits 7, version 1) |
| `tap` | 9 | Test-Logic-Reset (TRST*, 5 x TMS = 1), Capture-IR, IDCODE, BYPASS and undecoded opcodes |
| `dmi` | 25 | DMI writes and reads of the fake Debug Module through the CDC, one DMI request per access |
| `busy` | 24 | Scans too close to each other: sticky busy status, request ignored, `dmireset` and `dmihardreset` |

`sim_dbg_jtag_slow_dmi` runs `dmi` with a clk 40 times slower than TCK (busy retries, requests at the end of the handshake): 101 checks (the number of retries depends on the clock phase).

`tb_WardRV_dbg_dm` (`sim_dbg_dm_<name>`, program buffer of 2 words):

| Name | Checks | Description |
|------|--------|-------------|
| `reset` | 7 | After reset: `dmcontrol`, `dmstatus`, `abstractcs`, `sbcs`, `hartinfo`, `haltsum0` |
| `dmcontrol` | 12 | `dmactive`, `ackhavereset`, `ndmreset`, `dmactive` = 0 resets the Debug Module |
| `halt_resume` | 20 | `haltreq`, HALTED, `resumereq`, RESUMING, `resumeack` |
| `abstract` | 100 | Programs of GPR / CSR reads and writes, `postexec` and the program buffer with its implicit `ebreak`, data registers |
| `cmderr` | 31 | `cmderr`: not supported, exception, halt / resume, busy, W1C |
| `autoexec` | 68 | `abstractauto` on data and program buffer accesses |
| `resethaltreq` | 7 | `setresethaltreq` / `clrresethaltreq`, hart reset (`havereset`, `unavail`) |
| `sba` | 29 | System Bus Access 8 / 16 / 32 bits, autoincrement, `sbreadonaddr`, `sbreadondata`, `sberror`, `sbbusyerror` |
| `progbuf0` | 25 | Configuration `sim_dbg_dm_progbuf0` (`PROGBUF_SIZE = 0`): `progbufsize` 0, `postexec` not supported, register access |
| `postincrement` | 86 | Configuration `sim_dbg_dm_postincrement` (`AARPOSTINCREMENT_ENABLE`): `aarpostincrement` with `abstractauto` |
| `byte` | 19 | Byte writes of the hart (a core with a narrow ALU writes a word byte by byte): HALTED and RESUMING act on byte 0 only, the data registers keep the bytes not enabled |
| `exception` | 17 | EXCEPTION written by the hart during a command: end of the command, `cmderr` 3, still halted; the next command runs |
| `rv32e` | 22 | Configuration `sim_dbg_dm_rv32e` (`RV32E`): commands on `x16` and `x31` fail (`cmderr` 3), `x15` is accessible |

`tb_WardRV_debug` (`sim_dbg_system_<name>`, system test):

| Name | Checks | Description |
|------|--------|-------------|
| `reset` | 13 | After reset the core runs its firmware (`allrunning`, counter in memory), Debug Module idle |
| `halt_resume` | 96 | `haltreq` (cause 3, `dpc` in the loop), resume; `dpc` is the next instruction (counter of the firmware in memory = `t0 - 1` only when `dpc` is its store) |
| `registers` | 114 | GPR / CSR access with abstract commands, `dpc` write |
| `cmderr` | 23 | Register that does not exist, command while running |
| `progbuf` | 66 | Memory read / write through the program buffer |
| `step` | 196 | `dcsr.step` (cause 4, `dpc` of each instruction) |
| `ebreak` | 91 | `ebreak` with `dcsr.ebreakm` (cause 1), NOP without |
| `trigger_execute` | 168 | `tselect` / `tinfo` / `tdata1` WARL (no range, no chain), execute trigger (cause 2, instruction not executed) |
| `trigger_store` | 50 | Store trigger (cause 2, `dpc` of the store) |
| `trigger_load` | 50 | Load trigger (cause 2, `dpc` of the load) |
| `resethaltreq` | 123 | `ndmreset` with `resethaltreq` (cause 5) and with `haltreq` (cause 3), `dpc` = reset address |
| `interrupt` | 132 | Interrupt pending in debug mode, step with and without `dcsr.stepie` |
| `trigger_ge` | 55 | `TRIGGER_RANGE_ENABLE`: execute trigger, match `>=` (fires on pc = `tdata2`) |
| `trigger_lt` | 55 | `TRIGGER_RANGE_ENABLE`: execute trigger, match `<` (not on pc = `tdata2`) |
| `trigger_range_execute` | 156 | `TRIGGER_RANGE_ENABLE`: range of pc [A, B) with two chained triggers, chain WARL, chain of M-mode triggers |
| `trigger_range_store` | 101 | `TRIGGER_RANGE_ENABLE`: range of store addresses [A, B) |
| `exc_ebreak` | 116 | `EBREAK_EXCEPTION`: `ebreak` without `dcsr.ebreakm` traps (`mcause` 3), with it enters debug mode |
| `exc_trigger` | 78 | `EBREAK_EXCEPTION`: trigger of M-mode (`dmode` 0) raises a breakpoint exception |
| `trigger_illegal` | 92 | Load trigger at the address of an illegal `ld` (RV32): no debug mode entry, illegal instruction exception (`mcause` 2, `mepc` = the `ld`) |
| `exception` | 166 | Exceptions in debug mode (illegal `funct7`, CSR that does not exist, `ld`, misaligned `lw` / `sw` in the program buffer; read / write of a CSR that does not exist by an abstract command): `cmderr` 3, `a5` and the memory unchanged, `s0` kept; also with `ALU_WIDTH = 8` (`sim_dbg_system_alu8_exception`) |

### OpenOCD + GDB co-simulation

GDB -> OpenOCD (riscv target, `remote_bitbang` adapter) -> TCP -> OpenOCD co-simulation kit `asylum:verification:openocd` of [asylum-verification-uvvm](https://github.com/deuskane/asylum-verification-uvvm) in PIN mode: its testbench entity `rbb_jtag` calls the remote_bitbang server `rbb_server.c` at each clock cycle through GHDL VHPIDIRECT and drives the JTAG pins of `tb_WardRV_openocd`, TCK = clk / 2. The hooks of the targets build `librbb.so` (`rbb/cosim.sh build` of the kit) and the firmware [esw/openocd/](esw/openocd/) (`make -C openocd/fw`) in `pre_build`, start OpenOCD ([wardrv.cfg](sim/openocd/wardrv.cfg), port 9824) and GDB ([scenario.py](sim/openocd/scenario.py)) in the background (`rbb/cosim.sh start`, `pre_run`), then print the logs and fail unless the scenario printed `SCENARIO PASS` (`rbb/cosim.sh check`, `post_run`). The scenario reads the debug options of the testbench (`cosim.cfg`), uses every feature present and checks that every absent one fails with an error (with `C`, OpenOCD 0.12 does not find the address of a watchpoint hit by a compressed store: the scenario checks the trigger only) (see the table of [Debug unit](#debug-unit)). Needs `gcc`, `openocd` and `gdb-multiarch` (in the asylum-env image). The base `dbg_openocd` cannot run alone (it has no configuration), so it is named without `sim_`.

The generic part of the scenario is [sim/openocd/gdb_lib.py](sim/openocd/gdb_lib.py): `check` (one `ok` / `ERROR` line), `run` / `fails` (GDB commands), `u32`, `flush`, `monitor_value`, `mdw` (OpenOCD commands), `connect`, `halt`, `resume`, `stop_at`, `cause` (`dcsr.cause`) and `main` (runs the steps, prints `SCENARIO PASS` / `SCENARIO FAIL`). The default target of the core copies it to `openocd/gdb_lib.py` of the work root: the co-simulation of a core that depends on WardRV (for example PicoSoC) imports it from its own GDB script in `openocd/`, without a copy:

```python
import os
import sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from   gdb_lib import check, connect, halt, resume, u32, main

HARTID = 0x900DC0DE                              # HARTID generic of the hart (here tb_WardRV_openocd)

def step_halt_resume():
    connect()                                    # GDB port $GDB_PORT (3333): the hart halts
    halt()
    pc = u32("$pc")
    check(u32("$dpc") == pc, f"halted, pc 0x{pc:08X}")
    check(u32("$mhartid") == HARTID, f"mhartid = 0x{HARTID:08X}")
    resume()

main([step_halt_resume])
```

### Validation of the testbenches (mutants)

A campaign of RTL mutants (scratch copies of the RTL, never committed) checks that the tests detect faults: every check of the repository (the 84 architecture tests, `sim_basic`, `sim_irq` and each scenario of the debug testbenches) is run on each mutant. 49 mutants of the ALU, the decoder, the register file, the memory unit, the FSM, the CSRs and the debug unit: 46 are killed (most of the core mutants by the architecture tests, the trap and CSR ones by `sim_irq` and the debug scenarios, the debug ones by the debug scenarios), 3 survive:

- the branch decision latched again in WRITEBACK: equivalent (the register is not read before the next branch decision);
- the target of a jump with bit 1 not cleared: such a target is misaligned, a case the core does not handle (no exception) and no test uses;
- a debug memory window twice as large on the data side (`0xFFFF_F000`): no test accesses the memory just below the debug memory in debug mode.

### Targets

| Target | Toplevel | Description |
|--------|----------|-------------|
| `default` | `sbi_WardRV_fsm` | HDL fileset only |
| `sim` | `tb_WardRV` | Base of the firmware targets (do not run) |
| `sim_basic`, `sim_irq`, `sim_zmmul`, `sim_m` ... | `tb_WardRV` | Firmware tests (see [Firmware tests](#firmware-tests)) |
| `sim_zmmul_act3m_<test>` (4), `sim_m_act3m_<test>` (8), `sim_alu8_zmmul_act3m_<test>` (4), `sim_alu8_m_act3m_<test>` (8), `sim_alu8_zmmul`, `sim_alu8_m` | `tb_WardRV` | ACT3 M suite and the firmware tests of `ZMMUL` / `M`, also with `ALU_WIDTH = 8` |
| `sim_c_act3c_<test>` (28), `sim_alu8_c_act3c_<test>` (28), `sim_c`, `sim_alu8_c` | `tb_WardRV` | ACT3 C suite and the firmware test of `C`, also with `ALU_WIDTH = 8` |
| `sim_zmmul_act4_zmmul_<test>` (4), `sim_m_act4_m_<test>` (8), `sim_alu8_zmmul_act4_zmmul_<test>` (4), `sim_alu8_m_act4_m_<test>` (8) | `tb_WardRV` | ACT4 M suite, also with `ALU_WIDTH = 8` |
| `sim_c_act4_zca_<test>` (26), `sim_alu8_c_act4_zca_<test>` (26), `sim_c_act4_zicsr_<test>` (6) | `tb_WardRV` | ACT4 C suite (Zca also with `ALU_WIDTH = 8`, Zicsr of a core with `C`) |
| `sim_compliance_act3_<test>` (39), `sim_compliance_act3e_<test>` (37), `sim_compliance_act4_i_<test>` (39), `sim_compliance_act4e_<test>` (39), `sim_compliance_act4_zicsr_<test>` (6) | `tb_WardRV` | Architecture tests, one per target |
| `sim_rf1_basic`, `sim_rf1_irq`, `sim_rf1_misalign`, `sim_rf1_m`, `sim_rf1_c`, `sim_rf1_bench_dhrystone`, `sim_rf1_bench_coremark`, `sim_alu8_rf1_basic` | `tb_WardRV` | Firmware tests and benchmarks with `RF_READ_PORTS = 1`, also with `ALU_WIDTH = 8` |
| `sim_shift1_basic`, `sim_shift1_act4_i_<shift>_00` (6) | `tb_WardRV` | `sim_basic` and the six shift tests of ACT4 with `SHIFT_STEP = 1` |
| `sim_alu8_basic`, `sim_alu8_shift1_basic`, `sim_alu8_irq`, `sim_alu8_irq_mret`, `sim_alu8_ecall`, `sim_alu8_mtip`, `sim_alu8_illegal`, `sim_alu8_misalign`, `sim_alu8_bench_dhrystone`, `sim_alu8_bench_coremark`, `sim_alu8_act4_i_<instruction>_00` (21) | `tb_WardRV` | `sim_basic`, `sim_irq`, `sim_irq_mret`, `sim_ecall`, `sim_mtip`, `sim_illegal`, `sim_misalign`, `sim_bench_dhrystone`, `sim_bench_coremark` and the ACT4 tests of the operations that link the slices (`add`, `sub`, `slt`, `sltu`, `beq`, `bge`, `bltu`, `sll`, `srl`, `sra`, `jal`, `jalr`, `auipc`) and of the loads / stores (`lb`, `lbu`, `lh`, `lhu`, `lw`, `sb`, `sh`, `sw`: one request per byte) with `ALU_WIDTH = 8` |
| `sim_bridge_imem2sbi` | `tb_imem2sbi` | `imem2sbi` bridge (434 checks) |
| `sim_pkg_vote` | `tb_pkg` | `vote` of the four interface records of `WardRV_pkg` (96 checks) |
| `sim_dbg_jtag`, `sim_dbg_dm`, `sim_dbg_system` | `tb_WardRV_dbg_jtag`, `tb_WardRV_dbg_dm`, `tb_WardRV_debug` | Reference configurations of the debug testbenches: build and elaboration only (`TESTS_LIST` empty), base of the scenario targets and of the list runs |
| `sim_dbg_jtag_<name>`, `sim_dbg_dm_<name>`, `sim_dbg_system_<name>` | same | One target per scenario of the reference configuration |
| `sim_dbg_jtag_slow_dmi`; `sim_dbg_dm_progbuf0`, `_postincrement`, `_rv32e`; `sim_dbg_system_trigger_ge`, `_lt`, `_range_execute`, `_range_store`, `_exc_ebreak`, `_exc_trigger`, `_alu8_step`, `_alu8_registers`, `_alu8_exception` | same | Other configurations (clk period, `PROGBUF_SIZE = 0`, `AARPOSTINCREMENT_ENABLE`, `TRIGGER_RANGE_ENABLE`, `EBREAK_EXCEPTION`, `ALU_WIDTH = 8`), each with the scenario that needs it |
| `dbg_openocd` | `tb_WardRV_openocd` | Base of the co-simulation targets (do not run alone) |
| `sim_dbg_openocd_pb<0\|2>_sba<0\|1>_tr<0\|2>` (8), `sim_dbg_openocd_pb16_sba1_tr8`, `sim_dbg_openocd_rv32e`, `sim_dbg_openocd_c`, `sim_dbg_openocd_alu8` | `tb_WardRV_openocd` | OpenOCD + GDB co-simulation of a debug configuration: program buffer, SBA, triggers, RV32E, C (firmware `rv32ic`: GDB sets `c.ebreak` breakpoints, `dpc` and the steps on halfwords), ALU of 8 bits |
| `lint_ghdl` | `asylum.WardRV_wrapper` | GHDL `-Wall` analysis and elaboration of [syn/WardRV_wrapper.vhd](syn/WardRV_wrapper.vhd) |
| `lint_ghdl_synth_<config>` | `asylum.WardRV_wrapper` | `ghdl --synth` check (no latch, synthesizable) of 19 configurations: `default`, `rv32e`, `nozicsr` (RV32E without Zicsr), `zmmul`, `m`, `c`, `shift4` (`SHIFT_STEP = 4`), `alu8` (`ALU_WIDTH = 8`), `rf1` (`RF_READ_PORTS = 1`), `byte_addr`, `picosoc`, `ebreak_exception`, `debug`, `debug_pb0`, `debug_trig2`, `debug_sba`, `debug_full`, `debug_large`, `debug_max` |
| `syn_default`, `syn_rv32e`, `syn_nozicsr`, `syn_zmmul`, `syn_m`, `syn_c`, `syn_rf1`, `syn_alu8`, `syn_alu8_zmmul`, `syn_alu8_m`, `syn_alu8_c`, `syn_rv32e_nozicsr`, `syn_rv32e_nozicsr_shift1`, `syn_rv32e_nozicsr_alu8`, `syn_rv32e_nozicsr_alu8_rf1`, `syn_debug`, `syn_debug_max` | `asylum.WardRV_wrapper` | Synthesis with Yosys, sky130 and ECP5, area and maximum frequency (see [Resources](#resources)), generics of `lint_ghdl_synth_default`, `_debug`, `_debug_max` |

Every `sim_*`, `lint_*` and `syn_*` target is a job of the [GitHub CI](https://github.com/deuskane/asylum-processor-WardRV/actions/workflows/ci.yml), run in the [asylum-env](https://github.com/deuskane/asylum-ci) image (GHDL, FuseSoC, UVVM, Yosys, RISC-V toolchain, OpenOCD, gdb-multiarch). The `sim`, `lint` and `syn` badges count the passed and failed targets of the last run on `main`, the ACT badges the architecture tests of each suite ([.github/badges.json](.github/badges.json)).

### How to Run

From a clone of [asylum-project](https://github.com/deuskane/asylum-project) (GHDL and FuseSoC installed, or in the asylum-env image):

```bash
make help                                    # variables, rules and targets
make sim_basic                               # one target, log in log/
make sim_dbg_system_step                     # one scenario of the debug system test
make nonreg_sim                              # every sim_* target
make TARGETS_FILTER=^sim_compliance_act4 nonreg_sim
make nonreg_lint                             # every lint_* target
make nonreg_syn                              # every syn_* target (figures of Resources)
```

To run a list of scenarios, build the testbench once, then run the list without recompiling (same `--build-root` and `--no-export` as the Makefile; any generic of the target can be overridden after the VLNV):

```bash
make sim_dbg_system                          # build and elaboration (TESTS_LIST empty)
fusesoc --cores-root . run --build-root build --no-export --run --target sim_dbg_system asylum:processor:WardRV:1.8.15 --TESTS_LIST=halt_resume,step,halt_resume
fusesoc --cores-root . run --build-root build --no-export --run --target sim_dbg_system asylum:processor:WardRV:1.8.15 --TESTS_LIST=trigger_ge,trigger_lt --TRIGGER_RANGE_ENABLE=true
```

To add a scenario: a `tb_<tb>_<name>_pkg.vhd` with its procedure `run`, its name in `C_TESTS` and its case in `run_test` of the `tests_pkg`, the file in the `files_sim_debug` fileset and a `sim_dbg_<tb>_<name>` target in [WardRV.core](WardRV.core), then `make mk/targets.txt` and `make ci_generate`.

The debug targets do not write a waveform (long simulations): add `--fst=dut.fst` to the `run_options` of the target to get one. Outside the CI, GHDL writes `dut.fst` for the firmware targets, and the core writes its execution trace `exec_fsm.log`.

## Dependencies and Related IPs

| Core | Repository | Purpose |
|------|------------|---------|
| `asylum:utils:pkg` | [asylum-utils-pkg](https://github.com/deuskane/asylum-utils-pkg) | Common packages (`sbi_pkg`, `ft_pkg`, ...); the RTL needs >= 1.8.0 (`ft_pkg` TMR decoder of `vote`), the testbenches >= 1.10.0 (`string_pkg` lists of `TESTS_LIST`) |
| `asylum:component:ram` | [asylum-component-ram](https://github.com/deuskane/asylum-component-ram) | `ram_1r1w` of the register file (>= 1.4.0: `SIM_RANDOM_INIT`, a random content at power-on in simulation); `sbi_ram` of the bridge testbench |
| `asylum:target:techmap` | [asylum-target-techmap](https://github.com/deuskane/asylum-target-techmap) | `sync2dffrn` synchronizers of the debug unit (DMI CDC, hart reset) |
| `asylum:debug:jtag` | [asylum-debug-jtag](https://github.com/deuskane/asylum-debug-jtag) | TAP `jtag_tap` of the debug unit and the JTAG records of `jtag_pkg` (>= 1.0.0) |
| `asylum:utils:ghdl_synth` | [asylum-utils-generators](https://github.com/deuskane/asylum-utils-generators) | `ghdl --synth` check of the `lint_ghdl_synth_*` targets |
| `asylum:utils:yosys_synth` | [asylum-utils-generators](https://github.com/deuskane/asylum-utils-generators) | Yosys synthesis of the `syn_*` targets (area and maximum frequency, sky130 and ECP5) |
| `bitvis:verification:uvvm` | [UVVM](https://github.com/UVVM/UVVM) | Verification library of the testbenches |
| `asylum:verification:uvvm` | [asylum-verification-uvvm](https://github.com/deuskane/asylum-verification-uvvm) | JTAG BFM `jtag_bfm_pkg` of the debug testbenches (>= 1.1.0: `jtag_trst`, `jtag_ir_capture_monitor`) |
| `asylum:verification:openocd` | [asylum-verification-uvvm](https://github.com/deuskane/asylum-verification-uvvm) | OpenOCD co-simulation kit of the `sim_dbg_openocd_*` targets (>= 1.0.0: `rbb_jtag`, `rbb_server.c`, `cosim.sh`) |

Used by [asylum-soc-picosoc](https://github.com/deuskane/asylum-soc-picosoc) (with its programs built by `rvcc_gen` of [asylum-utils-generators](https://github.com/deuskane/asylum-utils-generators)). The other CPU of Asylum: [OpenBlaze8](https://github.com/deuskane/asylum-processor-OpenBlaze8). All the IPs: [asylum-project](https://github.com/deuskane/asylum-project).

## License

Apache License 2.0, see [LICENSE](LICENSE).

Exceptions: the architecture test programs in `esw/compliance_act3/benchs`, `esw/compliance_act4/benchs` and their `benchs_rv32e`, `benchs_m`, `benchs_c` (`.hex`, `.lst`, reference `.signature`) are built from [riscv-arch-test](https://github.com/riscv/riscv-arch-test) and keep the license of that project; [esw/compliance_act4/config/wardrv/wardrv.yaml](esw/compliance_act4/config/wardrv/wardrv.yaml) keeps its header (Apache-2.0 WITH SHL-2.1, 10xEngineers, Harvey Mudd College and Eclipse Foundation). They are only used by the architecture test targets (`sim_compliance_*`, `sim_*_act3*`, `sim_*_act4_*`) and are not part of the IP. The benchmarks keep their licenses too: the Dhrystone files of [esw/bench/dhrystone](esw/bench/dhrystone) and the `strcpy` / `strcmp` of `dhry_port.c` come from PicoRV32 (ISC, [COPYING.picorv32](esw/bench/dhrystone/COPYING.picorv32)), CoreMark ([esw/bench/coremark](esw/bench/coremark)) is under the Apache License 2.0 with the acceptable use agreement of EEMBC ([LICENSE.md](esw/bench/coremark/LICENSE.md)); used by the `sim_bench_*` targets only.
