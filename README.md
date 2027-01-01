<!-- README model: https://github.com/deuskane/asylum-project/blob/main/doc/readme-model.md -->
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
[![Privileged](https://img.shields.io/badge/privileged-machine%20mode-blue)](#machine-csrs)
[![Debug](https://img.shields.io/badge/debug-1.0%20(Sdext%2C%20Sdtrig)-blue)](doc/debug-unit.md)

[![ACT3 RV32I](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_rv32i.json)](sim/README.md#architecture-tests)
[![ACT3 RV32E](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_rv32e.json)](sim/README.md#architecture-tests)
[![ACT3 Zmmul](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_zmmul.json)](sim/README.md#architecture-tests)
[![ACT3 M](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_m.json)](sim/README.md#architecture-tests)
[![ACT3 C](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact3_c.json)](sim/README.md#architecture-tests)
[![ACT4 RV32I](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_rv32i.json)](sim/README.md#architecture-tests)
[![ACT4 RV32E](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_rv32e.json)](sim/README.md#architecture-tests)
[![ACT4 Zicsr](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_zicsr.json)](sim/README.md#architecture-tests)
[![ACT4 Zmmul](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_zmmul.json)](sim/README.md#architecture-tests)
[![ACT4 M](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_m.json)](sim/README.md#architecture-tests)
[![ACT4 C](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fdeuskane%2Fasylum-processor-WardRV%2Fbadges%2Fact4_c.json)](sim/README.md#architecture-tests)

# WardRV

**A small, readable 32-bit RISC-V processor in VHDL: one multi-cycle FSM around a single shared ALU, with optional extensions and an optional debug unit for GDB and OpenOCD.**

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

WardRV is a RISC-V processor for teaching and for small SoCs. It executes one instruction at a time: a finite state machine fetches it, computes with one shared ALU, and writes the result. Nothing is pipelined, so you can follow every signal cycle by cycle.

`sbi_WardRV_fsm` is the top level for a SoC. It reads the program from a ROM on its own port, and accesses the data on the 8-bit SBI bus, the simple bus of Asylum. `WardRV_debug` is an optional second unit: it connects GDB and OpenOCD to the core through JTAG.

## Features

- RV32I, or RV32E with 16 registers, in machine mode
- Optional extensions, one generic each: Zicsr, Zmmul, M, C (without floating point)
- External and timer interrupts, precise exceptions
- ALU of 32 or 8 bits, shifter of 1 to 32 bits per cycle: choose between speed and area
- Register file with one or two read ports
- Optional debug unit for 1 to 32 cores, RISC-V Debug Specification 1.0: halt, step, breakpoints, watchpoints, memory access while the core runs
- Verified with the RISC-V architecture tests (ACT3 and ACT4) and a co-simulation with OpenOCD and GDB

## Block Diagram

![Datapath of sbi_WardRV_fsm](doc/WardRV-Overview.png)

The timer interrupt, the multiplier and divider, and the debug unit are not drawn.

## Getting Started

Add `asylum:processor:WardRV` to the `depend` list of your core (FuseSoC setup: [using an Asylum IP](https://github.com/deuskane/asylum-project/blob/main/doc/using-an-ip.md)), then instantiate `sbi_WardRV_fsm`:

```vhdl
library asylum;
use     asylum.sbi_pkg.all;

  -- The address width of the bus is the one of these signals
  signal sbi_ini : sbi_ini_t(addr (SBI_ADDR_WIDTH-1 downto 0), wdata(SBI_DATA_WIDTH-1 downto 0));
  signal sbi_tgt : sbi_tgt_t(rdata(SBI_DATA_WIDTH-1 downto 0));

  ins_cpu : entity asylum.sbi_WardRV_fsm
    generic map
    ( RESET_ADDR        => x"00000000"
     ,IADDR_WIDTH       => 10             -- ROM of 1024 words
     ,IADDR_ALIGN_BITS  => 2              -- word address
    )
    port map
    ( clk_i             => clk
     ,cke_i             => '1'
     ,arstn_i           => arst_b
     ,ics_o             => rom_cs
     ,iaddr_o           => rom_addr       -- (9 downto 0)
     ,idata_i           => rom_data       -- (31 downto 0), one cycle after rom_cs
     ,sbi_ini_o         => sbi_ini
     ,sbi_tgt_i         => sbi_tgt
     ,interrupt_i       => it
     ,interrupt_ack_o   => open
     ,timer_interrupt_i => it_timer
    );
```

The ROM comes from your C program: see [Programmer's Guide](#programmers-guide).

## Hardware Interfaces

Top-level entity: **`sbi_WardRV_fsm`** ([hdl/fsm/sbi_WardRV_fsm.vhd](hdl/fsm/sbi_WardRV_fsm.vhd)).

| Group | Name | Direction | Type | Description |
|-------|------|-----------|------|-------------|
| Clock, reset | `clk_i` | in | std_logic | Clock, the only clock of the core |
| | `cke_i` | in | std_logic | `'0'`: the core ignores the instruction that arrives and requests it again. It does not stop the core. Tie it to `'1'` if you do not need it |
| | `arstn_i` | in | std_logic | Asynchronous reset, active low |
| Instruction | `ics_o` | out | std_logic | Instruction request: the memory reads the word at `iaddr_o` |
| | `iaddr_o` | out | std_logic_vector(IADDR_WIDTH-1 downto 0) | Instruction address, without the `IADDR_ALIGN_BITS` low bits |
| | `idata_i` | in | std_logic_vector(31 downto 0) | Instruction, one cycle after `ics_o` |
| Bus | `sbi_ini_o` | out | sbi_ini_t | SBI request, 8-bit data. The high bits of the 32-bit address that do not fit in your signal are dropped |
| | `sbi_tgt_i` | in | sbi_tgt_t | SBI response |
| Interrupt | `interrupt_i` | in | std_logic | External interrupt, active high, level |
| | `interrupt_ack_o` | out | std_logic | Not implemented, tied to `'0'` |
| | `timer_interrupt_i` | in | std_logic | Timer interrupt, active high, level. The timer is a peripheral of your SoC. Default `'0'` |
| Debug | `dbg_hart_req_i` | in | dbg_hart_req_t | Halt requests of `WardRV_debug`. Default: no request |
| | `dbg_mem_ini_o` | out | dmem_ini_t | Request to the debug memory of `WardRV_debug` |
| | `dbg_mem_tgt_i` | in | dmem_tgt_t | Response of the debug memory. Default: no response |

> [!IMPORTANT]
> Use a synchronous instruction memory (ROM with a registered output, block RAM): with `C`, an asynchronous one closes a combinational loop. The interrupts are not synchronized inside: they must be synchronous to `clk_i`. Hold them until the handler clears the source: a short pulse can be lost, or give the wrong `mcause`.

The debug unit `WardRV_debug` connects to the debug ports of a core with `DEBUG_ENABLE = true`. Its generics, its ports and the connection are in [doc/debug-unit.md](doc/debug-unit.md).

### WardRV_fsm: the core without bus bridge

`WardRV_fsm` ([hdl/fsm/WardRV_fsm.vhd](hdl/fsm/WardRV_fsm.vhd)) is the core alone, with 32-bit request / ready ports. It has the generics of `sbi_WardRV_fsm` but `IADDR_WIDTH` and `IADDR_ALIGN_BITS`. `VERBOSE` (default `true`, always `true` in `sbi_WardRV_fsm`) writes a trace of the execution to `exec_fsm.log`, in simulation only.

| Name | Direction | Description |
|------|-----------|-------------|
| `clk_i`, `arst_b_i` | in | Clock, asynchronous reset active low |
| `imem_ini_o`, `imem_tgt_i` | out, in | Instruction request (`valid`, `addr`) and answer (`ready`, `inst`), one cycle after the request or later |
| `dmem_ini_o`, `dmem_tgt_i` | out, in | Data request (`valid`, `addr`, `we`, `be`, `wdata`), held until `ready`, and answer (`ready`, `rdata`) |
| `meip_i`, `mtip_i` | in | External and timer interrupts |
| `dbg_hart_req_i`, `dbg_mem_ini_o`, `dbg_mem_tgt_i` | in, out, in | The debug ports above |
| `debug_o` | out | For a testbench: `instret` is `'1'` when an instruction retires, with its code `inst` and the flag `compressed` |

## Configuration

| Name | Type | Default | Description |
|------|------|---------|-------------|
| `HARTID` | std_logic_vector(31 downto 0) | `(others => '0')` | Value of the CSR `mhartid` |
| `RESET_ADDR` | std_logic_vector(31 downto 0) | `(others => '0')` | Address of the first instruction |
| `RV32E` | boolean | `false` | RV32E: 16 registers instead of 32 |
| `ZICSR` | boolean | `true` | Zicsr: CSRs, interrupts and exceptions. `false`: no trap. The CSR instructions, MRET and ECALL are NOPs, an illegal instruction or a misaligned access gives a wrong result |
| `ZMMUL` | boolean | `false` | Zmmul: multiplications |
| `M` | boolean | `false` | M: multiplications and divisions |
| `C` | boolean | `false` | C: compressed instructions |
| `ALU_WIDTH` | positive | `32` | Bits computed by the ALU per cycle, 8 or 32. 8: a smaller core, about 3 times more cycles |
| `SHIFT_STEP` | positive | `32` | Largest shift per pass of the ALU: 1, 2, 4, 8, 16 or 32, limited to `ALU_WIDTH` |
| `RF_READ_PORTS` | positive | `2` | Read ports of the register file, 1 or 2 |
| `IADDR_WIDTH` | natural | `32` | Width of `iaddr_o` |
| `IADDR_ALIGN_BITS` | natural | `0` | Low bits of the pc dropped on `iaddr_o`: 0 is a byte address, 2 a word address. `IADDR_WIDTH + IADDR_ALIGN_BITS` is at most 32 |
| `DEBUG_ENABLE` | boolean | `false` | Debug mode, for `WardRV_debug`. Needs `ZICSR` |
| `NB_TRIGGERS` | natural | `0` | Hardware breakpoints and watchpoints. Needs `DEBUG_ENABLE` |
| `EBREAK_EXCEPTION` | boolean | `false` | EBREAK raises a breakpoint exception instead of being a NOP. Needs `ZICSR` |
| `RESETHALTREQ_ENABLE` | boolean | `false` | The debugger can halt the core before its first instruction. Needs `DEBUG_ENABLE` |
| `TRIGGER_RANGE_ENABLE` | boolean | `false` | Triggers on a range of addresses. Needs `NB_TRIGGERS` |

## Resources

**SkyWater sky130, version 1.8.15**

| Rule | Description | Objective | Area (µm²) | kGE | Fmax (MHz) |
|---|---|---|---|---|---|
| `syn_default` | `sbi_WardRV_fsm` | speed<br>area | 72348<br>70433 | 19.27<br>18.76 | 169.5<br>116.1 |
| `syn_rv32e` | `sbi_WardRV_fsm`, `RV32E = true` | speed<br>area | 48687<br>45995 | 12.97<br>12.25 | 172.8<br>115.9 |
| `syn_zmmul` | `sbi_WardRV_fsm`, `ZMMUL = true` | speed<br>area | 75049<br>72779 | 19.99<br>19.39 | 165.4<br>137.7 |
| `syn_m` | `sbi_WardRV_fsm`, `M = true` | speed<br>area | 76575<br>74285 | 20.40<br>19.79 | 162.0<br>134.7 |
| `syn_c` | `sbi_WardRV_fsm`, `C = true` | speed<br>area | 75557<br>72681 | 20.13<br>19.36 | 174.5<br>114.5 |
| `syn_alu8` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8` | speed<br>area | 69311<br>66872 | 18.46<br>17.82 | 235.4<br>180.9 |
| `syn_alu8_zmmul` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8`, `ZMMUL = true` | speed<br>area | 72204<br>69946 | 19.24<br>18.63 | 228.9<br>173.5 |
| `syn_alu8_m` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8`, `M = true` | speed<br>area | 73544<br>71321 | 19.59<br>19.00 | 244.3<br>192.2 |
| `syn_alu8_c` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8`, `C = true` | speed<br>area | 72961<br>68904 | 19.44<br>18.36 | 229.7<br>166.9 |
| `syn_nozicsr` | `sbi_WardRV_fsm`, `ZICSR = false` | speed<br>area | 65300<br>64010 | 17.40<br>17.05 | 167.6<br>130.5 |
| `syn_rv32e_nozicsr` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false` | speed<br>area | 42019<br>40660 | 11.19<br>10.83 | 167.8<br>113.7 |
| `syn_rv32e_nozicsr_shift1` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false`, `SHIFT_STEP = 1` | speed<br>area | 40996<br>39703 | 10.92<br>10.58 | 173.9<br>135.2 |
| `syn_rv32e_nozicsr_alu8` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8` | speed<br>area | 39005<br>37734 | 10.39<br>10.05 | 254.3<br>197.8 |
| `syn_rf1` | `sbi_WardRV_fsm`, `RF_READ_PORTS = 1` | speed<br>area | 65449<br>64088 | 17.44<br>17.07 | 177.2<br>140.4 |
| `syn_rv32e_nozicsr_alu8_rf1` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8`, `RF_READ_PORTS = 1` | speed<br>area | 35446<br>34467 | 9.44<br>9.18 | 237.2<br>183.1 |
| `syn_debug` | `sbi_WardRV_fsm` and `WardRV_debug`, `DEBUG_ENABLE = true` | speed<br>area | 102657<br>97485 | 27.35<br>25.97 | 155.4<br>113.5 |
| `syn_debug_max` | `sbi_WardRV_fsm` and `WardRV_debug`, `DEBUG_ENABLE = true`, `NB_TRIGGERS = 8`, `PROGBUF_SIZE = 16`, `DATA_COUNT = 12`, every other debug option `true` | speed<br>area | 184738<br>174776 | 49.22<br>46.56 | 161.7<br>103.2 |

**Lattice ECP5, version 1.8.15**

| Rule | Description | Objective | LUT4 | FF | CCU2C | LUTRAM | MUX | BRAM | DSP | Fmax (MHz) |
|---|---|---|---|---|---|---|---|---|---|---|
| `syn_default` | `sbi_WardRV_fsm` | speed<br>area | 2184<br>1705 | 361<br>361 | 17<br>17 | 32<br>32 | 680<br>169 | 0<br>0 | 0<br>0 | 100.5<br>86.8 |
| `syn_rv32e` | `sbi_WardRV_fsm`, `RV32E = true` | speed<br>area | 2185<br>1636 | 360<br>360 | 17<br>17 | 16<br>16 | 721<br>128 | 0<br>0 | 0<br>0 | 97.9<br>91.4 |
| `syn_zmmul` | `sbi_WardRV_fsm`, `ZMMUL = true` | speed<br>area | 2400<br>1865 | 408<br>408 | 20<br>20 | 32<br>32 | 734<br>170 | 0<br>0 | 0<br>0 | 99.3<br>84.2 |
| `syn_m` | `sbi_WardRV_fsm`, `M = true` | speed<br>area | 2653<br>1980 | 415<br>415 | 20<br>20 | 32<br>32 | 888<br>206 | 0<br>0 | 0<br>0 | 90.7<br>84.9 |
| `syn_c` | `sbi_WardRV_fsm`, `C = true` | speed<br>area | 2779<br>2069 | 380<br>380 | 17<br>17 | 32<br>32 | 900<br>220 | 0<br>0 | 0<br>0 | 77.4<br>55.6 |
| `syn_alu8` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8` | speed<br>area | 1804<br>1435 | 364<br>364 | 10<br>10 | 32<br>32 | 505<br>138 | 0<br>0 | 0<br>0 | 78.2<br>60.4 |
| `syn_alu8_zmmul` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8`, `ZMMUL = true` | speed<br>area | 1954<br>1602 | 413<br>413 | 13<br>13 | 32<br>32 | 501<br>155 | 0<br>0 | 0<br>0 | 75.0<br>63.2 |
| `syn_alu8_m` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8`, `M = true` | speed<br>area | 2187<br>1686 | 420<br>420 | 13<br>13 | 32<br>32 | 635<br>175 | 0<br>0 | 0<br>0 | 72.8<br>62.8 |
| `syn_alu8_c` | `sbi_WardRV_fsm`, `ALU_WIDTH = 8`, `C = true` | speed<br>area | 2483<br>1796 | 383<br>383 | 25<br>25 | 32<br>32 | 875<br>179 | 0<br>0 | 0<br>0 | 72.0<br>54.4 |
| `syn_nozicsr` | `sbi_WardRV_fsm`, `ZICSR = false` | speed<br>area | 1756<br>1308 | 241<br>241 | 17<br>17 | 32<br>32 | 605<br>133 | 0<br>0 | 0<br>0 | 100.9<br>89.0 |
| `syn_rv32e_nozicsr` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false` | speed<br>area | 1726<br>1276 | 240<br>240 | 17<br>17 | 16<br>16 | 604<br>132 | 0<br>0 | 0<br>0 | 101.4<br>91.8 |
| `syn_rv32e_nozicsr_shift1` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false`, `SHIFT_STEP = 1` | speed<br>area | 1454<br>1114 | 246<br>246 | 20<br>20 | 16<br>16 | 449<br>97 | 0<br>0 | 0<br>0 | 116.0<br>98.7 |
| `syn_rv32e_nozicsr_alu8` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8` | speed<br>area | 1395<br>1005 | 243<br>243 | 10<br>10 | 16<br>16 | 480<br>99 | 0<br>0 | 0<br>0 | 75.7<br>59.9 |
| `syn_rf1` | `sbi_WardRV_fsm`, `RF_READ_PORTS = 1` | speed<br>area | 2222<br>1684 | 368<br>368 | 17<br>17 | 16<br>16 | 697<br>162 | 0<br>0 | 0<br>0 | 100.1<br>88.1 |
| `syn_rv32e_nozicsr_alu8_rf1` | `sbi_WardRV_fsm`, `RV32E = true`, `ZICSR = false`, `ALU_WIDTH = 8`, `RF_READ_PORTS = 1` | speed<br>area | 1424<br>1017 | 249<br>249 | 10<br>10 | 8<br>8 | 509<br>103 | 0<br>0 | 0<br>0 | 74.0<br>58.4 |
| `syn_debug` | `sbi_WardRV_fsm` and `WardRV_debug`, `DEBUG_ENABLE = true` | speed<br>area | 4515<br>3249 | 863<br>863 | 62<br>62 | 32<br>32 | 1645<br>302 | 0<br>0 | 0<br>0 | 82.4<br>64.5 |
| `syn_debug_max` | `sbi_WardRV_fsm` and `WardRV_debug`, `DEBUG_ENABLE = true`, `NB_TRIGGERS = 8`, `PROGBUF_SIZE = 16`, `DATA_COUNT = 12`, every other debug option `true` | speed<br>area | 8161<br>7843 | 2095<br>2095 | 359<br>359 | 32<br>32 | 975<br>579 | 0<br>0 | 0<br>0 | 50.6<br>38.5 |

[How the figures are measured](https://github.com/deuskane/asylum-project/blob/main/doc/resources.md). Every row has `IADDR_WIDTH = 30`, `IADDR_ALIGN_BITS = 2` and an SBI address of 8 bits.

- The register file is the largest part: about 60 % of `syn_default` in sky130, where it is made of flip-flops. `RV32E` halves it, and `RF_READ_PORTS = 1` removes one of its read multiplexers for 11 % more cycles.
- `ALU_WIDTH = 8` raises the maximum frequency in sky130 and lowers it on ECP5.
- `ZMMUL` and `M` stay small because they use the ALU: no other adder.

### Performance

The testbench runs `WardRV_fsm` alone and answers each request in the next cycle. With `ALU_WIDTH = 32`, a load or a store takes 5 cycles there, and 9 in `sbi_WardRV_fsm`: the scores of a SoC are lower. Compiler: GCC 13.2, `-march=rv32i_zicsr -mabi=ilp32 -O2` unless the row says otherwise.

**Version 1.8.15**

| Rule | Description | Benchmark | Score | Cycles per instruction |
|---|---|---|---|---|
| `sim_bench_dhrystone` | Default generics | Dhrystone 2.1 | 0.385 DMIPS/MHz | 3.67 |
| `sim_bench_coremark` | Default generics | CoreMark | 0.382 CoreMark/MHz | 3.45 |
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

- Without `ZMMUL` or `M`, a multiplication is a call to a software routine. CoreMark multiplies matrices: it gains 81 % with them. The timed part has no division, so both give the same figure.
- With `C`, the code is 14 to 20 % smaller, and the score 4 to 7 % lower with `ALU_WIDTH = 32`. The loss comes from the 32-bit instructions that cross two words.
- CoreMark runs one iteration in simulation, far less than the 10 s that EEMBC asks for: these figures are not official CoreMark scores.

## Theory of Operation

| File | Unit | Role |
|------|------|------|
| [hdl/fsm/sbi_WardRV_fsm.vhd](hdl/fsm/sbi_WardRV_fsm.vhd) | `sbi_WardRV_fsm` | Top level: core, instruction port and bus bridge |
| [hdl/fsm/WardRV_fsm.vhd](hdl/fsm/WardRV_fsm.vhd) | `WardRV_fsm` | Core: FSM, pc, datapath registers |
| `hdl/fsm/WardRV_fsm_fetch.vhd` | `WardRV_fsm_fetch` | Instruction request, instruction register, expansion of the compressed instructions |
| `hdl/fsm/WardRV_fsm_decode.vhd` | `WardRV_fsm_decode` | Decoder: its outputs are registers |
| `hdl/fsm/WardRV_fsm_regfile.vhd` | `WardRV_fsm_regfile` | Register file |
| `hdl/fsm/WardRV_fsm_alu.vhd` | `WardRV_fsm_alu` | ALU: one adder, one shifter |
| `hdl/fsm/WardRV_fsm_muldiv.vhd` | `WardRV_fsm_muldiv` | Multiplier and divider: drives the ALU, one bit per operation |
| `hdl/fsm/WardRV_fsm_memory.vhd` | `WardRV_fsm_memory` | Data request, byte enables, sign extension |
| `hdl/fsm/WardRV_fsm_csr.vhd` | `WardRV_fsm_csr` | CSRs, trap entry, MRET, interrupts |
| `hdl/fsm/WardRV_fsm_debug.vhd`, `WardRV_fsm_trigger.vhd`, `WardRV_fsm_debug_bus.vhd` | same names | Debug mode, triggers, access to the debug memory |
| [hdl/bridge/dmem2sbi.vhd](hdl/bridge/dmem2sbi.vhd) | `dmem2sbi` | 32-bit data request to SBI accesses, one per byte |
| [hdl/bridge/imem2sbi.vhd](hdl/bridge/imem2sbi.vhd) | `imem2sbi` | 32-bit instruction request to four SBI reads. Not used by `sbi_WardRV_fsm` |
| [hdl/debug/WardRV_debug.vhd](hdl/debug/WardRV_debug.vhd) | `WardRV_debug` | Debug unit: JTAG transport and Debug Module |
| `hdl/debug/WardRV_dbg_jtag.vhd`, `WardRV_dbg_dtm.vhd`, `WardRV_dbg_dmi_cdc.vhd` | same names | JTAG transport: TAP, registers, clock domain crossing |
| `hdl/debug/WardRV_dbg_dm.vhd`, `WardRV_dbg_dm_mem.vhd`, `WardRV_dbg_sba.vhd` | same names | Debug Module, debug memory, System Bus Access |
| `hdl/RV_pkg.vhd`, `WardRV_pkg.vhd`, `WardRV_stats_pkg.vhd`, `WardRV_decode_pkg.vhd`, `WardRV_debug_pkg.vhd`, `WardRV_dbg_rom_pkg.vhd` | packages | Encodings, interface records and their majority vote, statistics, decoder, debug constants, debug ROM |

[doc/microarchitecture.md](doc/microarchitecture.md) describes each state, the ALU, the multiplications and divisions, the fetch of the compressed instructions and the traps in detail.

### FSM

![FSM of WardRV_fsm](doc/WardRV-FSM.png)

Every state computes from registers and uses the ALU at most once. This keeps the paths short. `S_PC_SEQ` exists only with `ALU_WIDTH = 8`, `S_RS2` only with `RF_READ_PORTS = 1`, `S_DEBUG` only with `DEBUG_ENABLE`.

### Traps

- An interrupt is taken at the end of an instruction, when `mstatus.MIE` and its enable in `mie` are set. The external interrupt comes before the timer one.
- An exception abandons the instruction: no register, CSR nor memory is written. `mstatus.MIE` does not mask it.
- The entry writes `mepc` and `mcause`, copies `MIE` to `MPIE`, clears `MIE` and jumps to `mtvec`. MRET restores `MIE` and jumps to `mepc`.
- `mepc` is the next instruction for an interrupt, and the instruction itself for an exception.

## Instruction Set

| Extension | Version | Generic | Instructions |
|-----------|---------|---------|--------------|
| RV32I | 2.1 | default | All the base instructions. FENCE and WFI are NOPs. EBREAK is a NOP too, unless the debugger or `EBREAK_EXCEPTION` uses it |
| RV32E | 2.0 | `RV32E` | The same, with `x0` to `x15` |
| Zicsr | 2.0 | `ZICSR` | CSRRW, CSRRS, CSRRC, CSRRWI, CSRRSI, CSRRCI |
| Zmmul | 1.0 | `ZMMUL` or `M` | MUL, MULH, MULHSU, MULHU |
| M | 2.0 | `M` | Zmmul and DIV, DIVU, REM, REMU |
| C (Zca) | 1.0 | `C` | The compressed instructions of RV32, without floating point |
| Machine mode | | `ZICSR` | ECALL, MRET. No user nor supervisor mode |

- With `RV32E`, an instruction that names `x16` to `x31` does not trap: `x17` to `x31` are `x1` to `x15`, and `x16` is one more register. A simulation reports an error.
- FENCE.I (Zifencei) is not implemented: it is an illegal instruction.

### Machine CSRs

The bits that are not listed read 0 and ignore the writes.

| CSR | Address | Reset | Description |
|-----|---------|-------|-------------|
| `mstatus` | `0x300` | `0x00001800` | MIE (bit 3), MPIE (bit 7), MPP (bits 12..11) read-only 3 |
| `misa` | `0x301` | `0x40000100` | Read-only: I (bit 8), M (bit 12), C (bit 2). `RV32E`: E (bit 4) instead of I |
| `mie` | `0x304` | `0` | Enables: MEIE (bit 11, external), MTIE (bit 7, timer) |
| `mtvec` | `0x305` | `0` | Trap address, aligned on 4 bytes. Direct mode only |
| `mscratch` | `0x340` | `0` | For the software |
| `mepc` | `0x341` | `0` | Return address of MRET, aligned on 4 bytes (2 with `C`) |
| `mcause` | `0x342` | `0` | Interrupt (bit 31), code (bits 4..0) |
| `mtval` | `0x343` | `0` | Read-only 0 |
| `mip` | `0x344` | `0` | Read-only: MEIP (bit 11), MTIP (bit 7), the interrupt inputs one cycle later |
| `mhartid` | `0xF14` | `HARTID` | Read-only |

`mstatush`, `mvendorid`, `marchid`, `mimpid` and `mconfigptr` read 0. There are no counters (`mcycle`, `minstret`). A write to `misa`, `mtval`, `mip` or `mstatush` is ignored. A write to `mhartid`, `mvendorid`, `marchid`, `mimpid` or `mconfigptr`, or an access to another CSR, is an illegal instruction. The debug and trigger CSRs are in [doc/debug-unit.md](doc/debug-unit.md#debug-and-trigger-csrs).

| `mcause` | Trap |
|----------|------|
| `0x8000000B` | External interrupt |
| `0x80000007` | Timer interrupt |
| 0 | Misaligned target of a jump or of a taken branch. Never with `C` |
| 2 | Illegal instruction |
| 3 | Breakpoint, with `EBREAK_EXCEPTION` |
| 4, 6 | Misaligned load, misaligned store |
| 11 | ECALL |

There is no access fault: the data bus has no error signal.

### Cycles per instruction

With memories that answer at once. `P` is the number of passes of a shift, `ceil(n / SHIFT_STEP)` and at least 1. `K` is 33 to 36. `k` is the number of bytes of the access.

| Instruction | `ALU_WIDTH = 32` | `ALU_WIDTH = 8` |
|-------------|------------------|-----------------|
| ALU, jump | 3 | 9 |
| Branch, taken or not | 4 | 13 |
| CSR instruction, MRET | 4 | 10 |
| Shift of `n` bits | `2 + P` | `5 + 4P`, `SHIFT_STEP` limited to 8 |
| Load, store | 9 (4 for `WardRV_fsm` alone) | `8 + 2k` |
| Multiplication, division | `2 + K`: 35 to 38 | `5 + 4K`: 137 to 149 |
| Exception | 4 or 5 (breakpoint: 3) | 10, 11 or 14 (breakpoint: 9) |
| Interrupt, after an instruction | + 1 | + 1 |
| `RF_READ_PORTS = 1`, instruction that reads `rs2` | + 1 | + 0 |
| `C`, 32-bit instruction across two words | + 1, or + 2 after a jump | + 1, or + 2 after a jump |

## Programmer's Guide

1. Compile for the extensions of your core: `-march=rv32i_zicsr -mabi=ilp32`, with the extensions of your generics, for example `rv32imc_zicsr`. For `RV32E`: `-march=rv32e_zicsr -mabi=ilp32e`. Add `-ffreestanding`.
2. Link with a `start.S` that sets the stack pointer and clears `.bss`, and a `link.ld` that follows the memory map of your SoC. [esw/openocd/](esw/openocd/) is an example, with the program and the data in one RAM.
3. Write `mtvec` first. Then enable the source in `mie`, and `mstatus.MIE` last. [esw/irq/irq.S](esw/irq/irq.S) tests the corner cases of these enables.
4. In the handler, read `mcause`. For an interrupt, clear the source before MRET: it is a level, so the trap is taken again at once otherwise. For an exception, add 4 to `mepc` to skip the instruction (2 for a compressed one).
5. Access the 8-bit registers of the peripherals with `volatile uint8_t *`. A wider access makes one bus access per byte, the low address first.

The `rvcc_gen` generator of [asylum-utils-generators](https://github.com/deuskane/asylum-utils-generators) does steps 1 and 2 for an RV32I core with the memory map of PicoSoC, and writes the ROM as a VHDL entity. It uses the GCC given by `RISCV_PREFIX` (default `riscv64-unknown-elf-`). In the `.core` of your SoC:

```yaml
generate:
  gen_rom:
    generator : rvcc_gen
    parameters:
      file         : esw/main.c
      type         : c
      entity       : ROM_user
      logical_name : asylum
      stack_size   : 64      # default 128: the whole RAM, no global variable
```

> [!WARNING]
> The data bus does not see the instruction ROM. A load cannot read a constant from it, unless your SoC also maps the ROM on the SBI bus. The linker script of `rvcc_gen` refuses a program with constants or initialized variables in memory.

### Example

```c
#include <stdint.h>

#define MSTATUS_MIE  (1u << 3)
#define MIE_MEIE     (1u << 11)
#define MCAUSE_MEI   0x8000000Bu               // external interrupt

#define csr_read(csr)      ({ uint32_t v; __asm__ volatile ("csrr %0, " #csr : "=r"(v)); v; })
#define csr_write(csr, v)  __asm__ volatile ("csrw " #csr ", %0" :: "r"(v))
#define csr_set(csr, v)    __asm__ volatile ("csrs " #csr ", %0" :: "r"(v))

#ifdef __riscv                                 // saves the registers, returns with mret
#define TRAP_HANDLER  __attribute__((interrupt("machine"), aligned(4)))
#else
#define TRAP_HANDLER
#endif

void irq_source_clear(void);                   // of your SoC, for example in its interrupt controller
static volatile uint32_t nb_irq;

TRAP_HANDLER void trap_handler(void)
{
  while (csr_read(mcause) != MCAUSE_MEI) ;     // exception: a bug of the program
  irq_source_clear();
  nb_irq++;
}

// Wait for n external interrupts
void irq_wait(uint32_t n)
{
  csr_write(mtvec  , (uint32_t)(uintptr_t)&trap_handler);
  csr_set  (mie    , MIE_MEIE);
  csr_set  (mstatus, MSTATUS_MIE);
  while (nb_irq < n) ;
}
```

## Design Verification

| Testbench | Device under test | Tests |
|-----------|-------------------|-------|
| [tb_WardRV](sim/wardrv/tb_WardRV.vhd) | `WardRV_fsm` | RISC-V architecture tests: ACT3 (RV32I, RV32E, M, C) and ACT4 (RV32I, RV32E, Zicsr, Zmmul, M, C). Programs for the registers, the interrupts, the exceptions and each extension. Dhrystone and CoreMark |
| [tb_WardRV_dbg_jtag](sim/dbg_jtag/tb_WardRV_dbg_jtag.vhd) | `WardRV_dbg_jtag` | TAP, DTM, clock domain crossing with a fast and a slow `clk_i` |
| [tb_WardRV_dbg_dm](sim/dbg_dm/tb_WardRV_dbg_dm.vhd) | `WardRV_dbg_dm` | Debug Module, abstract commands, System Bus Access, several harts |
| [tb_WardRV_debug](sim/dbg_system/tb_WardRV_debug.vhd) | `WardRV_fsm` and `WardRV_debug` | Halt, step, breakpoints, triggers, exceptions, driven by the JTAG BFM |
| [tb_WardRV_openocd](sim/openocd/tb_WardRV_openocd.vhd) | `WardRV_fsm` and `WardRV_debug` | A GDB script through OpenOCD, in 13 configurations, one of them with 2 harts |
| [tb_imem2sbi](sim/bridge/tb_imem2sbi.vhd) | `imem2sbi` | Aligned, unaligned and out-of-range reads |
| [tb_pkg](sim/pkg/tb_pkg.vhd) | `WardRV_pkg` | Majority vote of the interface records |

The core is also tested with `ALU_WIDTH = 8`, `RF_READ_PORTS = 1` and `SHIFT_STEP = 1`. [sim/README.md](sim/README.md) lists the suites, the programs and the [scenarios](sim/README.md#scenarios), and explains how to rebuild the architecture tests, the co-simulation and the check of the tests by mutation.

Not simulated: `sbi_WardRV_fsm` and `dmem2sbi`. The simulations of [PicoSoC](https://github.com/deuskane/asylum-soc-picosoc) cover them with `ALU_WIDTH = 32`; with 8, the direct connection to the bus is not simulated. How to run the targets or a list of scenarios, and the CI: [verification flow](https://github.com/deuskane/asylum-project/blob/main/doc/verification.md).

## Dependencies and Related IPs

| Core | Repository | Purpose |
|------|------------|---------|
| `asylum:utils:pkg` (>= 1.8.0, simulation >= 1.10.0) | [asylum-utils-pkg](https://github.com/deuskane/asylum-utils-pkg) | `sbi_pkg`, `ft_pkg` for the majority vote, lists of scenarios |
| `asylum:component:ram` (>= 1.4.0) | [asylum-component-ram](https://github.com/deuskane/asylum-component-ram) | Memory of the register file |
| `asylum:target:techmap` (>= 1.0.0) | [asylum-target-techmap](https://github.com/deuskane/asylum-target-techmap) | Synchronizers of the debug unit |
| `asylum:debug:jtag` (>= 1.0.0) | [asylum-debug-jtag](https://github.com/deuskane/asylum-debug-jtag) | TAP of the debug unit, JTAG records |
| `asylum:utils:ghdl_synth`, `asylum:utils:yosys_synth` | [asylum-utils-generators](https://github.com/deuskane/asylum-utils-generators) | Lint and synthesis targets |
| `asylum:verification:uvvm` (>= 1.1.0), `asylum:verification:openocd` (>= 1.0.0) | [asylum-verification-uvvm](https://github.com/deuskane/asylum-verification-uvvm) | JTAG BFM, co-simulation kit for OpenOCD |
| `bitvis:verification:uvvm` | [UVVM](https://github.com/UVVM/UVVM) | Verification library |

Used by [PicoSoC](https://github.com/deuskane/asylum-soc-picosoc). Other processor: [OpenBlaze8](https://github.com/deuskane/asylum-processor-OpenBlaze8), 8 bits. All the IPs: [asylum-project](https://github.com/deuskane/asylum-project).

## License

Apache License 2.0, see [LICENSE](LICENSE).

The test programs that come from other projects keep their license and are not part of the IP. The architecture tests are built from [riscv-arch-test](https://github.com/riscv/riscv-arch-test), and [wardrv.yaml](esw/compliance_act4/config/wardrv/wardrv.yaml) keeps its header (Apache-2.0 WITH SHL-2.1). Dhrystone is under the ISC license ([COPYING.picorv32](esw/bench/dhrystone/COPYING.picorv32)). CoreMark is under the Apache License 2.0 with the acceptable use agreement of EEMBC ([LICENSE.md](esw/bench/coremark/LICENSE.md)).
