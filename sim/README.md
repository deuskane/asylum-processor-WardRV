# Verification of WardRV

This page lists the tests of WardRV: architecture tests, firmware tests, debug scenarios and the
co-simulation with OpenOCD and GDB. How to run a target, a list of scenarios, and the CI:
[verification flow](https://github.com/deuskane/asylum-project/blob/main/doc/verification.md).

## Table of Contents

1. [Testbenches](#testbenches)
2. [Architecture tests](#architecture-tests)
3. [Rebuild the architecture tests](#rebuild-the-architecture-tests)
4. [Firmware tests](#firmware-tests)
5. [Scenarios](#scenarios)
6. [OpenOCD and GDB co-simulation](#openocd-and-gdb-co-simulation)
7. [Reuse the GDB helpers](#reuse-the-gdb-helpers)
8. [Mutants](#mutants)

## Testbenches

| Directory | Device under test | What it does |
|-----------|-------------------|--------------|
| [wardrv/](wardrv/) | `WardRV_fsm` | `tb_WardRV` runs a program and waits for its verdict |
| [dbg_jtag/](dbg_jtag/) | `WardRV_dbg_jtag` | JTAG BFM on one side, a Debug Module model of 128 registers on the other side |
| [dbg_dm/](dbg_dm/) | `WardRV_dbg_dm` | The testbench plays the debugger (DMI) and the core (debug memory). It checks the abstract programs |
| [dbg_system/](dbg_system/) | `WardRV_fsm` and `WardRV_debug` | A debugger on the JTAG port, while the core runs [debug_fw.S](../esw/debug/debug_fw.S) |
| [openocd/](openocd/) | `WardRV_fsm` and `WardRV_debug` | OpenOCD and GDB drive the JTAG port |
| [pkg/](pkg/) | `vote` of `WardRV_pkg` | Compares the vote of each interface record with the expected value |
| [bridge/](bridge/) | `imem2sbi` | Reads aligned, unaligned and out-of-range words from two `sbi_ram` |

The shared code is in [common/](common/): the memory model (4 GB address space, allocated page by
page), the program loader, the comparison of the signatures, the DTM procedures of a debugger.

`tb_WardRV` answers each request in the next cycle. Its generic `TEST_ENV` selects the environment of the
program. The timeouts are multiplied by 4 with `ALU_WIDTH = 8`.

| `TEST_ENV` | Program at | Verdict | Timeout |
|------------|------------|---------|---------|
| `ACT3` (default) | `0x80000000` | `tohost` at `0x80200000`: 1 is a pass. The signature is compared with a reference file | 500 µs |
| `ACT3_RV32E` | `0x80000000` | The same, `tohost` at `0x81000000` | 500 µs |
| `ACT4` | `0x00004000` | PASS or FAIL written at `0x20000000`, console at `0x10000000` | 10 ms |
| `BENCH` | `0x80000000` | The same as `ACT4`. Counters of cycles (`0x80300008`) and instructions (`0x8030000C`) | 200 ms |

A store at `0x80300000` drives the external interrupt, a store at `0x80300004` the timer interrupt. The
interrupt changes at the next instruction fetch.

## Architecture tests

The [RISC-V architecture tests](https://github.com/riscv/riscv-arch-test), one target per test. ACT3 is
the release 3.10.0: the signature of the program is compared with the one of the Sail reference model.
ACT4 is the release 4.1.0: the program checks itself against values computed by Sail.

| Suite | Targets | Tests | Core |
|-------|---------|-------|------|
| ACT3 RV32I | `sim_compliance_act3_<test>` | 39 | Default generics |
| ACT3 RV32E | `sim_compliance_act3e_<test>` | 37 | `RV32E` |
| ACT3 M | `sim_m_act3m_<test>` | 8 | `M` |
| ACT3 Zmmul | `sim_zmmul_act3m_<test>` | 4 | `ZMMUL` |
| ACT3 C | `sim_c_act3c_<test>` | 28 | `C` |
| ACT4 RV32I | `sim_compliance_act4_i_<test>` | 39 | Default generics |
| ACT4 RV32E | `sim_compliance_act4e_<test>` | 39 | `RV32E` |
| ACT4 Zicsr | `sim_compliance_act4_zicsr_<test>` | 6 | Default generics |
| ACT4 M | `sim_m_act4_m_<test>` | 8 | `M` |
| ACT4 Zmmul | `sim_zmmul_act4_zmmul_<test>` | 4 | `ZMMUL` |
| ACT4 Zca | `sim_c_act4_zca_<test>` | 26 | `C` |
| ACT4 Zicsr | `sim_c_act4_zicsr_<test>` | 6 | `C` |

Other configurations run a part of the suites:

- `ALU_WIDTH = 8` (`sim_alu8_*`): all the tests of M, Zmmul and C above except Zicsr, and 21 tests of
  ACT4 RV32I. These 21 tests cover the operations that link the bytes, the loads and the stores.
- `SHIFT_STEP = 1` (`sim_shift1_*`): the 6 shift tests of ACT4 RV32I.

Tests that are not built:

- the Zcb tests of ACT3, and `cebreak-01`, which needs the breakpoint exception;
- the `MisalignZca` tests of ACT4, for a core that makes the misaligned accesses in hardware.

Two campaigns ran once, out of the CI. The RV32I and RV32E suites pass on a core without Zicsr: they use
no CSR. The RV32I, RV32E and Zicsr suites pass with each value of `SHIFT_STEP`, also with
`ALU_WIDTH = 8`.

## Rebuild the architecture tests

The programs and the reference signatures are committed: a simulation needs neither a toolchain nor
Sail. To build them again, in [esw/compliance_act3](../esw/compliance_act3/) or
[esw/compliance_act4](../esw/compliance_act4/):

| Command | Suite | Results |
|---------|-------|---------|
| `make full` | RV32I (and Zicsr for ACT4) | `benchs` |
| `make full BASE=rv32e` | RV32E | `benchs_rv32e` |
| `make full EXT=m` | M and Zmmul | `benchs_m` |
| `make full EXT=c` | C | `benchs_c` |

- `make full` downloads the pinned tools (GCC, Sail, riscv-arch-test), builds the programs and compares
  them with the committed ones. The directory `docker/` builds an image with these tools, for a build
  without network.
- The programs of RV32E and C, and of M for ACT4, are sparse files:
  [bin2hex_sparse.py](../esw/bin2hex_sparse.py) skips the long runs of 0 and NOP. A line
  `@<byte address>` gives the address of the next word.
- `jal-01` of ACT3 is the only test of the high bits of the JAL offset on an RV32E core. Its jumps
  cross 1 MB.
- ACT4 4.1.0 does not fully support the base E. The [Makefile](../esw/compliance_act4/Makefile) checks the
  configuration with the base I, selects the tests of `rv32e/E`, and corrects the failure report,
  which uses `x16` to `x31`.

## Firmware tests

Programs of this repository, run by `tb_WardRV`. Each directory has its `Makefile`. The `.hex` files are
committed.

| Target | Program | Checks |
|--------|---------|--------|
| `sim_basic`, `sim_rv32e_basic` | [testcase](../esw/testcase/) | C program: arithmetic, shifts, comparisons, loads and stores of every size |
| `sim_rv32i_regfile`, `sim_rv32e_regfile` | [regfile.S](../esw/regfile/regfile.S) | Every register holds its own value at the same time, then its complement. `x0`. `misa` read-only |
| `sim_nozicsr_csr` | [nozicsr.S](../esw/nozicsr/nozicsr.S) | `ZICSR = false`: CSR instructions, MRET and ECALL are NOPs, the interrupts are ignored |
| `sim_irq` | [irq.S](../esw/irq/irq.S) | External interrupt pending while an instruction sets or clears an enable, `mtvec.MODE`, MRET with `MPIE = 0`, implemented bits of the CSRs |
| `sim_irq_mret` | [irq_mret.S](../esw/irq_mret/irq_mret.S) | Interrupt pending during MRET: trap before the instruction at `mepc` |
| `sim_mtip` | [mtip.S](../esw/mtip/mtip.S) | Timer interrupt, its enable, external interrupt first |
| `sim_ecall` | [ecall.S](../esw/ecall/ecall.S) | ECALL with `mstatus.MIE` = 1 and 0: `mcause`, `mepc`, `mstatus`, return |
| `sim_illegal` | [illegal.S](../esw/illegal/illegal.S) | 15 illegal instructions: one trap each, nothing written. Legal NOPs: no trap |
| `sim_misalign` | [misalign.S](../esw/misalign/misalign.S) | Misaligned loads, stores, jumps and taken branches: `mcause`, nothing written. Aligned cases: no trap |
| `sim_zmmul` | [zmmul.S](../esw/zmmul/zmmul.S) | `ZMMUL`: products of limit values, dependent products. The divisions are illegal |
| `sim_m` | [m.S](../esw/m/m.S) | `M`: signs, division by zero, overflow, division after a multiplication |
| `sim_c` | [c.S](../esw/c/c.S) | `C`: fetch on every alignment, jumps and branches to an upper half, links, traps and MRET on a halfword, reserved encodings |
| `sim_*bench_dhrystone` | [dhrystone](../esw/bench/dhrystone/) | Dhrystone 2.1, 100 runs: the final values, cycles and instructions |
| `sim_*bench_coremark` | [coremark](../esw/bench/coremark/) | CoreMark, 1 iteration: the CRCs, cycles and instructions |

The prefixes `alu8_`, `rf1_` and `shift1_` run a part of these programs on a core with
`ALU_WIDTH = 8`, `RF_READ_PORTS = 1` and `SHIFT_STEP = 1` (`sim_shift1_basic` only).

## Scenarios

The debug testbenches and `tb_pkg` run scenarios chosen by `TESTS_LIST`. The targets are
`sim_dbg_jtag_<name>`, `sim_dbg_dm_<name>`, `sim_dbg_system_<name>` and `sim_pkg_<name>`. `sim_dbg_jtag`,
`sim_dbg_dm` and `sim_dbg_system` have an empty list: they only compile and elaborate the testbench.

The debug targets write no waveform. To get one, add `--fst=dut.fst` to the `run_options` of the target.

### tb_WardRV_dbg_jtag

| Scenario | Checks |
|----------|--------|
| `reset` | After TRST*: IDCODE selected, values of `dtmcs` |
| `tap` | Test-Logic-Reset by TRST* and by TMS, Capture-IR, IDCODE, BYPASS, opcodes not decoded |
| `dmi` | Writes and reads through the clock domain crossing, one DMI request per access |
| `busy` | Scans too close to each other: sticky busy status, request ignored, `dmireset`, `dmihardreset` |

`sim_dbg_jtag_slow_dmi` runs `dmi` with a `clk_i` 40 times slower than TCK.

### tb_WardRV_dbg_dm

| Scenario | Checks |
|----------|--------|
| `reset` | Reset values of the registers of the Debug Module |
| `dmcontrol` | `dmactive`, `ackhavereset`, `ndmreset`. `dmactive = 0` resets the Debug Module |
| `halt_resume` | `haltreq`, HALTED, `resumereq`, RESUMING, `resumeack` |
| `abstract` | Programs of the register accesses, `postexec`, program buffer and its final `ebreak`, data registers |
| `cmderr` | Each error code, cleared by a write of 1 |
| `autoexec` | `abstractauto` on the data registers and on the program buffer |
| `resethaltreq` | `setresethaltreq`, `clrresethaltreq`, reset of the core (`havereset`, `unavail`) |
| `sba` | System Bus Access of 8, 16 and 32 bits, autoincrement, read on address, read on data, errors |
| `progbuf0` | `PROGBUF_SIZE = 0`: `postexec` not supported, the register accesses work |
| `postincrement` | `AARPOSTINCREMENT_ENABLE`: `aarpostincrement` with `abstractauto` |
| `rv32e` | `RV32E`: a command on `x16` or `x31` fails (`cmderr` 3), `x15` works |
| `byte` | Byte writes of the core: HALTED and RESUMING react to byte 0 only, the data registers keep the other bytes |
| `exception` | EXCEPTION ends the command (`cmderr` 3), the core stays halted, the next command runs |
| `hartsel` | 3 harts: implemented bits of `hartsel`, `dmstatus` of each hart, hart 3 does not exist |
| `hart_halt` | 3 harts: halt and resume of one hart, the others keep their state and their requests, `haltsum0` |
| `hart_command` | 3 harts: only the selected hart executes the command and ends it. Exception, hart not halted |
| `hart_reset` | 3 harts: reset of one hart, `ackhavereset`, `resethaltreq`. The command of another hart continues |

### tb_WardRV_debug

| Scenario | Checks |
|----------|--------|
| `reset` | The core runs its program after the reset, the Debug Module is idle |
| `halt_resume` | `haltreq`: cause 3, `dpc` is the next instruction. Resume |
| `registers` | Access to the general registers and the CSRs, write of `dpc` |
| `cmderr` | Register that does not exist, command while the core runs |
| `progbuf` | Memory read and write through the program buffer |
| `step` | `dcsr.step`: cause 4, `dpc` of each instruction |
| `ebreak` | `ebreak` with `dcsr.ebreakm`: cause 1. NOP without it |
| `trigger_execute` | Execute trigger: cause 2, instruction not executed. Implemented bits of the trigger CSRs |
| `trigger_store` | Store trigger: cause 2, `dpc` of the store |
| `trigger_load` | Load trigger: cause 2, `dpc` of the load |
| `resethaltreq` | `ndmreset` with `resethaltreq` (cause 5) and with `haltreq` (cause 3) |
| `interrupt` | Interrupt pending in debug mode, step with and without `dcsr.stepie` |
| `trigger_ge` | `TRIGGER_RANGE_ENABLE`: match `>=`, fires on `tdata2` |
| `trigger_lt` | `TRIGGER_RANGE_ENABLE`: match `<`, does not fire on `tdata2` |
| `trigger_range_execute` | `TRIGGER_RANGE_ENABLE`: range of pc with two chained triggers, rules of `chain` |
| `trigger_range_store` | `TRIGGER_RANGE_ENABLE`: range of store addresses |
| `exc_ebreak` | `EBREAK_EXCEPTION`: `ebreak` traps (`mcause = 3`), or enters debug mode with `dcsr.ebreakm` |
| `exc_trigger` | `EBREAK_EXCEPTION`: a trigger with `dmode = 0` raises a breakpoint exception |
| `exception` | Exceptions in debug mode, from the program buffer and from a command: `cmderr` 3, nothing written, `s0` kept |
| `trigger_illegal` | Load trigger on an illegal `ld`: illegal instruction exception, no debug mode |

`sim_dbg_system_alu8_<name>` runs `step`, `registers` and `exception` with `ALU_WIDTH = 8`.

### tb_pkg

| Scenario | Checks |
|----------|--------|
| `vote` | For each of the four interface records, one copy out of three is different: the vote gives the value of the two others, for every bit |

## OpenOCD and GDB co-simulation

The targets `sim_dbg_openocd_*` connect a real debugger to the simulated JTAG port:

```
GDB -> OpenOCD (remote_bitbang) -> TCP, port 9824 -> rbb_jtag -> JTAG pins of tb_WardRV_openocd
```

- `rbb_jtag` belongs to the co-simulation kit of
  [asylum-verification-uvvm](https://github.com/deuskane/asylum-verification-uvvm). It calls a C server at
  each clock cycle. TCK is `clk_i / 2`.
- GDB runs [scenario.py](openocd/scenario.py) on the firmware [esw/openocd/](../esw/openocd/). OpenOCD
  reads [wardrv.cfg](openocd/wardrv.cfg).
- The scenario reads the debug options of the testbench. It uses every feature that is present, and
  checks that every absent one fails with an error.
- The test passes when the scenario prints `SCENARIO PASS`.
- It needs `gcc`, the RISC-V toolchain, `openocd` and `gdb-multiarch`: they are in the asylum-env
  image.

| Targets `sim_dbg_openocd_...` | Configuration |
|-------------------------------|---------------|
| `pb<0\|2>_sba<0\|1>_tr<0\|2>` (8 targets) | `PROGBUF_SIZE`, `SBA_ENABLE`, `NB_TRIGGERS` |
| `pb16_sba1_tr8` | 16 words of program buffer, 12 data registers, 8 triggers with ranges, `aarpostincrement` |
| `rv32e`, `c`, `alu8` | `RV32E`, `C` with a compressed firmware, `ALU_WIDTH = 8` |
| `2h` | `NB_HART = 2`, its own files [scenario_2h.py](openocd/scenario_2h.py) and [wardrv_2h.cfg](openocd/wardrv_2h.cfg) |

What GDB can do in each configuration is in
[debug-unit.md](../doc/debug-unit.md#use-openocd-and-gdb). `dbg_openocd` is the base of these targets. It has
no configuration: do not run it alone.

## Reuse the GDB helpers

[gdb_lib.py](openocd/gdb_lib.py) holds the generic part of the scenario. The default target of the core
copies it to `openocd/gdb_lib.py` of the build directory. A core that depends on WardRV, for example
PicoSoC, imports it from its own script in `openocd/`:

```python
import os
import sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from   gdb_lib import check, connect, halt, resume, u32, main

HARTID = 0x900DC0DE                              # generic HARTID of the core

def step_halt_resume():
    connect()                                    # GDB port $GDB_PORT (3333), the core halts
    halt()
    pc = u32("$pc")
    check(u32("$dpc") == pc, f"halted, pc 0x{pc:08X}")
    check(u32("$mhartid") == HARTID, f"mhartid = 0x{HARTID:08X}")
    resume()

main([step_halt_resume])
```

| Function | Role |
|----------|------|
| `check(cond, msg)` | One line `ok` or `ERROR` |
| `run(cmd)`, `fails(cmd)` | Runs a GDB command. `fails` expects an error |
| `u32(expr)`, `flush()` | Value of an expression, forget the values cached by GDB |
| `monitor_value(cmd)`, `mdw(addr)` | Value printed by an OpenOCD command, word read by OpenOCD |
| `connect`, `halt`, `resume`, `stop_at`, `cause` | Session, run control, `dcsr.cause` |
| `main(steps)` | Runs the steps and prints `SCENARIO PASS` or `SCENARIO FAIL` |

## Mutants

The tests were checked by mutation: a small change of the RTL (a mutant) must make at least one test
fail. This campaign used the RTL of November 2026, without the misaligned exceptions. It covered 49
mutants of the ALU, the decoder, the register file, the memory unit, the FSM, the CSRs and the debug
unit. 46 were killed: the core ones mostly by the architecture tests, the trap and CSR ones by
`sim_irq` and the debug scenarios, the debug ones by the debug scenarios. 3 survived:

- the branch decision latched again in `S_WRITEBACK`: equivalent, nothing read it before the next one;
- bit 1 of a jump target not cleared: no test jumped to a misaligned target. `sim_misalign` covers this
  case today;
- a debug memory window twice as large (`0xFFFF_F000`): no test accesses the memory just below the
  debug memory in debug mode.

21 mutants of the Debug Module with several harts (request, command, status or reset of the wrong hart)
were added in January 2027: the scenarios `hartsel` and `hart_*` kill all of them.
