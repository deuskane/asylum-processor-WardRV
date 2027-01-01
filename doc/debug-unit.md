# Debug unit of WardRV

The debug unit connects GDB and OpenOCD to one core, or to several cores (harts), through a JTAG
port. It follows the RISC-V Debug Specification 1.0. It is optional: with `DEBUG_ENABLE = false`
(default), the core has no debug logic.

The debug options of the core are in the [README](../README.md#configuration). This page gives the
generics and the ports of `WardRV_debug`, and explains how the debug unit works, how to connect it and
how to use it.

## Table of Contents

1. [Parts](#parts)
2. [Generics and ports](#generics-and-ports)
3. [Connect the debug unit](#connect-the-debug-unit)
4. [Several harts](#several-harts)
5. [Use OpenOCD and GDB](#use-openocd-and-gdb)
6. [Halt, access, resume](#halt-access-resume)
7. [Debug mode](#debug-mode)
8. [Triggers](#triggers)
9. [Debug and trigger CSRs](#debug-and-trigger-csrs)
10. [Debug Module](#debug-module)
11. [JTAG transport](#jtag-transport)
12. [Debug memory](#debug-memory)

## Parts

The debug is execution-based: the core executes the debug code itself, from a small debug memory.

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

| Unit | Place | Role |
|------|-------|------|
| `WardRV_fsm_debug` | Core | Debug mode, `dcsr`, `dpc`, `dscratch0` |
| `WardRV_fsm_trigger` | Core | Triggers: hardware breakpoints and watchpoints |
| `WardRV_fsm_debug_bus` | Core | Sends the accesses of the debug mode to the debug memory |
| `WardRV_dbg_jtag` | `WardRV_debug` | TAP, DTM and DMI clock domain crossing |
| `WardRV_dbg_dm` | `WardRV_debug` | Debug Module, debug memory, System Bus Access |

`WardRV_fsm_debug_bus` keeps in one flip-flop which memory received the request. The answer comes
from this memory, not from the current address: there is no combinational loop through the next pc.

## Generics and ports

`WardRV_debug` ([hdl/debug/WardRV_debug.vhd](../hdl/debug/WardRV_debug.vhd)):

| Generic | Type | Default | Description |
|---------|------|---------|-------------|
| `NB_HART` | positive | `1` | Number of harts, 1 to 32 |
| `IDCODE_VALUE` | std_logic_vector(31 downto 0) | `x"10000001"` | JTAG IDCODE. Bit 0 must be 1, and the manufacturer 0x7F is forbidden |
| `TRST_ENABLE` | boolean | `true` | Use the TRST* pin |
| `DTM_IDLE_CYCLES` | natural | `5` | Idle TCK cycles that the debugger leaves between two accesses, 0 to 7 |
| `RV32E` | boolean | `false` | Same value as the cores |
| `PROGBUF_SIZE` | natural | `2` | Words of the program buffer, 0 to 16. 0: no memory access without `SBA_ENABLE` |
| `DATA_COUNT` | positive | `2` | Data registers, 1 to 12 |
| `SBA_ENABLE` | boolean | `false` | System Bus Access: memory access without the core, also while it runs |
| `RESETHALTREQ_ENABLE` | boolean | `false` | Halt at reset. Same value as the core |
| `AARPOSTINCREMENT_ENABLE` | boolean | `false` | Register number incremented after each register access |

| Name | Direction | Description |
|------|-----------|-------------|
| `jtag_ini_i`, `jtag_tgt_o` | in, out | JTAG pins, records of [asylum-debug-jtag](https://github.com/deuskane/asylum-debug-jtag): TCK, TMS, TDI, TRST*, and TDO with its output enable |
| `clk_i` | in | Clock of the core |
| `arst_b_i` | in | Power-on reset, active low. Never `ndmreset_o` |
| `hart_rst_b_i` | in | Reset of each core, active low. One bit per hart |
| `dbg_hart_req_o`, `dbg_mem_ini_i`, `dbg_mem_tgt_o` | out, in, out | To and from the debug ports of each core. Arrays, one element per hart |
| `ndmreset_o` | out | Reset request for the cores and the peripherals, active high |
| `sba_dmem_ini_o`, `sba_dmem_tgt_i` | out, in | System Bus Access. Connect them to an SBI bus through `dmem2sbi` |

## Connect the debug unit

[syn/WardRV_wrapper.vhd](../syn/WardRV_wrapper.vhd) is a complete example: `sbi_WardRV_fsm` and
`WardRV_debug` connected as in a SoC.

1. Set `DEBUG_ENABLE = true` on `sbi_WardRV_fsm`, with the options you need: `NB_TRIGGERS`,
   `RESETHALTREQ_ENABLE`, `TRIGGER_RANGE_ENABLE`.
2. Instantiate `WardRV_debug` with the same `clk_i`. Give the same value to `RV32E` and
   `RESETHALTREQ_ENABLE` in both units.
3. Connect `dbg_hart_req`, `dbg_mem_ini` and `dbg_mem_tgt` between the two units. The ports of
   `WardRV_debug` are arrays: with one core, connect their element 0
   (`dbg_hart_req_o(0) => dbg_hart_req`).
4. Connect the resets:
   - `arst_b_i` of `WardRV_debug` takes the power-on reset alone, never `ndmreset_o`;
   - the core and the peripherals are reset by the power-on reset or by `ndmreset_o`;
   - `hart_rst_b_i` of `WardRV_debug` takes the reset of the core.
5. With `SBA_ENABLE`, connect `sba_dmem_ini_o` and `sba_dmem_tgt_i` to a master port of the
   interconnect, through a second `dmem2sbi`.
6. Connect the JTAG pins: 4 pins, or 5 with TRST*. Put pull-ups on TMS, TDI and TRST*. Drive TDO only
   when `jtag_tgt_o.tdo_en = '1'`.
7. Constrain TCK as a clock of its own. The paths between TCK and `clk_i` are quasi-static: declare
   them as false paths or give them a maximum delay.

## Several harts

One `WardRV_debug` debugs up to 32 cores with one JTAG port. Set `NB_HART` and connect the core `h` to
the element `h` of the ports:

```vhdl
gen_hart : for h in 0 to NB_HART-1 generate
  ins_core : entity asylum.sbi_WardRV_fsm
    generic map
    (HARTID          => std_logic_vector(to_unsigned(h, 32))
    ,DEBUG_ENABLE    => true
    )
    port map
    (arstn_i         => hart_rst_b(h)
    ,dbg_hart_req_i  => dbg_hart_req(h)     -- dbg_hart_reqs_t(NB_HART-1 downto 0)
    ,dbg_mem_ini_o   => dbg_mem_ini(h)      -- dmem_inis_t    (NB_HART-1 downto 0)
    ,dbg_mem_tgt_i   => dbg_mem_tgt(h)      -- dmem_tgts_t    (NB_HART-1 downto 0)
    -- ... the other ports
    );
end generate gen_hart;
```

- The types of the arrays are in `WardRV_debug_pkg`.
- The index `h` is the number of the hart for the debugger (`hartsel`, `-coreid` of OpenOCD). `mhartid`
  can have another value.
- The cores use the same `clk_i`, and the same values of `RV32E` and `RESETHALTREQ_ENABLE`.
- The debugger selects one hart. Halt, resume and reset requests are for this hart. `ndmreset` is for
  all.
- Each hart has its state bits and its debug memory. The command, the data registers and the program
  buffer are shared: one command at a time, executed by the selected hart.

## Use OpenOCD and GDB

1. Copy [sim/openocd/wardrv.cfg](../sim/openocd/wardrv.cfg). Replace the `remote_bitbang` lines by your
   JTAG probe (for example `adapter driver ftdi`) and an `adapter speed`. Set `-expected-id` to
   `IDCODE_VALUE`.
2. If TCK is fast compared to `clk_i`, raise `DTM_IDLE_CYCLES`. OpenOCD also scans again when the
   debug unit is busy.
3. Start OpenOCD with this file (`openocd -f wardrv.cfg`), then GDB in another terminal:

```
gdb-multiarch firmware.elf
(gdb) target extended-remote localhost:3333
(gdb) monitor reset halt
(gdb) load
(gdb) break main
(gdb) continue
```

The configuration decides what GDB can do. The
[co-simulation](../sim/README.md#openocd-and-gdb-co-simulation) checks each line with OpenOCD 0.12.0
and GDB 15.1. Halt, resume, the access to the registers and `monitor step` work in every
configuration.

| `PROGBUF_SIZE` | `SBA_ENABLE` | `NB_TRIGGERS` | Memory, core halted | Memory, core running | `break`, `stepi`, `next` | `hbreak`, `watch` |
|---|---|---|---|---|---|---|
| 0 | false | 0 | no | no | no | no |
| 0 | false | 2 | no | no | no | `hbreak` yes. `watch` stops the core, but GDB shows a SIGTRAP |
| 0 | true | 0 or 2 | yes | yes | yes | yes with triggers |
| 2 | false | 0 or 2 | yes | no | yes | yes with triggers |
| 2 | true | 0 or 2 | yes | yes | yes | yes with triggers |
| 16 | true | 8 | yes | yes | yes | yes, several together |

- "no" is an error message of GDB.
- `load`, `break`, `stepi` and `next` write the program memory through the data bus: GDB sets its
  breakpoints and steps with `ebreak` instructions. They work when the core executes from a RAM that
  its data bus also sees, as in the co-simulation.
- With a program in a ROM that the data bus does not see, use `hbreak` and `monitor step`. There,
  `break` and `stepi` give no error: the core runs on. Before a `continue` from an `hbreak`, run
  `monitor step` and `maintenance flush register-cache`: else GDB misses the next hits. A `watch`
  stops on the same store again at each `continue`.
- With `C`, OpenOCD 0.12 does not decode a compressed store: a `watch` hit by one stops the core, but
  GDB shows a SIGTRAP.
- OpenOCD 0.12 uses neither `aarpostincrement` nor the range triggers.

With several harts, start from [sim/openocd/wardrv_2h.cfg](../sim/openocd/wardrv_2h.cfg): one OpenOCD
target per hart (`-coreid`), grouped by `target smp`. GDB shows one thread per hart.

- All harts halt and resume together, also with `set scheduler-locking on`: OpenOCD 0.12 resumes the
  whole group.
- `stepi` and `next` are a temporary breakpoint and a resume: the other harts run meanwhile. To step
  one hart alone: `monitor targets riscv.hart1`, then `monitor step`.
- A software breakpoint is in the shared memory: every hart that executes it stops. OpenOCD sets a
  hardware breakpoint in the triggers of all harts.

## Halt, access, resume

1. **Halt**: the Debug Module raises `haltreq`. At the end of the current instruction, the core
   enters debug mode: `dpc` takes the next pc and the pc takes `0xFFFF_F800`, the debug ROM. The ROM
   saves `s0` in `dscratch0`, writes HALTED (`dmstatus.allhalted = 1`) and waits.
2. **Register access** (abstract command): the Debug Module writes a small program in the debug
   memory, for example `sw x5, data0(zero)` to read `x5`, and sets GO. The ROM jumps to it. The
   program ends with an `ebreak`: the core is back in the ROM and HALTED ends the command.
3. **Program buffer** (`postexec`): the abstract program continues with the instructions written by
   the debugger, for example a memory access. They also end with an `ebreak`.
4. **Exception in a command** (illegal instruction, CSR that does not exist, misaligned access): the
   instruction is abandoned and the core jumps to the exception entry of the ROM. The ROM writes
   EXCEPTION: the command ends with `abstractcs.cmderr = 3` and the core stays halted. `s0` of the
   program stays in `dscratch0`.
5. **Resume**: the Debug Module sets RESUME. The ROM writes RESUMING (`dmstatus.allresumeack = 1`)
   and executes `dret`: the pc takes `dpc` and the core leaves debug mode.

## Debug mode

The table lists the entries by priority, the highest first.

| Entry | `dcsr.cause` | When | `dpc` |
|-------|--------------|------|-------|
| Trigger with `dmode = 1` | 2 | EXECUTE, or first cycle of MEMORY for a load / store trigger. The instruction is abandoned | its pc |
| `ebreak` with `dcsr.ebreakm = 1` | 1 | EXECUTE. The instruction is abandoned | its pc |
| `resethaltreq` at reset | 5 | RESET, before the first instruction | `RESET_ADDR` |
| `haltreq` | 3 | End of WRITEBACK, TRAP when a trap is taken, or RESET | next pc, `mtvec` in TRAP, `RESET_ADDR` in RESET |
| Step (`dcsr.step = 1`) | 4 | Same as `haltreq`, one instruction after `dret` | next pc |

In debug mode:

- interrupts are masked, also during a step when `dcsr.stepie = 0`;
- triggers do not fire;
- `ebreak` goes back to the ROM, `dret` leaves the debug mode;
- an exception does not trap and writes nothing: see step 4 above.

`TRAP` and the other states are those of the [FSM](../README.md#fsm) of the core.

## Triggers

`NB_TRIGGERS` triggers of type mcontrol6 (Sdtrig). A trigger compares `tdata2` with the address of
the instruction (execute) or with the address of a load or a store.

- A trigger fires before the instruction: an execute trigger stops the core before the instruction,
  a load / store trigger keeps the access off the data bus.
- The match is "equal". `TRIGGER_RANGE_ENABLE` adds `>=` (match 2), `<` (match 3) and `chain`.
- A chain fires when all its triggers match. Two chained triggers `>= A` and `< B` stop on the
  range [A, B).
- `dmode = 1`: the trigger belongs to the debugger. It is writable in debug mode only and enters
  debug mode.
- `dmode = 0`: the trigger belongs to the software in machine mode. It raises a breakpoint exception
  (`mcause = 3`) and fires only with `EBREAK_EXCEPTION`.

An execute trigger comes before every exception of the instruction. A load / store trigger comes
before a misaligned load / store exception. An illegal instruction of the LOAD or STORE opcodes
(LD, SD) makes no access: no load / store trigger fires on it.

## Debug and trigger CSRs

| CSR | Address | Reset | Access | Notes |
|-----|---------|-------|--------|-------|
| `dcsr` | `0x7B0` | `0x40000003` | Debug mode | debugver 4 (31:28), `ebreakm` (15), `stepie` (11), `cause` (8:6, read-only), `step` (2), prv 3 (1:0) |
| `dpc` | `0x7B1` | `0` | Debug mode | pc of the resume. Bits 1..0 read 0, bit 0 only with `C` |
| `dscratch0` | `0x7B2` | `0` | Debug mode | `s0` of the program while the core is halted |
| `tselect` | `0x7A0` | `0` | Machine and debug mode | Trigger seen through `tdata1` to `tinfo` |
| `tdata1` | `0x7A1` | `0x60000000` | Machine and debug mode | mcontrol6: type 6 (31:28), `dmode` (27), `action` (12, read-only, same as `dmode`), `chain` (11), match (10:7), `m` (6), execute (2), store (1), load (0). A trigger fires only with `m` = 1 |
| `tdata2` | `0x7A2` | `0` | Machine and debug mode | Address to compare |
| `tdata3` | `0x7A3` | `0` | Machine and debug mode | Read-only 0 |
| `tinfo` | `0x7A4` | `0x01000040` | Machine and debug mode | Read-only |

Out of the debug mode, an access to `dcsr`, `dpc` or `dscratch0` is an illegal instruction. The
trigger CSRs exist only with `NB_TRIGGERS > 0`.

## Debug Module

The registers of the DMI (7 address bits):

| Register | Address | Notes |
|----------|---------|-------|
| `data0` ... | `0x04` ... | `DATA_COUNT` data registers |
| `dmcontrol` | `0x10` | `hartsel` selects the hart of the requests and of the commands. It keeps the bits that `NB_HART` needs, and `hasel` is 0. `dmactive = 0` resets the Debug Module, not the cores. The other fields are ignored until `dmactive = 1` is written |
| `dmstatus` | `0x11` | State of the selected hart. `anynonexistent = 1` when it does not exist. Version 1.0, `impebreak = 1`: an `ebreak` always follows the program buffer |
| `hartinfo` | `0x12` | Read-only |
| `abstractcs` | `0x16` | `cmderr`, sizes of the program buffer and of the data registers |
| `command` | `0x17` | Access Register command |
| `abstractauto` | `0x18` | Runs the last command again on an access to a data or a program buffer register |
| `progbuf0` ... | `0x20` ... | `PROGBUF_SIZE` words |
| `sbcs`, `sbaddress0`, `sbdata0` | `0x38`, `0x39`, `0x3C` | System Bus Access, with `SBA_ENABLE` |
| `haltsum0` | `0x40` | Read-only. Bit `h`: the hart `h` is halted |

The Access Register command reads or writes a register of 32 bits (`aarsize = 2`): the CSRs
(`0x0000` to `0x0FFF`) and the general registers (`0x1000` to `0x101F`). `abstractcs.cmderr` keeps
the first error, and no command runs until the debugger clears it (write 7):

| `cmderr` | Cause |
|----------|-------|
| 1 | Access to a register of the command during a command |
| 2 | Not supported: another command type or `aarsize`, `aarpostincrement` without `AARPOSTINCREMENT_ENABLE`, `postexec` without program buffer |
| 3 | Exception during the command, or a register that does not exist (`x16` to `x31` with `RV32E`) |
| 4 | The selected hart is not halted, or does not exist |

System Bus Access reads and writes the memory without the core, also while the core runs. The
accesses have 8, 16 or 32 bits, with `sbautoincrement`, `sbreadonaddr` and `sbreadondata`.
`sbcs.sberror` is 3 for a misaligned address and 4 for another size. `sbcs.sbbusyerror` tells that
the debugger made an access too early.

## JTAG transport

The TAP is `jtag_tap` of [asylum-debug-jtag](https://github.com/deuskane/asylum-debug-jtag), with an
instruction register of 5 bits:

| Instruction | Opcode | Data register |
|-------------|--------|---------------|
| IDCODE | `00001` | `IDCODE_VALUE`, selected after reset |
| DTMCS | `10000` | 32 bits: version 1, 7 address bits, `dmistat`, `idle`, `dmireset`, `dmihardreset` |
| DMI | `10001` | 41 bits: address, data, operation |
| BYPASS | others | 1 bit |

A DMI request crosses from TCK to `clk_i` and back with a 4-phase handshake. The handshake moves
only while TCK runs: the debugger must stay `dtmcs.idle` cycles in Run-Test/Idle. A scan that comes
too early sets a sticky busy status and is ignored. `dmireset`, `dmihardreset` or a TAP reset clears
this status.

## Debug memory

2 KB at `0xFFFF_F800`, one for each hart. The core sees it in debug mode only. An access takes two wait states.

| Offset | Content | Access of the core |
|--------|---------|--------------------|
| `0x000` | Debug ROM ([esw/debug_rom/debug_rom.S](../esw/debug_rom/debug_rom.S)), halt entry | R |
| `0x030` | Exception entry of the ROM | R |
| `0x100`, `0x104` | HALTED, RESUMING | W |
| `0x108`, `0x10C` | GO, RESUME flags | R |
| `0x110` | EXCEPTION: an exception ended the command | W |
| `0x200` | Program of the abstract command (5 words) | R |
| `0x214` | Program buffer (`PROGBUF_SIZE` words), then `ebreak` | R |
| `0x300` | Data registers (`DATA_COUNT` words) | R/W |

`make` in `esw/debug_rom` builds the ROM with the RISC-V toolchain and writes the package
[WardRV_dbg_rom_pkg.vhd](../hdl/debug/WardRV_dbg_rom_pkg.vhd). The results are committed.
