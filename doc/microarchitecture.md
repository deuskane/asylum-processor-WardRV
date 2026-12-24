# Microarchitecture of WardRV

This page explains how `WardRV_fsm` executes an instruction, cycle by cycle. Read it next to the
sources in [hdl/fsm/](../hdl/fsm/). The [README](../README.md#theory-of-operation) gives the
overview: the diagrams, the list of the units and the number of cycles per instruction.

## Table of Contents

1. [FSM states](#fsm-states)
2. [Datapath](#datapath)
3. [ALU](#alu)
4. [ALU of 8 bits](#alu-of-8-bits)
5. [Multiplication and division](#multiplication-and-division)
6. [Fetch of the compressed instructions](#fetch-of-the-compressed-instructions)
7. [Data accesses](#data-accesses)
8. [Traps](#traps)
9. [Majority vote of the interfaces](#majority-vote-of-the-interfaces)

## FSM states

| State | Action | Next state |
|-------|--------|------------|
| `S_RESET` | Requests the instruction at `RESET_ADDR` | `S_FETCH_DECODE`, or `S_DEBUG` on a halt request at reset |
| `S_FETCH_DECODE` | Waits for the instruction. When it arrives: the decoder keeps its controls, `rs1` goes to `alu_res_r`, `rs2` to `rs2_r`, and the ALU computes `pc + 4` | `S_PC_SEQ` with an ALU of 8 bits, `S_RS2` with one read port when the instruction reads `rs2`, `S_CSR` for a CSR instruction or MRET, else `S_EXECUTE` |
| `S_PC_SEQ` | ALU of 8 bits only: the three other bytes of `pc + 4`. With one read port, `rs2` is read here | `S_CSR` for a CSR instruction or MRET, else `S_EXECUTE` |
| `S_RS2` | One read port and ALU of 32 bits only: `rs2` is read | `S_EXECUTE` |
| `S_CSR` | The CSR is read and kept in `rs2_r`. The immediate of CSRRWI, CSRRSI, CSRRCI goes to `alu_res_r` | `S_EXECUTE` |
| `S_EXECUTE` | The ALU computes the result, the address or the jump target, kept in `alu_res_r`. A comparison goes to `branch_taken_r`. The exceptions are found in the last cycle | `S_BRANCH`, `S_MEMORY` (load, store), else `S_WRITEBACK`. Debug: `S_TRAP` on a breakpoint exception, `S_DEBUG` when the debug mode starts or ends |
| `S_BRANCH` | Branch, taken or not: the ALU computes the target `pc + imm` | `S_WRITEBACK` |
| `S_MEMORY` | Data access at `alu_res_r`. A load writes its data in `alu_res_r` | `S_WRITEBACK` when the data is ready, `S_TRAP` on an exception. Debug: `S_DEBUG` on a trigger |
| `S_WRITEBACK` | One cycle: writes the register, the CSR and the pc, and requests the next instruction | `S_FETCH_DECODE`, `S_TRAP` on an exception or an interrupt. Debug: `S_DEBUG` when the debug mode starts |
| `S_TRAP` | Writes `mepc`, `mcause` and `mstatus`, the pc takes `mtvec`, requests the instruction at `mtvec` | `S_FETCH_DECODE`. Debug: `S_DEBUG` when the debug mode starts |
| `S_DEBUG` | The pc has changed: requests the instruction at the new pc | `S_FETCH_DECODE` |

`S_BRANCH` runs for every branch. The next state does not wait for the comparison, which is the end
of the longest path of the adder.

The next pc is chosen in `S_WRITEBACK`, from registers:

- `alu_res_r` for a jump, MRET and a taken branch, with bits 1..0 cleared (bit 0 only with `C`);
- `pc_seq_next_r` (`pc + 4`) for the other instructions.

## Datapath

Every state computes from registers, so each path has at most one use of the ALU.

| Register | Content |
|----------|---------|
| `inst_r` | The instruction, 32 bits |
| `alu_res_r` | `rs1`, then the result, the address, the target or the load data |
| `rs2_r` | `rs2`, or the old value of a CSR |
| `pc_seq_next_r` | `pc + 4`: the next pc, and the link of JAL and JALR |
| `branch_taken_r` | Result of the comparison: branch taken, or the value of SLT, SLTU, SLTI, SLTIU |

- Source A of the ALU is `alu_res_r` or the pc. Source B is `rs2_r`, the immediate or 4.
- The controls of the ALU come from registers of the decoder. They are loaded one cycle ahead, for
  each use of the ALU: `pc + 4`, the instruction, the target of a branch, each step of a
  multiplication. There is no multiplexer by state in front of the adder.
- CSRRS uses OR. CSRRC uses AND with source A inverted. CSRRW needs no operation: its operand is
  already in `alu_res_r`.
- The register file is read when the instruction arrives and written in `S_WRITEBACK`. `x0` reads 0.

## ALU

One adder and one shifter serve every operation.

- **ADD, SUB**: `a - b = a + not b + 1`.
- **Comparisons**: the subtraction again. Its carry gives `a < b` unsigned. For a signed comparison,
  the most significant bit of both operands is inverted in front of the adder. BEQ and BNE use
  `a xor b`.
- **Shifts**: one arithmetic right shift. The fill bit is the sign for SRA and 0 for SRL. SLL
  reverses the bits, shifts right and reverses the result: `a << n = reverse(reverse(a) >> n)`.

`SHIFT_STEP` limits the shift of one pass. A shift of `n` bits makes
`P = max(1, ceil(n / min(SHIFT_STEP, ALU_WIDTH)))` passes. Each pass shifts `alu_res_r` again. The
shifter has `log2(SHIFT_STEP) + 1` stages (5 for 16 and for 32). With `SHIFT_STEP = 1`, it is one
multiplexer per bit, without the bit reversals.

## ALU of 8 bits

With `ALU_WIDTH = 8`, the ALU computes one byte per cycle: an operation takes 4 cycles.

- The low byte comes first. A right shift starts with the high byte.
- The carry, the bits shifted out and the equality are kept from one byte to the next.
- Each byte of the result is written in `alu_res_r` as it comes. A source byte is read before it is
  overwritten.
- The flags of the high byte decide a branch and SLT.

## Multiplication and division

`WardRV_fsm_muldiv` (`ZMMUL`, `M`) has no adder: it drives the ALU, one bit of `rs1` per ALU
operation. It works on the 64-bit register `{acc_r, alu_res_r}`. `rs2` stays in `rs2_r`. The unit adds
the high word `acc_r`, a step counter, the phase and the signs.

1. **Start**: loads the controls of the first operation. The result of the ALU is not used.
2. **Setup** (DIV, REM): a negative `rs1` is replaced by `-rs1`.
3. **32 steps**:
   - multiplication (shift and add, low bit of `rs1` first): `acc_r + (bit ? rs2 : 0)`, then the 64-bit
     register shifts right by one bit. When `rs1` is signed (MULH, MULHSU), the last step subtracts
     `rs2`;
   - division (non-restoring, high bit first): the remainder `R` becomes `2R + bit - |rs2|` when
     `R >= 0`, else `2R + bit + |rs2|`. The bit of the quotient is 1 when the new `R` is positive or 0.
4. **Fix** (REM, REMU): adds `|rs2|` to a negative remainder.
5. **Result** (all but MUL and DIVU): moves the high word, the quotient or the remainder to
   `alu_res_r`, and negates it when the signs ask for it.

`acc_r` is written already shifted by one bit, so there is no shifter in front of the adder. A
restoring division needs the old remainder once the sign of the new one is known: too late with an
ALU of 8 bits, which has already overwritten the low bytes. A non-restoring division does not.

The number of ALU operations `K` is 33 for MUL and DIVU, 34 for MULH, MULHSU and MULHU, 35 for DIV and
REMU, 36 for REM.

A division never traps. The results of the special cases are those of the M extension: a division by
zero gives a quotient of all ones and the remainder `rs1`, and `-2^31 / -1` gives the quotient `-2^31`
and the remainder 0.

## Fetch of the compressed instructions

With `C`, an instruction starts on any halfword, but the memory still gives words. `WardRV_fsm_fetch`
keeps the upper half of the last word in `half_r`.

| Position of the instruction | Reads |
|-----------------------------|-------|
| `pc(1) = 0`, compressed or 32 bits | 1 |
| `pc(1) = 1`, compressed, after the previous instruction | 0: it is in `half_r` |
| `pc(1) = 1`, compressed, after a jump, a taken branch, a trap or MRET | 1 |
| `pc(1) = 1`, 32 bits, after the previous instruction | 1: the next word |
| `pc(1) = 1`, 32 bits, after a jump, a taken branch, a trap or MRET | 2 |

- The function `expand_c` of [WardRV_decode_pkg](../hdl/fsm/WardRV_decode_pkg.vhd) turns a compressed
  instruction into its 32-bit instruction. The decoder, the register file and the trace see 32-bit
  instructions only.
- A reserved encoding, or an instruction of another extension (F, D, Zcb, RV64), becomes the word 0:
  an illegal instruction.
- The second read uses the `pc + 4` of the ALU as its address. With an ALU of 8 bits, it uses an
  incrementer of 30 bits.
- The next pc of a compressed instruction is `pc + 2`, without another adder: bit 1 is inverted, and
  the other bits are those of the pc or of `pc + 4`.
- There is no prefetch. A store to the code is seen by the next instruction, except in the halfword
  of `half_r`: FENCE.I (Zifencei) is not implemented.

## Data accesses

- The request is registered at the end of `S_EXECUTE`. The core holds it, with its address, byte
  enables and data, until `ready`.
- A byte to store is copied on the four lanes, a halfword on both halves. The byte enables select the
  lanes.
- `dmem2sbi` turns the request into one SBI access per enabled byte. It takes 6 cycles with a target
  that answers at once: one to see the request, one per byte lane, one to answer.
- With `ALU_WIDTH = 8`, the core makes one request per byte itself, 2 cycles each. `sbi_WardRV_fsm`
  then has no bridge and no data alignment.

## Traps

**Interrupts** are taken at the end of an instruction. An interrupt needs `mstatus.MIE`, its enable in
`mie` and its pending bit in `mip`. The enables written by the instruction count at once: no trap comes
after the instruction that clears them, and a pending interrupt is taken right after the instruction
that sets them. This is also true for MRET: the trap comes before the instruction at `mepc`.

**Exceptions** are found at the end of `S_EXECUTE`, or in `S_BRANCH` for the target of a taken branch.
The instruction is abandoned: no register, CSR nor memory write. By priority:

1. Illegal instruction (`mcause = 2`):
   - an opcode, a `funct3` or a `funct7` that the core does not implement, FENCE.I included;
   - a compressed instruction without `C`, a multiplication or a division without its generic;
   - a SYSTEM instruction other than the CSR instructions, ECALL, EBREAK, MRET, WFI, or DRET in
     debug mode;
   - an access to a CSR that does not exist, or a write to a read-only CSR (address bits 11..10 = 11).
2. ECALL (`mcause = 11`), or misaligned target of a jump or of a taken branch (`mcause = 0`). Never
   with `C`.
3. Misaligned load (`mcause = 4`) or store (`mcause = 6`): a halfword on an odd address, a word not on
   a multiple of 4.

The function `is_illegal` of [WardRV_decode_pkg](../hdl/fsm/WardRV_decode_pkg.vhd) lists the legal
encodings.

The breakpoint exception (`mcause = 3`, `EBREAK_EXCEPTION`) goes to `S_TRAP` from `S_EXECUTE`, or from
the first cycle of `S_MEMORY` for a load / store trigger. The access is not made. In debug mode, an
exception does not trap: see [debug-unit.md](debug-unit.md#halt-access-resume).

## Majority vote of the interfaces

`WardRV_pkg` gives a function `vote(i0, i1, i2)` for each interface record: `imem_ini_t`, `imem_tgt_t`,
`dmem_ini_t` and `dmem_tgt_t`. Each bit of the result has the value of at least two copies. Use it for
a triple modular redundancy (TMR) of `WardRV_fsm`: three cores in lockstep. The vote is the TMR decoder
of `ft_pkg` ([asylum-utils-pkg](https://github.com/deuskane/asylum-utils-pkg)).
