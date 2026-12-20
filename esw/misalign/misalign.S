// ----------------------------------------------------------------------------
// Firmware of the misaligned address test (target sim_misalign, sim/tb_WardRV.vhd)
//
// A load / store whose address is not aligned on its size, a jump or a taken
// branch whose target is not aligned on 4 bytes raises an exception from
// S_EXECUTE : mepc = address of the instruction, no register nor memory
// written. The handler returns after it (mepc + 4).
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2 to 6  : LH, LHU, LW (+1, +2, +3) misaligned : mcause = 4, rd not written
//   7, 8    : SH, SW misaligned : mcause = 6, memory not written
//   9       : LB / LBU / SB at any address, LH / SH at +2, LW at +0 : no trap
//   10      : JALR to an address with bit 1 set : mcause = 0, rd not written
//   11      : JALR to an address with bit 0 set : no trap (bit 0 cleared)
//   12      : JAL with an offset of 6 : mcause = 0, rd not written
//   13      : taken branch with an offset of 6 : mcause = 0
//   14      : not taken branch with an offset of 6 : no trap
//
// Build : make (needs a RISC-V toolchain), misalign_fw.hex / misalign_fw.lst committed
// ----------------------------------------------------------------------------

.equ TOHOST_ADDR,    0x80200000   // tb_WardRV : 1 = pass, other = fail
.equ MCAUSE_INST,    0            // instruction address misaligned
.equ MCAUSE_LOAD,    4            // load address misaligned
.equ MCAUSE_STORE,   6            // store address misaligned
.equ MARK,           0x5A5A1234   // Value of rd before the instruction

// Registers
//   a1 : TOHOST_ADDR     a2 : buf     a3 : MARK
//   s4 : number of traps     s6, s8 : mepc, mcause saved
//   t6 : number of the current check (written in tohost on a failure)

// One trap : mepc = the instruction, mcause = \cause
.macro trap number, cause, inst:vararg
    li    t6, \number
    li    s4, 0
1:  \inst
    li    a5, 1
    bne   s4, a5, fail
    la    a6, 1b
    bne   s6, a6, fail
    li    a6, \cause
    bne   s8, a6, fail
.endm

// No trap
.macro legal number, inst:vararg
    li    t6, \number
    li    s4, 0
    \inst
    bnez  s4, fail
.endm

.section .text
.global _start
_start:
    li    a1, TOHOST_ADDR
    la    a2, buf
    li    a3, MARK
    la    t0, handler
    csrw  mtvec, t0

    // 2 to 6 : misaligned loads, rd not written
    mv    a0, a3
    trap  2, MCAUSE_LOAD, lh  a0, 1(a2)
    bne   a0, a3, fail
    trap  3, MCAUSE_LOAD, lhu a0, 3(a2)
    bne   a0, a3, fail
    trap  4, MCAUSE_LOAD, lw  a0, 1(a2)
    bne   a0, a3, fail
    trap  5, MCAUSE_LOAD, lw  a0, 2(a2)
    bne   a0, a3, fail
    trap  6, MCAUSE_LOAD, lw  a0, 3(a2)
    bne   a0, a3, fail

    // 7, 8 : misaligned stores, memory not written
    trap  7, MCAUSE_STORE, sh a3, 1(a2)
    trap  8, MCAUSE_STORE, sw a3, 2(a2)
    li    t6, 8
    lw    a0, 0(a2)
    li    a6, 0x44332211
    bne   a0, a6, fail
    lw    a0, 4(a2)
    li    a6, 0x88776655
    bne   a0, a6, fail

    // 9 : aligned accesses
    legal 9, lb  a0, 1(a2)
    li    a6, 0x22
    bne   a0, a6, fail
    legal 9, lbu a0, 3(a2)
    li    a6, 0x44
    bne   a0, a6, fail
    legal 9, lh  a0, 2(a2)
    li    a6, 0x4433
    bne   a0, a6, fail
    legal 9, sb  a3, 5(a2)       // byte 0x34 at +5
    legal 9, sh  a3, 6(a2)       // halfword 0x1234 at +6
    legal 9, lw  a0, 4(a2)
    li    a6, 0x12343455
    bne   a0, a6, fail

    // 10 : JALR target with bit 1 set
    la    t0, tgt10
    addi  t0, t0, 2
    mv    ra, a3
    trap  10, MCAUSE_INST, jalr ra, 0(t0)
    bne   ra, a3, fail
    j     next10
tgt10:
    j     fail
next10:

    // 11 : JALR target with bit 0 set : bit 0 cleared, no trap
    la    t0, tgt11
    addi  t0, t0, 1
    legal 11, jalr ra, 0(t0)
    j     fail                    // not reached
tgt11:
    bnez  s4, fail
    la    a6, tgt11 - 8           // ra = address of the jalr + 4
    bne   ra, a6, fail

    // 12 : JAL with an offset of 6
    mv    ra, a3
    trap  12, MCAUSE_INST, .word 0x006000ef   // jal ra, . + 6
    bne   ra, a3, fail

    // 13 : taken branch with an offset of 6
    trap  13, MCAUSE_INST, .word 0x00000363   // beq x0, x0, . + 6

    // 14 : not taken branch with an offset of 6
    legal 14, .word 0x00001363                // bne x0, x0, . + 6

pass:
    li    t6, 1                   // tohost = 1 : pass
fail:
    sw    t6, 0(a1)               // else the number of the failing check
1:  j     1b

// Trap handler : count the trap, save mepc and mcause, return after the
// instruction (mepc + 4)
handler:
    addi  s4, s4, 1
    csrr  s6, mepc
    csrr  s8, mcause
    addi  t0, s6, 4
    csrw  mepc, t0
    mret

.section .data
.balign 4
buf:
    .word 0x44332211
    .word 0x88776655
