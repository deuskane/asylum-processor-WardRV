// ----------------------------------------------------------------------------
// Firmware of the Zmmul test (target sim_zmmul, sim/tb_WardRV.vhd, ZMMUL = true)
//
// The multiplications are computed by WardRV_fsm_muldiv (34 cycles of
// S_EXECUTE), the divisions are illegal instructions (no M extension).
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2  : MUL    low word,  signs mixed        3  : MULH   both signed
//   4  : MULHSU rs1 signed, rs2 unsigned      5  : MULHU  both unsigned
//   6  : MULH   -2^31 x -2^31 = 2^62          7  : MULHSU -1 x 0xFFFFFFFF
//   8  : rd = rs1 = rs2 (mul a0, a0, a0)      9  : rd = x0 (not written)
//   10 : 0 and 1 as operands, MULHU of 0xFFFFFFFF x 0xFFFFFFFF
//   11 : back-to-back dependent multiplications
//   illegal (one trap, mepc, mcause = 2, rd not written) :
//   12 : DIV    13 : DIVU    14 : REM    15 : REMU
//   16 : misa without the M bit (Zmmul has no misa bit)
//
// Build : make (needs a RISC-V toolchain), zmmul_fw.hex / zmmul_fw.lst committed
// ----------------------------------------------------------------------------

.equ TOHOST_ADDR,    0x80200000   // tb_WardRV : 1 = pass, other = fail
.equ MCAUSE_ILLEGAL, 2
.equ MARK,           0x5A5A1234   // Value of rd before an illegal instruction
.equ MISA_M,         0x00001000   // Bit 12 of misa

// Registers
//   a1 : TOHOST_ADDR     s4 : number of traps     s6, s8 : mepc, mcause saved
//   t6 : number of the current check (written in tohost on a failure)

// rd <= op(rs1, rs2) and compare with the expected value
.macro check number, op, a, b, expected
    li    t6, \number
    li    a2, \a
    li    a3, \b
    \op   a0, a2, a3
    li    a4, \expected
    bne   a0, a4, fail
.endm

// One trap : mepc = the instruction, mcause = 2, rd (a0) not written
.macro illegal number, inst:vararg
    li    t6, \number
    li    s4, 0
    li    a0, MARK
1:  \inst
    li    a5, 1
    bne   s4, a5, fail
    la    a6, 1b
    bne   s6, a6, fail
    li    a6, MCAUSE_ILLEGAL
    bne   s8, a6, fail
    li    a6, MARK
    bne   a0, a6, fail
.endm

.section .text
.global _start
_start:
    li    a1, TOHOST_ADDR
    la    a2, handler
    csrw  mtvec, a2

    // -7 x 3 = -21
    check 2,  mul,    0xFFFFFFF9, 0x00000003, 0xFFFFFFEB
    // 0x12345678 x -0x789ABCDF (both signed) : high word
    check 3,  mulh,   0x12345678, 0x87654321, 0xF76C768D
    // -0x12345678 x 0x87654321 (rs2 unsigned)
    check 4,  mulhsu, 0xEDCBA988, 0x87654321, 0xF65F32FA
    check 5,  mulhu,  0x12345678, 0x87654321, 0x09A0CD05
    check 6,  mulh,   0x80000000, 0x80000000, 0x40000000
    check 7,  mulhsu, 0xFFFFFFFF, 0xFFFFFFFF, 0xFFFFFFFF

    // 8 : rd = rs1 = rs2 : 0x10001 x 0x10001 = 0x100020001
    li    t6, 8
    li    a0, 0x00010001
    mul   a0, a0, a0
    li    a4, 0x00020001
    bne   a0, a4, fail
    li    a0, 0x00010001
    mulhu a0, a0, a0
    li    a4, 1
    bne   a0, a4, fail

    // 9 : rd = x0
    li    t6, 9
    li    a2, 3
    mul   x0, a2, a2
    bnez  x0, fail

    check 10, mul,    0x00000000, 0xFFFFFFFF, 0x00000000
    check 10, mulh,   0x00000001, 0xFFFFFFFF, 0xFFFFFFFF
    check 10, mulhu,  0x00000001, 0xFFFFFFFF, 0x00000000
    check 10, mulhu,  0xFFFFFFFF, 0xFFFFFFFF, 0xFFFFFFFE
    check 10, mul,    0xFFFFFFFF, 0xFFFFFFFF, 0x00000001

    // 11 : 3^5 = 243, each product uses the previous one
    li    t6, 11
    li    a2, 3
    mv    a0, a2
    mul   a0, a0, a2
    mul   a0, a0, a2
    mul   a0, a0, a2
    mul   a0, a0, a2
    li    a4, 243
    bne   a0, a4, fail

    li    a2, 100
    li    a3, 7
    illegal 12, .word 0x02d64533         // div   a0, a2, a3
    illegal 13, .word 0x02d65533         // divu  a0, a2, a3
    illegal 14, .word 0x02d66533         // rem   a0, a2, a3
    illegal 15, .word 0x02d67533         // remu  a0, a2, a3

    // 16 : misa.M = 0
    li    t6, 16
    csrr  a0, misa
    li    a4, MISA_M
    and   a0, a0, a4
    bnez  a0, fail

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
