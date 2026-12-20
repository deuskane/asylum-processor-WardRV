// ----------------------------------------------------------------------------
// Firmware of the M extension test (target sim_m, sim/tb_WardRV.vhd, M = true)
//
// The multiplications and divisions are computed by WardRV_fsm_muldiv (34
// cycles of S_EXECUTE). The divisions never trap : the M extension defines
// the results of a division by zero and of the overflow.
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2  : DIV  of the 4 combinations of signs (rounded toward zero)
//   3  : REM  of the 4 combinations of signs (sign of the dividend)
//   4  : DIVU, REMU of values with bit 31 set
//   5  : division by zero : DIV -1, DIVU all ones, REM / REMU the dividend
//   6  : overflow : DIV -2^31 / -1 = -2^31, REM 0
//   7  : divisor -2^31
//   8  : rd = rs1 = rs2 (div a0, a0, a0)    9 : rd = x0 (not written)
//   10 : MUL and MULH, a division right after a multiplication
//   11 : misa with the M bit
//
// Build : make (needs a RISC-V toolchain), m_fw.hex / m_fw.lst committed
// ----------------------------------------------------------------------------

.equ TOHOST_ADDR,    0x80200000   // tb_WardRV : 1 = pass, other = fail
.equ MISA_M,         0x00001000   // Bit 12 of misa

// Registers
//   a1 : TOHOST_ADDR     t6 : number of the current check (written in tohost on a failure)

// rd <= op(rs1, rs2) and compare with the expected value
.macro check number, op, a, b, expected
    li    t6, \number
    li    a2, \a
    li    a3, \b
    \op   a0, a2, a3
    li    a4, \expected
    bne   a0, a4, fail
.endm

.section .text
.global _start
_start:
    li    a1, TOHOST_ADDR

    check 2,  div,  20,         6,          3
    check 2,  div,  -20,        6,          -3
    check 2,  div,  20,         -6,         -3
    check 2,  div,  -20,        -6,         3
    check 3,  rem,  20,         6,          2
    check 3,  rem,  -20,        6,          -2
    check 3,  rem,  20,         -6,         2
    check 3,  rem,  -20,        -6,         -2

    check 4,  divu, 0xFFFFFFFF, 3,          0x55555555
    check 4,  remu, 0xFFFFFFFF, 3,          0
    check 4,  divu, 0x80000000, 0xFFFFFFFF, 0
    check 4,  remu, 0x80000000, 0xFFFFFFFF, 0x80000000
    check 4,  divu, 0xFFFFFFFE, 0x80000000, 1
    check 4,  remu, 0xFFFFFFFE, 0x80000000, 0x7FFFFFFE

    check 5,  div,  -20,        0,          -1
    check 5,  divu, 20,         0,          0xFFFFFFFF
    check 5,  rem,  -20,        0,          -20
    check 5,  remu, 0x80000000, 0,          0x80000000

    check 6,  div,  0x80000000, -1,         0x80000000
    check 6,  rem,  0x80000000, -1,         0

    check 7,  div,  7,          0x80000000, 0
    check 7,  rem,  7,          0x80000000, 7
    check 7,  div,  0x80000000, 0x80000000, 1
    check 7,  rem,  0x80000000, 0x80000000, 0
    check 7,  div,  0x80000001, 0x80000000, 0
    check 7,  rem,  0x80000001, 0x80000000, 0x80000001

    // 8 : rd = rs1 = rs2
    li    t6, 8
    li    a0, -12345
    div   a0, a0, a0
    li    a4, 1
    bne   a0, a4, fail
    li    a0, -12345
    rem   a0, a0, a0
    bnez  a0, fail

    // 9 : rd = x0
    li    t6, 9
    li    a2, 100
    li    a3, 7
    div   x0, a2, a3
    bnez  x0, fail

    // 10 : (-7 x 3) / 4 = -5 rem -1
    check 10, mul,  -7,         3,          -21
    check 10, mulh, 0x80000000, 0x80000000, 0x40000000
    li    t6, 10
    li    a2, -7
    li    a3, 3
    mul   a0, a2, a3
    li    a3, 4
    div   a5, a0, a3
    rem   a0, a0, a3
    li    a4, -5
    bne   a5, a4, fail
    li    a4, -1
    bne   a0, a4, fail

    // 11 : misa.M = 1
    li    t6, 11
    csrr  a0, misa
    li    a4, MISA_M
    and   a0, a0, a4
    beqz  a0, fail

pass:
    li    t6, 1                   // tohost = 1 : pass
fail:
    sw    t6, 0(a1)               // else the number of the failing check
1:  j     1b
