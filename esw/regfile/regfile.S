// ----------------------------------------------------------------------------
// Firmware of the register file tests (targets sim_rv32i_regfile and
// sim_rv32e_regfile, sim/wardrv/tb_WardRV.vhd)
//
// One source, two programs : x1 to x31 for RV32I, x1 to x15 for RV32E
// (__riscv_32e). All the registers are written, x1 (pointer) last, then
// stored in memory : if two registers share a word of the register file, the
// last write destroys the other value.
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2      : misa = 0x40000100 (RV32I) / 0x40000010 (RV32E), read-only
//   3      : x0 reads 0 after a write
//   n + 32 : xn (n = 2 ..) does not hold its value
//   n + 64 : xn (n = 2 ..) does not hold the complement of its value
//
// Build : make (needs a RISC-V toolchain), *.hex / *.lst committed
// ----------------------------------------------------------------------------

.equ TOHOST_ADDR,   0x80200000    // tb_WardRV : 1 = pass, other = fail

#ifdef __riscv_32e
.equ MISA_VALUE,    0x40000010    // MXL = 1 (32 bits), E
#define REGISTERS   2,3,4,5,6,7,8,9,10,11,12,13,14,15
#else
.equ MISA_VALUE,    0x40000100    // MXL = 1 (32 bits), I
#define REGISTERS   2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31
#endif

// Value of xn (n on 8 bits, and its complement), xor mask
.macro value reg, n, mask
    li    \reg, (0x01000100 * \n + 0x00FF00FF - 0x00010001 * \n) ^ \mask
.endm

// Write x2 .., then x1 = buffer, store, check
.macro check_registers mask, number
    .irp  n, REGISTERS
      value x\n, \n, \mask
    .endr
    la    x1, buffer
    .irp  n, REGISTERS
      sw  x\n, 4*\n(x1)
    .endr
    .irp  n, REGISTERS
      li    x2, \n + \number      // number of the check
      lw    x3, 4*\n(x1)
      value x4, \n, \mask
      bne   x3, x4, fail
    .endr
.endm

.section .text
.global _start
_start:
    // 2 : misa
    li    x2, 2
    li    x3, -1
    csrw  misa, x3
    csrr  x3, misa
    li    x4, MISA_VALUE
    bne   x3, x4, fail

    // 3 : x0
    li    x2, 3
    addi  x0, x0, 5
    bnez  x0, fail

    check_registers 0x00000000, 32
    check_registers 0xFFFFFFFF, 64

pass:
    li    x2, 1                   // tohost = 1 : pass
fail:
    li    x3, TOHOST_ADDR
    sw    x2, 0(x3)               // else the number of the failing check
1:  j     1b

.balign 4
buffer:
    .space 4*32
