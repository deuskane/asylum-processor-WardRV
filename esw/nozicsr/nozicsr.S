// ----------------------------------------------------------------------------
// Firmware of the test of a core without Zicsr (target sim_nozicsr_csr,
// sim/wardrv/tb_WardRV.vhd, generic ZICSR = false)
//
// Without Zicsr, the CSR instructions, MRET and ECALL are NOPs : the
// destination register keeps its value, the program goes on with the next
// instruction, and no interrupt is taken (mstatus.MIE can not be set).
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2 to 7 : csrrw, csrrs, csrrc, csrrwi, csrrsi, csrrci do not write rd
//   8      : the write of mtvec / mstatus / mie then a read give nothing
//   9      : mret goes on with the next instruction
//   10     : meip_i pending during 4 instructions : no trap
//   11     : mtip_i pending during 4 instructions : no trap
//   12     : ecall goes on with the next instruction
//
// Build : make (needs a RISC-V toolchain), nozicsr.hex / nozicsr.lst committed
// ----------------------------------------------------------------------------

.equ MEIP_ADDR,     0x80300000    // tb_WardRV : meip_i <= wdata(0) at the next fetch
.equ MTIP_ADDR,     0x80300004    // tb_WardRV : mtip_i <= wdata(0) at the next fetch
.equ TOHOST_ADDR,   0x80200000    // tb_WardRV : 1 = pass, other = fail
.equ MARK,          0x5A5A1234    // Value of rd before the CSR instruction

.macro nop_csr number, inst:vararg
    li    t6, \number
    li    a0, MARK
    \inst
    li    a1, MARK
    bne   a0, a1, fail
.endm

.global _start
_start:
    li    a2, -1
    nop_csr 2, csrrw  a0, mscratch, a2
    nop_csr 3, csrrs  a0, misa, a2
    nop_csr 4, csrrc  a0, mhartid, a2
    nop_csr 5, csrrwi a0, mscratch, 31
    nop_csr 6, csrrsi a0, mstatus, 8
    nop_csr 7, csrrci a0, mie, 1

    // 8 : nothing is written
    li    t6, 8
    la    a3, handler
    csrw  mtvec, a3
    li    a3, 0x8
    csrw  mstatus, a3
    li    a3, 0x800
    csrw  mie, a3
    li    a0, MARK
    csrr  a0, mie
    li    a1, MARK
    bne   a0, a1, fail

    // 9 : mret is a NOP
    li    t6, 9
    la    a3, fail
    csrw  mepc, a3
    mret
    nop

    // 10 : no interrupt
    li    t6, 10
    li    a0, MEIP_ADDR
    li    a3, 1
    sw    a3, 0(a0)               // meip_i = 1 from the next instruction
    nop
    nop
    nop
    nop
    sw    zero, 0(a0)             // meip_i = 0

    // 11 : no timer interrupt
    li    t6, 11
    li    a0, MTIP_ADDR
    sw    a3, 0(a0)               // mtip_i = 1 from the next instruction
    nop
    nop
    nop
    nop
    sw    zero, 0(a0)             // mtip_i = 0

    // 12 : ecall is a NOP
    li    t6, 12
    li    a0, MARK
    ecall
    li    a1, MARK
    bne   a0, a1, fail

pass:
    li    t6, 1                   // tohost = 1 : pass
fail:
    li    a1, TOHOST_ADDR
    sw    t6, 0(a1)               // else the number of the failing check
1:  j     1b

// Never entered : a trap reports the check in progress
handler:
    j     fail
