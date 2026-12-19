// ----------------------------------------------------------------------------
// Firmware of the illegal instruction test (target sim_illegal, sim/tb_WardRV.vhd)
//
// An illegal instruction raises the exception from S_EXECUTE : mcause = 2,
// mepc = address of the instruction, mtval = 0, no register written. The
// handler returns after it (mepc + 4).
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   illegal (one trap, mepc, mcause = 2) :
//   2  : the word 0             3  : MUL (M extension)    4  : compressed (c.nop)
//   5  : SLLI with shamt(5)     6  : SLL with funct7 = 0100000
//   7  : LD (load funct3 = 011) 8  : SD (store funct3 = 011)
//   9  : branch funct3 = 010    10 : FENCE.I (Zifencei)   11 : SYSTEM funct3 = 100
//   12 : read of a CSR that does not exist (mcycle) : rd not written
//   13 : write of a read-only CSR (mhartid)
//   14 : DRET out of the debug mode   15 : SRET (no S-mode)
//   16 : ECALL with rd /= 0
//   legal (no trap) :
//   20 : FENCE, WFI             21 : mvendorid, marchid, mimpid, mstatush read 0
//   22 : read of mhartid without write (csrrs / csrrsi with x0 / 0)
//   23 : mtval = 0 after the traps
//
// Build : make (needs a RISC-V toolchain), illegal_fw.hex / illegal_fw.lst committed
// ----------------------------------------------------------------------------

.equ TOHOST_ADDR,    0x80200000   // tb_WardRV : 1 = pass, other = fail
.equ MCAUSE_ILLEGAL, 2
.equ MARK,           0x5A5A1234   // Value of rd before the instruction
.equ HARTID,         0x900DC0DE   // C_HARTID of tb_WardRV

// Registers
//   a1 : TOHOST_ADDR     s4 : number of traps     s6, s8 : mepc, mcause saved
//   t6 : number of the current check (written in tohost on a failure)

// One trap : mepc = the instruction, mcause = 2
.macro illegal number, inst:vararg
    li    t6, \number
    li    s4, 0
1:  \inst
    li    a5, 1
    bne   s4, a5, fail
    la    a6, 1b
    bne   s6, a6, fail
    li    a6, MCAUSE_ILLEGAL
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
    la    a2, handler
    csrw  mtvec, a2

    illegal 2,  .word 0x00000000         // the word 0
    illegal 3,  .word 0x02c58533         // mul   a0, a1, a2
    illegal 4,  .word 0x00010001         // c.nop (bits 1..0 = 01)
    illegal 5,  .word 0x02051513         // slli  a0, a0, 32
    illegal 6,  .word 0x40b51533         // sll   with funct7 = 0100000
    illegal 7,  .word 0x0005b503         // ld    a0, 0(a1)
    illegal 8,  .word 0x00a5b023         // sd    a0, 0(a1)
    illegal 9,  .word 0x00002063         // branch funct3 = 010
    illegal 10, .word 0x0000100f         // fence.i
    illegal 11, .word 0x00004073         // SYSTEM funct3 = 100

    // 12 : CSR that does not exist : rd not written
    li    a0, MARK
    illegal 12, .word 0xb0002573         // csrr  a0, mcycle
    li    a6, MARK
    bne   a0, a6, fail

    illegal 13, .word 0xf1451073         // csrw  mhartid, a0
    illegal 14, .word 0x7b200073         // dret
    illegal 15, .word 0x10200073         // sret
    illegal 16, .word 0x000000f3         // ecall with rd = x1

    legal   20, fence
    legal   20, wfi

    // 21 : CSRs of the machine mode that read 0
    li    a0, MARK
    legal   21, csrr a0, mvendorid
    bnez  a0, fail
    li    a0, MARK
    legal   21, csrr a0, marchid
    bnez  a0, fail
    li    a0, MARK
    legal   21, csrr a0, mimpid
    bnez  a0, fail
    li    a0, MARK
    legal   21, csrr a0, mstatush
    bnez  a0, fail

    // 22 : read of a read-only CSR without write
    li    a6, HARTID
    legal   22, csrrs  a0, mhartid, x0
    bne   a0, a6, fail
    legal   22, csrrsi a0, mhartid, 0
    bne   a0, a6, fail

    // 23 : mtval read-only 0
    li    t6, 23
    csrr  a0, mtval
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
