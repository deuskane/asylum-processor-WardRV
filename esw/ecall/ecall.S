// ----------------------------------------------------------------------------
// Firmware of the environment call test (target sim_ecall, sim/tb_WardRV.vhd)
//
// ECALL raises the environment call exception (mcause = 11) : the trap is
// taken instead of the instruction, mepc is the address of the ECALL, and
// the handler returns after it (mepc + 4).
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2 : ecall with mstatus.MIE = 1 : one trap, mcause = 11, mepc = address of
//       the ecall, mstatus.MPIE = 1 and MIE = 0 in the handler, MIE = 1 after
//       mret ; the instruction after the ecall runs once, after the trap
//   3 : ecall with mstatus.MIE = 0 : the exception is not masked (trap),
//       mstatus.MPIE = 0 in the handler
//   4 : mtval = 0 after the trap
//
// Build : make (needs a RISC-V toolchain), ecall_fw.hex / ecall_fw.lst committed
// ----------------------------------------------------------------------------

.equ TOHOST_ADDR,   0x80200000    // tb_WardRV : 1 = pass, other = fail
.equ MSTATUS_MIE,   0x8           // mstatus.MIE  (bit 3)
.equ MSTATUS_T1,    0x1880        // handler, MIE was 1 : MPP = 3, MPIE = 1, MIE = 0
.equ MSTATUS_T0,    0x1800        // handler, MIE was 0 : MPP = 3, MPIE = 0, MIE = 0
.equ MSTATUS_MRET,  0x1888        // after mret, MIE was 1 : MPP = 3, MPIE = 1, MIE = 1
.equ MCAUSE_ECALL,  11            // mcause : environment call from M-mode

// Registers
//   a1 : TOHOST_ADDR          a3 : 1                   s2 : MCAUSE_ECALL
//   s4 : number of traps      s5 : marker, incremented after each trap return
//   s6, s7, s8, s9 : mepc, mstatus, mcause and marker saved by the handler
//   t6 : number of the current check (written in tohost on a failure)

.section .text
.global _start
_start:
    li    a1, TOHOST_ADDR
    li    a3, 1
    li    s2, MCAUSE_ECALL
    li    s4, 0
    li    s5, 0
    la    a2, handler
    csrw  mtvec, a2

    // 2 : ecall with mstatus.MIE = 1
    li    t6, 2
    csrsi mstatus, MSTATUS_MIE    // MIE = 1
ecall2:
    ecall                         // trap, mepc = ecall2, back to ret2
ret2:
    addi  s5, s5, 1               // marker : runs once, after the trap
    li    a5, 1
    bne   s4, a5, fail            // one trap
    bne   s5, a5, fail            // the marker ran once
    bnez  s9, fail                // trap taken before the marker
    la    a6, ecall2
    bne   s6, a6, fail            // mepc = address of the ecall
    li    a6, MSTATUS_T1
    bne   s7, a6, fail            // mstatus in the handler
    bne   s8, s2, fail            // mcause
    csrr  s3, mstatus
    li    a6, MSTATUS_MRET
    bne   s3, a6, fail            // mstatus after mret

    // 3 : ecall with mstatus.MIE = 0 : not masked
    li    t6, 3
    csrci mstatus, MSTATUS_MIE    // MIE = 0
ecall3:
    ecall
    li    a5, 2
    bne   s4, a5, fail            // second trap
    la    a6, ecall3
    bne   s6, a6, fail            // mepc
    li    a6, MSTATUS_T0
    bne   s7, a6, fail            // mstatus in the handler : MPIE = 0
    bne   s8, s2, fail            // mcause

    // 4 : mtval = 0
    li    t6, 4
    csrr  s3, mtval
    bnez  s3, fail

pass:
    sw    a3, 0(a1)               // tohost = 1 : pass
1:  j     1b

fail:
    sw    t6, 0(a1)               // tohost = number of the failing check
1:  j     1b

// Trap handler : count the trap, save mepc, mstatus, mcause and the marker,
// return after the ecall (mepc + 4)
handler:
    addi  s4, s4, 1
    csrr  s6, mepc
    csrr  s7, mstatus
    csrr  s8, mcause
    mv    s9, s5
    addi  t0, s6, 4
    csrw  mepc, t0
    mret
