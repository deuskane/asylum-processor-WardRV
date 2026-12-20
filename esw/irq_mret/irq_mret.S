// ----------------------------------------------------------------------------
// Firmware of the interrupt after MRET test (target sim_irq_mret,
// sim/tb_WardRV.vhd)
//
// The testbench drives meip_i : a store at MEIP_ADDR sets meip_i to the bit 0
// of the stored data at the next instruction fetch.
//
// mret with mstatus.MPIE = 1 while the interrupt is pending (MIE = 0 before
// it) : MIE <= MPIE enables the interrupt, which is taken right after the
// mret (priv spec 3.1.9), before the first instruction at its target : the
// trap has mepc = target of the mret and the handler sees the marker not yet
// incremented.
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2 : no trap while MIE = 0 (interrupt pending before the mret)
//   3 : one trap after the mret, taken before the marker, mepc = ret,
//       mcause = external interrupt, mstatus in the handler MPIE = 1, MIE = 0
//
// Build : make (needs a RISC-V toolchain), irq_mret_fw.hex / .lst committed
// ----------------------------------------------------------------------------

.equ MEIP_ADDR,     0x80300000    // tb_WardRV : meip_i <= wdata(0) at the next fetch
.equ TOHOST_ADDR,   0x80200000    // tb_WardRV : 1 = pass, other = fail
.equ MIE_MEIE,      0x800         // mie.MEIE     (bit 11)
.equ MSTATUS_MPIE,  0x1880        // mstatus : MPP = 3, MPIE = 1, MIE = 0
.equ MCAUSE_MEI,    0x8000000B    // mcause : machine external interrupt

// Registers
//   a0 : MEIP_ADDR             a1 : TOHOST_ADDR         a3 : 1
//   a7 : MSTATUS_MPIE          s2 : MCAUSE_MEI
//   s4 : number of traps       s5 : marker, incremented at the target of the mret
//   s6, s7, s8, s9 : mepc, mstatus, mcause and marker saved by the handler
//   t6 : number of the current check (written in tohost on a failure)

.section .text
.global _start
_start:
    li    a0, MEIP_ADDR
    li    a1, TOHOST_ADDR
    li    a3, 1
    li    a7, MSTATUS_MPIE
    li    s2, MCAUSE_MEI
    li    s4, 0
    li    s5, 0
    li    s9, -1
    la    a2, handler
    csrw  mtvec, a2
    li    a4, MIE_MEIE
    csrw  mie, a4                 // MEIE = 1
    csrw  mstatus, a7             // MPIE = 1, MIE = 0
    la    a6, ret
    csrw  mepc, a6

    // 2 : interrupt pending, MIE = 0 : no trap
    li    t6, 2
    sw    a3, 0(a0)               // meip_i = 1 from the next instruction
    nop
    nop
    bnez  s4, fail

    // 3 : mret enables the interrupt (MIE <= MPIE) : trap right after it
    li    t6, 3
    mret                          // trap, mepc = ret
ret:
    addi  s5, s5, 1               // marker
    li    a5, 1
    bne   s4, a5, fail            // one trap
    bnez  s9, fail                // taken before the marker
    la    a6, ret
    bne   s6, a6, fail            // mepc
    bne   s7, a7, fail            // mstatus in the handler : MPIE = 1, MIE = 0
    bne   s8, s2, fail            // mcause

pass:
    sw    a3, 0(a1)               // tohost = 1 : pass
1:  j     1b

fail:
    sw    t6, 0(a1)               // tohost = number of the failing check
1:  j     1b

// Trap handler : count the trap, save mepc, mstatus, mcause and the marker,
// clear meip_i
handler:
    addi  s4, s4, 1
    csrr  s6, mepc
    csrr  s7, mstatus
    csrr  s8, mcause
    mv    s9, s5
    sw    zero, 0(a0)             // meip_i = 0
    mret
