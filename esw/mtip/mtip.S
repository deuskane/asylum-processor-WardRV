// ----------------------------------------------------------------------------
// Firmware of the timer interrupt test (target sim_mtip, sim/tb_WardRV.vhd)
//
// The testbench drives mtip_i and meip_i : a store at MTIP_ADDR (MEIP_ADDR)
// sets mtip_i (meip_i) to the bit 0 of the stored data at the next
// instruction fetch, so the interrupt is pending during the instruction that
// follows the store. In a SoC, mtip_i comes from a timer (mtime >= mtimecmp).
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2 : mtip_i pending, mie.MTIE = 0 : no trap, mip.MTIP reads 1
//   3 : csrs mie, MTIE with the interrupt pending : trap right after it,
//       mcause = 0x80000007, mepc = next instruction
//   4 : external and timer interrupts pending together : the external one
//       first (mcause = 0x8000000B), then the timer one (after the
//       instruction at mepc : no interrupt is taken at the end of mret)
//   5 : WARL : mie written with all ones reads back MEIE and MTIE
//
// Build : make (needs a RISC-V toolchain), mtip_fw.hex / mtip_fw.lst committed
// ----------------------------------------------------------------------------

.equ MEIP_ADDR,     0x80300000    // tb_WardRV : meip_i <= wdata(0) at the next fetch
.equ MTIP_ADDR,     0x80300004    // tb_WardRV : mtip_i <= wdata(0) at the next fetch
.equ TOHOST_ADDR,   0x80200000    // tb_WardRV : 1 = pass, other = fail
.equ MSTATUS_MIE,   0x8           // mstatus.MIE (bit 3)
.equ MIE_MTIE,      0x80          // mie.MTIE    (bit 7)
.equ MIE_MEIE,      0x800         // mie.MEIE    (bit 11)
.equ MIE_ALL,       0x880         // MEIE and MTIE
.equ MCAUSE_MTI,    0x80000007    // mcause : machine timer interrupt
.equ MCAUSE_MEI,    0x8000000B    // mcause : machine external interrupt

// Registers
//   a0 : MEIP_ADDR            a1 : TOHOST_ADDR         a2 : MTIP_ADDR
//   a3 : 1                    a4 : MIE_MTIE
//   s4 : number of traps      s5 : marker, incremented after each trap return
//   s6, s8, s9 : mepc, mcause and marker saved by the handler (last trap)
//   s10 : mcause of the first trap
//   t6 : number of the current check (written in tohost on a failure)

.section .text
.global _start
_start:
    li    a0, MEIP_ADDR
    li    a1, TOHOST_ADDR
    li    a2, MTIP_ADDR
    li    a3, 1
    li    a4, MIE_MTIE
    li    s4, 0
    li    s5, 0
    li    s10, 0
    la    t0, handler
    csrw  mtvec, t0
    csrsi mstatus, MSTATUS_MIE    // MIE = 1, mie = 0

    // 2 : mtip_i pending, MTIE = 0 : no trap, mip.MTIP = 1
    li    t6, 2
    sw    a3, 0(a2)               // mtip_i = 1 from the next instruction
    nop
    csrr  s3, mip
    bne   s3, a4, fail            // mip = MTIP
    bnez  s4, fail                // no trap

    // 3 : MTIE set with the interrupt pending : trap right after
    li    t6, 3
    csrs  mie, a4                 // MTIE = 1 : trap, mepc = ret3
ret3:
    addi  s5, s5, 1               // marker
    li    a5, 1
    bne   s4, a5, fail            // one trap
    bnez  s9, fail                // taken before the marker
    la    a6, ret3
    bne   s6, a6, fail            // mepc
    li    a6, MCAUSE_MTI
    bne   s8, a6, fail            // mcause

    // 4 : external and timer interrupts together : external first
    li    t6, 4
    csrci mstatus, MSTATUS_MIE    // MIE = 0
    li    t0, MIE_ALL
    csrw  mie, t0                 // MEIE = 1, MTIE = 1
    sw    a3, 0(a0)               // meip_i = 1
    sw    a3, 0(a2)               // mtip_i = 1
    nop
    li    s4, 0
    li    s10, 0
    csrsi mstatus, MSTATUS_MIE    // MIE = 1 : two traps
    nop
    li    a5, 2
    bne   s4, a5, fail            // two traps
    li    a6, MCAUSE_MEI
    bne   s10, a6, fail           // first : external
    li    a6, MCAUSE_MTI
    bne   s8, a6, fail            // second : timer

    // 5 : only the implemented bits of mie
    li    t6, 5
    csrci mstatus, MSTATUS_MIE    // MIE = 0
    li    t0, -1
    csrw  mie, t0
    csrr  s3, mie
    li    a6, MIE_ALL
    bne   s3, a6, fail            // MEIE and MTIE only

pass:
    sw    a3, 0(a1)               // tohost = 1 : pass
1:  j     1b

fail:
    sw    t6, 0(a1)               // tohost = number of the failing check
1:  j     1b

// Trap handler : count the trap, save mepc, mcause and the marker (mcause of
// the first trap in s10), clear the interrupt of the cause (only this one)
handler:
    addi  s4, s4, 1
    csrr  s6, mepc
    csrr  s8, mcause
    mv    s9, s5
    bnez  s10, 1f
    mv    s10, s8
1:  bltz  s8, 2f                  // interrupt (bit 31)
    j     fail                    // no exception expected
2:  slli  t0, s8, 1
    srli  t0, t0, 1               // exception code
    li    t1, 7
    beq   t0, t1, 3f
    sw    zero, 0(a0)             // external : meip_i = 0
    mret
3:  sw    zero, 0(a2)             // timer : mtip_i = 0
    mret
