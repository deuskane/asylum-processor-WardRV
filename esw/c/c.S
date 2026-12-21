// ----------------------------------------------------------------------------
// Firmware of the C extension test (target sim_c, sim/tb_WardRV.vhd, C = true)
//
// The fetch unit reads words : an instruction on the upper half of a word
// (pc(1) = 1) comes from the buffer of the fetch unit (the instruction
// follows the previous one) or from a read (after a jump, a taken branch, a
// trap or an MRET) ; a 32-bit instruction on the upper half continues in the
// next word (second read). The ACT3 suite (rv32i_m/C) checks the operations
// of the compressed instructions, this test the fetch cases :
//
// Checks (tohost = 1 : pass, else the number of the failing check) :
//   2  : misa.C = 1
//   3  : sequence of compressed and 32-bit instructions on every alignment
//        (32-bit instructions across two words, from the buffer)
//   4  : jump (jal, c.j) to a 32-bit instruction on an upper half
//   5  : jump (jal, c.j) to a compressed instruction on an upper half
//   6  : taken branches (beq, c.beqz, c.bnez) to an upper half, not taken
//        branches, a branch on an upper half
//   7  : link of c.jal, c.jalr (pc + 2), of jal, jalr on an upper half (pc + 4)
//   8  : jalr to a target with bits 1..0 = 11 (bit 0 cleared, no exception)
//   9  : loop of compressed instructions (c.bnez backward)
//   10 : ecall on an upper half : mepc = its pc, the handler returns after it
//   11 : reserved compressed encodings, instructions of F, D, Zcb, RV64 :
//        illegal instruction, mepc = their pc, on both halves
//   12 : interrupt during a sequence of compressed and 32-bit instructions :
//        each instruction executed once (mepc on a halfword)
//   13 : mret to a 32-bit instruction on an upper half
//   14 : mepc(1) writable, mepc(0) read-only zero
//
// Build : make (needs a RISC-V toolchain), c_fw.hex / c_fw.lst committed
// ----------------------------------------------------------------------------

.equ MEIP_ADDR,     0x80300000    // tb_WardRV : meip_i <= wdata(0) at the next fetch
.equ TOHOST_ADDR,   0x80200000    // tb_WardRV : 1 = pass, other = fail
.equ MISA_C,        0x00000004    // misa : bit 2
.equ MIE_MEIE,      0x800         // mie.MEIE     (bit 11)
.equ MSTATUS_MIE,   0x8           // mstatus.MIE  (bit 3)
.equ MCAUSE_ILLEGAL,2
.equ MCAUSE_ECALL,  11

// Registers
//   a1 : TOHOST_ADDR     a3 : 1     t6 : number of the current check
//   s1 : number of traps (handler)  s2 : last mcause  s3 : last mepc

// A 32-bit instruction, never compressed by the assembler
.macro w32 args:vararg
    .option push
    .option norvc
    \args
    .option pop
.endm

// Fail when ra /= rb
.macro expect ra, rb
    w32 bne \ra, \rb, fail
.endm

.option norelax
.section .text
.global _start
_start:
    li    a1, TOHOST_ADDR
    li    a3, 1
    li    s1, 0
    la    a2, handler
    csrw  mtvec, a2

    // ------------------------------------------------------------------
    // 2 : misa.C
    li    t6, 2
    csrr  a4, misa
    andi  a4, a4, MISA_C
    beqz  a4, fail

    // ------------------------------------------------------------------
    // 3 : compressed and 32-bit instructions on every alignment
    li    t6, 3
    .balign 4
    c.li   a0, 1                  // +0  : compressed, low half
    w32 addi a0, a0, 2            // +2  : 32-bit across two words (low half from the buffer)
    c.addi a0, 3                  // +6  : compressed, upper half from the buffer
    w32 addi a0, a0, 4            // +8  : 32-bit, aligned
    c.addi a0, 5                  // +12 : compressed, low half
    c.addi a0, 6                  // +14 : compressed, upper half from the buffer
    w32 addi a0, a0, 7            // +16 : 32-bit, aligned
    c.mv   a2, a0                 // +20
    w32 slli a2, a2, 1            // +22 : across two words
    w32 add  a0, a0, a2           // +26 : across two words
    c.nop                         // +30
    li    a4, 84                  // (1+2+3+4+5+6+7) * 3
    expect a0, a4

    // ------------------------------------------------------------------
    // 4 : jump to a 32-bit instruction on an upper half (read of two words)
    li    t6, 4
    li    a0, 0
    w32 jal zero, 1f
    .balign 4
    c.nop
1:  w32 addi a0, a0, 1            // upper half, across two words
    c.j   2f
    c.nop
    .balign 4
    c.nop
2:  w32 addi a0, a0, 2            // upper half (c.j)
    li    a4, 3
    expect a0, a4

    // ------------------------------------------------------------------
    // 5 : jump to a compressed instruction on an upper half
    li    t6, 5
    li    a0, 0
    w32 jal zero, 1f
    .balign 4
    c.nop
1:  c.addi a0, 1                  // upper half
    c.j   2f
    .balign 4
    c.nop
2:  c.addi a0, 2                  // upper half (c.j)
    c.addi a0, 4                  // next word, low half
    li    a4, 7
    expect a0, a4

    // ------------------------------------------------------------------
    // 6 : branches
    li    t6, 6
    li    a0, 0
    c.li  a2, 0
    w32 beq a2, zero, 1f          // taken, target on an upper half
    j     fail
    .balign 4
    c.nop
1:  c.addi a0, 1
    c.beqz a2, 2f                 // taken
    j     fail
    .balign 4
    c.nop
2:  w32 addi a0, a0, 2            // upper half, 32-bit
    c.bnez a2, fail               // not taken
    c.li  a2, 1
    c.bnez a2, 3f                 // taken
    j     fail
3:  c.beqz a2, fail               // not taken
    .balign 4
    c.nop
    w32 bne a2, zero, 4f          // branch on an upper half, taken
    j     fail
4:  li    a4, 3
    expect a0, a4

    // ------------------------------------------------------------------
    // 7 : link addresses
    li    t6, 7
    .balign 4
link_cjal:
    c.jal 1f                      // ra = link_cjal + 2
    j     fail
1:  la    a4, link_cjal + 2
    expect ra, a4
    la    a2, 2f
link_cjalr:
    c.jalr a2                     // ra = link_cjalr + 2
    j     fail
2:  la    a4, link_cjalr + 2
    expect ra, a4
    .balign 4
    c.nop
link_jal:
    w32 jal ra, 3f                // upper half : ra = link_jal + 4
    j     fail
3:  la    a4, link_jal + 4
    expect ra, a4
    la    a2, 4f
    .balign 4
    c.nop
link_jalr:
    w32 jalr ra, 0(a2)            // upper half : ra = link_jalr + 4
    j     fail
4:  la    a4, link_jalr + 4
    expect ra, a4

    // ------------------------------------------------------------------
    // 8 : jalr to a target with bits 1..0 = 11 : bit 0 cleared, the target is
    // on an upper half, no misaligned exception
    li    t6, 8
    la    a2, 1f
    addi  a2, a2, 1               // bits 1..0 = 11
    w32 jalr zero, 0(a2)
    j     fail
    .balign 4
    c.nop
1:  c.li  a0, 8                   // upper half
    li    a4, 8
    expect a0, a4
    bnez  s1, fail                // no trap

    // ------------------------------------------------------------------
    // 9 : loop of compressed instructions
    li    t6, 9
    c.li  a0, 0
    c.li  a2, 5
    .balign 4
    c.nop
1:  c.addi a0, 3                  // upper half : first from a branch, then a read
    c.addi a2, -1
    c.bnez a2, 1b
    li    a4, 15
    expect a0, a4

    // ------------------------------------------------------------------
    // 10 : ecall on an upper half
    li    t6, 10
    .balign 4
    c.nop
ecall_upper:
    w32 ecall                     // mepc = ecall_upper, return after it
    li    a4, 1
    expect s1, a4
    li    a4, MCAUSE_ECALL
    expect s2, a4
    la    a4, ecall_upper
    expect s3, a4

    // ------------------------------------------------------------------
    // 11 : illegal compressed encodings (the handler skips 2 bytes)
    li    t6, 11
    li    s1, 0
    .balign 4
illegal_0:
    .2byte 0x0000                 // the word 0 (C.ADDI4SPN nzuimm = 0)
    .2byte 0x0004                 // C.ADDI4SPN rd' = x9, nzuimm = 0
    .2byte 0x2000                 // C.FLD
    .2byte 0x6000                 // C.FLW
    .2byte 0x8000                 // Zcb (c.lbu)
    .2byte 0xA000                 // C.FSD
    .2byte 0xE000                 // C.FSW
    .2byte 0x6101                 // C.ADDI16SP nzimm = 0
    .2byte 0x6081                 // C.LUI ra, 0
    .2byte 0x9001                 // C.SRLI shamt(5) = 1
    .2byte 0x9401                 // C.SRAI shamt(5) = 1
    .2byte 0x9C01                 // C.SUBW (RV64)
    .2byte 0x9C21                 // C.ADDW (RV64)
    .2byte 0x1082                 // C.SLLI shamt(5) = 1
    .2byte 0x2002                 // C.FLDSP
    .2byte 0x4002                 // C.LWSP rd = x0
    .2byte 0x6002                 // C.FLWSP
    .2byte 0x8002                 // C.JR x0
    .2byte 0xA002                 // C.FSDSP
    .2byte 0xE002                 // C.FSWSP
illegal_end:
    li    a4, 20
    expect s1, a4
    li    a4, MCAUSE_ILLEGAL
    expect s2, a4
    la    a4, illegal_end - 2
    expect s3, a4                 // mepc of the last one

    // ------------------------------------------------------------------
    // 12 : interrupt during a sequence (each instruction executed once)
    li    t6, 12
    li    s1, 0
    li    a0, 0
    li    a4, MIE_MEIE
    csrw  mie, a4
    csrsi mstatus, MSTATUS_MIE
    li    a2, MEIP_ADDR
    sw    a3, 0(a2)               // meip_i = 1 from the next instruction fetch
    .balign 4
    c.addi a0, 1
    w32 addi a0, a0, 1            // across two words
    c.addi a0, 1
    c.addi a0, 1
    w32 addi a0, a0, 1
    c.addi a0, 1
    w32 addi a0, a0, 1            // across two words
    c.addi a0, 1
    c.addi a0, 1
    c.addi a0, 1
    csrci mstatus, MSTATUS_MIE
    li    a4, 10
    expect a0, a4
    li    a4, 1
    expect s1, a4                 // one interrupt
    bgez  s2, fail                // mcause : interrupt

    // ------------------------------------------------------------------
    // 13 : mret to a 32-bit instruction on an upper half
    li    t6, 13
    li    a0, 0
    la    a2, 1f
    csrw  mepc, a2
    li    a4, 0x1800              // MPP = 3, MPIE = 0
    csrw  mstatus, a4
    mret
    .balign 4
    c.nop
1:  w32 addi a0, a0, 13           // upper half, across two words
    li    a4, 13
    expect a0, a4

    // ------------------------------------------------------------------
    // 14 : mepc(1) writable, mepc(0) read-only zero
    li    t6, 14
    li    a2, 0x80000003
    csrw  mepc, a2
    csrr  a4, mepc
    li    a2, 0x80000002
    expect a4, a2

pass:
    sw    a3, 0(a1)               // tohost = 1 : pass
1:  j     1b

fail:
    sw    t6, 0(a1)               // tohost = number of the failing check
1:  j     1b

// Trap handler : count the trap, save mcause and mepc. An interrupt clears
// meip_i ; an exception returns after the instruction (2 or 4 bytes : bits
// 1..0 of its first half)
    .balign 4
handler:
    addi  s1, s1, 1
    csrr  s2, mcause
    csrr  s3, mepc
    bltz  s2, 1f
    lhu   t0, 0(s3)
    andi  t0, t0, 3
    addi  t1, s3, 2
    li    t2, 3
    bne   t0, t2, 2f
    addi  t1, s3, 4
2:  csrw  mepc, t1
    mret
1:  li    t0, MEIP_ADDR
    sw    zero, 0(t0)             // meip_i = 0
    mret
