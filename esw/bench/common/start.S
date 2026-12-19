// ----------------------------------------------------------------------------
// Start of the benchmarks (tb_WardRV, TEST_ENV = "BENCH")
//
// Stack, .bss cleared, main ; its return value goes to the PASS / FAIL word
// of tb_WardRV (0x20000000) : 0 -> PASS (0x075BCD15), else the value (FAIL).
// ----------------------------------------------------------------------------

.equ HALT_ADDR, 0x20000000        // tb_WardRV : PASS / FAIL
.equ HALT_PASS, 0x075BCD15

.section .text.start
.global _start
_start:
    la    sp, __stack_top
    la    t0, __bss_start
    la    t1, __bss_end
1:  bgeu  t0, t1, 2f
    sw    zero, 0(t0)
    addi  t0, t0, 4
    j     1b
2:  call  main
    li    t0, HALT_ADDR
    bnez  a0, 3f
    li    a0, HALT_PASS
3:  sw    a0, 0(t0)
4:  j     4b
