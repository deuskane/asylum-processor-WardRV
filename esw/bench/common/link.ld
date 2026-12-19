/* Benchmarks (tb_WardRV, TEST_ENV = "BENCH") : program at 0x80000000, stack
   below 0x80100000 (the memory of tb_WardRV covers the 32-bit space) */
OUTPUT_ARCH(riscv)
ENTRY(_start)

SECTIONS
{
  . = 0x80000000;
  .text   : { *(.text.start) *(.text .text.*) }
  .rodata : { *(.rodata .rodata.* .srodata .srodata.*) }
  .data   : { *(.data .data.* .sdata .sdata.*) }
  . = ALIGN(4);
  __bss_start = .;
  .bss    : { *(.sbss .sbss.* .bss .bss.* COMMON) }
  . = ALIGN(4);
  __bss_end = .;
  __stack_top = 0x80100000;
}
