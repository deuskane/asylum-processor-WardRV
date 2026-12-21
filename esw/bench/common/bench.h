// ----------------------------------------------------------------------------
// Runtime of the benchmarks (tb_WardRV, TEST_ENV = "BENCH") : no C library
//   printf  : %d %i %u %x %X %c %s %%, modifier l, width, flags 0 and -
//   cycles  : clock cycles since the reset (counter of tb_WardRV)
//   instret : instructions fetched since the reset (counter of tb_WardRV)
// ----------------------------------------------------------------------------
#ifndef BENCH_H
#define BENCH_H

int           printf (const char *fmt, ...);
int           putchar(int c);
unsigned long cycles (void);
unsigned long instret(void);

#endif
