// ----------------------------------------------------------------------------
// Port of Dhrystone 2.1 (dhry_1.c, dhry_2.c, dhry.h of PicoRV32 : 100 runs,
// cycles, instructions and DMIPS/MHz printed) to tb_WardRV, TEST_ENV = "BENCH"
//
// time / insn read the counters of tb_WardRV ; malloc, strcpy and strcmp
// replace the C library. main runs the benchmark (main of dhry_1.c, renamed
// dhry_main), then checks the final values of the global variables : 0 when
// they are the ones that dhry_1.c prints as "should be".
// ----------------------------------------------------------------------------
#include "../common/bench.h"

long time(void) { return (long) cycles();  }
long insn(void) { return (long) instret(); }

// Two blocks allocated once, never freed
char *malloc(unsigned long size)
{
  static char  heap[256];
  static char *next = heap;
  char        *p    = next;

  next += (size + 3) & ~3ul;
  return p;
}

char *strcpy(char *dest, const char *src)
{
  char *d = dest;
  while ((*d++ = *src++) != '\0')
    ;
  return dest;
}

int strcmp(const char *s1, const char *s2)
{
  while (*s1 != '\0' && *s1 == *s2) {
    s1++;
    s2++;
  }
  return (unsigned char) *s1 - (unsigned char) *s2;
}

// Global variables of dhry_1.c
extern int  Int_Glob;
extern int  Bool_Glob;
extern char Ch_1_Glob, Ch_2_Glob;
extern int  Arr_1_Glob[50];
extern int  Arr_2_Glob[50][50];

int dhry_main(void);

int main(void)
{
  int errors = 0;

  dhry_main();

  // Final values of dhry_1.c ("should be"), 100 runs
  errors += Int_Glob         != 5;
  errors += Bool_Glob        != 1;
  errors += Ch_1_Glob        != 'A';
  errors += Ch_2_Glob        != 'B';
  errors += Arr_1_Glob[8]    != 7;
  errors += Arr_2_Glob[8][7] != 100 + 10;
  if (errors != 0)
    printf("ERROR! %d final values differ from the expected ones\n", errors);
  else
    printf("Final values checked\n");
  return errors;
}
