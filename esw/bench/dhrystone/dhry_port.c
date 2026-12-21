// ----------------------------------------------------------------------------
// Port of Dhrystone 2.1 (dhry_1.c, dhry_2.c, dhry.h of PicoRV32 : 100 runs,
// cycles, instructions and DMIPS/MHz printed) to tb_WardRV, TEST_ENV = "BENCH"
//
// time / insn read the counters of tb_WardRV ; malloc, strcpy and strcmp
// replace the C library (strcpy and strcmp : the ones of PicoRV32). main runs the benchmark (main of dhry_1.c, renamed
// dhry_main), then checks the final values of the global variables : 0 when
// they are the ones that dhry_1.c prints as "should be".
// ----------------------------------------------------------------------------
#include <stdint.h>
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

// strcpy and strcmp of PicoRV32 (dhrystone/stdlib.c, ISC, COPYING.picorv32),
// unchanged : a word per access once the pointers are aligned
char *strcpy(char* dst, const char* src)
{
	char *r = dst;

	while ((((uint32_t)dst | (uint32_t)src) & 3) != 0)
	{
		char c = *(src++);
		*(dst++) = c;
		if (!c) return r;
	}

	while (1)
	{
		uint32_t v = *(uint32_t*)src;

		if (__builtin_expect((((v) - 0x01010101UL) & ~(v) & 0x80808080UL), 0))
		{
			dst[0] = v & 0xff;
			if ((v & 0xff) == 0)
				return r;
			v = v >> 8;

			dst[1] = v & 0xff;
			if ((v & 0xff) == 0)
				return r;
			v = v >> 8;

			dst[2] = v & 0xff;
			if ((v & 0xff) == 0)
				return r;
			v = v >> 8;

			dst[3] = v & 0xff;
			return r;
		}

		*(uint32_t*)dst = v;
		src += 4;
		dst += 4;
	}
}

int strcmp(const char *s1, const char *s2)
{
	while ((((uint32_t)s1 | (uint32_t)s2) & 3) != 0)
	{
		char c1 = *(s1++);
		char c2 = *(s2++);

		if (c1 != c2)
			return c1 < c2 ? -1 : +1;
		else if (!c1)
			return 0;
	}

	while (1)
	{
		uint32_t v1 = *(uint32_t*)s1;
		uint32_t v2 = *(uint32_t*)s2;

		if (__builtin_expect(v1 != v2, 0))
		{
			char c1, c2;

			c1 = v1 & 0xff, c2 = v2 & 0xff;
			if (c1 != c2) return c1 < c2 ? -1 : +1;
			if (!c1) return 0;
			v1 = v1 >> 8, v2 = v2 >> 8;

			c1 = v1 & 0xff, c2 = v2 & 0xff;
			if (c1 != c2) return c1 < c2 ? -1 : +1;
			if (!c1) return 0;
			v1 = v1 >> 8, v2 = v2 >> 8;

			c1 = v1 & 0xff, c2 = v2 & 0xff;
			if (c1 != c2) return c1 < c2 ? -1 : +1;
			if (!c1) return 0;
			v1 = v1 >> 8, v2 = v2 >> 8;

			c1 = v1 & 0xff, c2 = v2 & 0xff;
			if (c1 != c2) return c1 < c2 ? -1 : +1;
			return 0;
		}

		if (__builtin_expect((((v1) - 0x01010101UL) & ~(v1) & 0x80808080UL), 0))
			return 0;

		s1 += 4;
		s2 += 4;
	}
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
