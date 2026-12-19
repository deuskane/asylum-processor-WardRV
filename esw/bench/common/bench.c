// ----------------------------------------------------------------------------
// Runtime of the benchmarks (tb_WardRV, TEST_ENV = "BENCH") : no C library
//
// putchar writes a byte to the console of tb_WardRV (one line per log
// message), printf formats with putchar ; cycles / instret read the counters
// of tb_WardRV ; memcpy / memset are called by the code that GCC generates.
// ----------------------------------------------------------------------------
#include <stdarg.h>
#include "bench.h"

#define CONSOLE (*(volatile unsigned char *) 0x10000000)
#define CYCLE   (*(volatile unsigned long *) 0x80300008)
#define INSTRET (*(volatile unsigned long *) 0x8030000C)

unsigned long cycles (void) { return CYCLE;   }
unsigned long instret(void) { return INSTRET; }

int putchar(int c)
{
  CONSOLE = (unsigned char) c;
  return c;
}

// Unsigned value in base 10 or 16, at least width characters
static int print_num(unsigned long v, int base, int upper, int neg, int width, int zero, int left)
{
  char        buf[12];
  const char *digits = upper ? "0123456789ABCDEF" : "0123456789abcdef";
  int         n      = 0;
  int         count  = 0;

  do {
    buf[n++] = digits[v % base];
    v       /= base;
  } while (v != 0);
  if (neg)
    buf[n++] = '-';
  if (!left)
    for (; width > n; width--, count++)
      putchar(zero ? '0' : ' ');
  // with the flag 0, the sign comes before the zeros
  while (n > 0) {
    putchar(buf[--n]);
    count++;
    width--;
  }
  for (; left && width > 0; width--, count++)
    putchar(' ');
  return count;
}

int printf(const char *fmt, ...)
{
  va_list ap;
  int     count = 0;

  va_start(ap, fmt);
  for (; *fmt != '\0'; fmt++) {
    int zero = 0, left = 0, width = 0;

    if (*fmt != '%') {
      putchar(*fmt);
      count++;
      continue;
    }
    fmt++;
    for (; *fmt == '0' || *fmt == '-'; fmt++) {
      if (*fmt == '0') zero = 1;
      else             left = 1;
    }
    for (; *fmt >= '0' && *fmt <= '9'; fmt++)
      width = 10 * width + (*fmt - '0');
    if (*fmt == 'l')
      fmt++;                            // long = int (ILP32)

    switch (*fmt) {
      case 'd':
      case 'i': {
        long v = va_arg(ap, long);
        count += print_num(v < 0 ? -(unsigned long) v : (unsigned long) v, 10, 0, v < 0, width, zero, left);
        break;
      }
      case 'u': count += print_num(va_arg(ap, unsigned long), 10, 0, 0, width, zero, left); break;
      case 'x': count += print_num(va_arg(ap, unsigned long), 16, 0, 0, width, zero, left); break;
      case 'X': count += print_num(va_arg(ap, unsigned long), 16, 1, 0, width, zero, left); break;
      case 'c': putchar(va_arg(ap, int)); count++; break;
      case 's': {
        const char *s = va_arg(ap, const char *);
        int         n = 0;
        while (s[n] != '\0') n++;
        for (; !left && width > n; width--, count++) putchar(' ');
        for (int i = 0; i < n; i++, count++) putchar(s[i]);
        for (; left && width > n; width--, count++) putchar(' ');
        break;
      }
      case '%': putchar('%'); count++; break;
      default : break;                  // unknown conversion : ignored
    }
  }
  va_end(ap);
  return count;
}

void *memcpy(void *dest, const void *src, unsigned long n)
{
  unsigned char       *d = dest;
  const unsigned char *s = src;
  while (n--) *d++ = *s++;
  return dest;
}

void *memset(void *dest, int c, unsigned long n)
{
  unsigned char *d = dest;
  while (n--) *d++ = (unsigned char) c;
  return dest;
}
