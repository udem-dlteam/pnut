#include <stdio.h>

// As in TinyCC's tcc.h, 'noreturn' hashes to heap slot 0. Treating an
// abstract declarator's missing name as an expression recursed there.
#define NORETURN __attribute__((noreturn))

#define LDOUBLE_WORDS ((sizeof(long double) + 3) / 4)
union CValue {
  long double ld;
  int tab[LDOUBLE_WORDS];
};

enum { BYTES = sizeof(int[3]) };
char buf[sizeof(void *)];

int main() {
  union CValue v;
  putchar('0' + (sizeof(v.tab) == LDOUBLE_WORDS * sizeof(int)));
  putchar('0' + (BYTES == 3 * sizeof(int)));
  putchar('0' + (sizeof(buf) == sizeof(void *)));
  putchar('\n');
  return 0;
}
