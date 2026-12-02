#if 0
cc -Wall -Wextra -g $0
./a.out $@
exit
#endif
#include <assert.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>

#include "aoc.h"

void
one(const char* str, const char* end) {
   int pos = 0;
   while (str != end - 1) {
      int n;
      switch (*str++) {
      break;case 'r': n = 0;
      break;case 'o': n = 1;
      break;case 'y': n = 2;
      break;case 'g': n = 3;
      break;case 'b': n = 4;
      break;case 'v': n = 5;
      break;default: assert(false);
      }
      auto m = n - (pos % 6);
      if (m == 0) pos += 6;
      else if (m > 0) pos += m;
      else pos += 6 + m;
   }
   printf("%d\n", pos);
}

void
two(const char* str, const char* end) {
   unsigned cnts[6] = {0};
   while (str != end - 1) {
      size_t n;
      switch (*str++) {
      break;case 'r': n = 0;
      break;case 'o': n = 1;
      break;case 'y': n = 2;
      break;case 'g': n = 3;
      break;case 'b': n = 4;
      break;case 'v': n = 5;
      break;default: assert(false);
      }
      ++cnts[n];
   }
   auto pos = 6 * cnts[0];
   pos += 5 + (6 * (cnts[5] - 1));
   pos += 5 + (6 * (cnts[4] - 1));
   pos += 5 + (6 * (cnts[3] - 1));
   pos += 5 + (6 * (cnts[2] - 1));
   pos += 5 + (6 * (cnts[1] - 1));
   printf("%d\n", pos);
}

int
main(int argc, char **argv) {
   if (argc != 2) goto fail;
   auto str = slurp(argv[1]);
   if (!str._0) goto fail;

   one(str._0, str._0 + str._1);
   two(str._0, str._0 + str._1);
   return 0;
fail:
   fprintf(stderr, "invalid arguments\n");
   return -1;
}
