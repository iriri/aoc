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
one(const char* str, size_t len, size_t lnlen) {
#define index(x, y) str[x + (y * (lnlen + 1))]
   unsigned n = 0;
   auto h = len / (lnlen + 1);
   for (size_t x = 0; x < lnlen; ++x) {
      for (size_t y = 0; y < h; ++y) {
         if (index(x, y) != '#') continue;
         for (size_t x1 = x + 1; x1 < lnlen; ++x1) {
            auto y1 = y + (x1 - x);
            if (y1 >= h) break;
            if (index(x1, y) != '#') continue;
            if (index(x1, y1) != '#') continue;
            if (index(x, y1) != '#') continue;
            ++n;
         }
      }
   }
   printf("%u\n", n);
#undef index
}

void
two(const char* str, size_t len, size_t lnlen) {
#define index(x, y) \
   (x >= lnlen ? 0 : \
   y >= h ? 0 : \
      str[x + ((y) * (lnlen + 1))])
   unsigned n = 0;
   auto h = len / (lnlen + 1);
   for (size_t x = 0; x < lnlen; ++x) {
      for (size_t y = 0; y < h; ++y) {
         if (index(x, y) != '#') continue;
         for (size_t a = 1; a < max(lnlen - x, h - y); ++a) {
            for (size_t b = 0; b < a; ++b) {
               auto x1 = x + a;
               auto y1 = y + a;
               if (index(x1 - b, y + b) != '#') continue;
               if (index(x1 - (2 * b), y1) != '#') continue;
               if (index(x - b, y1 - b) != '#') continue;
               ++n;
            }
         }
      }
   }
   printf("%u\n", n);
#undef index
}

int
main(int argc, char **argv) {
   if (argc != 2) goto fail;
   auto str = slurp(argv[1]);
   if (!str._0) goto fail;

   auto lnlen = try ((char*)__builtin_memchr(str._0, '\n', str._1)) - str._0;
   one(str._0, str._1, lnlen);
   two(str._0, str._1, lnlen);
   return 0;
fail:
   fprintf(stderr, "invalid arguments\n");
   return -1;
}
