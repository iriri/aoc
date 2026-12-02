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

Pair(unsigned, const char*)
parse_unsigned(const char* str, const char* end) {
   auto n = 0u;
   while (str != end) {
      auto c = *str - '0';
      if (c < 0 || c > 9) break;
      n = (n * 10) + c;
      ++str;
   }
   return (__typeof(parse_unsigned(str, end))){n, str};
}

void sort3(unsigned* podium, unsigned* cnts) {
   if (cnts[podium[0]] > cnts[podium[1]]) swap(podium, podium + 1);
   if (cnts[podium[1]] > cnts[podium[2]]) swap(podium + 1, podium + 2);
   if (cnts[podium[0]] > cnts[podium[1]]) swap(podium, podium + 1);
}

void
one(const char* str, const char* end) {
   unsigned cnts[1000] = {0};
   unsigned podium[3] = {0};
   while (str != end) {
      auto n_x_str = parse_unsigned(str, end);
      auto n = n_x_str._0;
      str = n_x_str._1 + 1;
      assert(n < 1000);
      if (++cnts[n] > cnts[podium[0]] && n != podium[1] && n != podium[2])
         podium[0] = n;
      sort3(podium, cnts);
   }
   printf("%u\n", podium[0] * podium[1] * podium[2]);
}

void
two(const char* str, const char* end) {
   unsigned cnts[1001] = {0};
   unsigned seen[1000] = {0};
   size_t seen_i = 0;
   cnts[1000] = (unsigned)-1;
   while (str != end) {
      auto n_x_str = parse_unsigned(str, end);
      str = n_x_str._1 + 1;
      if (!cnts[n_x_str._0]++) seen[seen_i++] = n_x_str._0;
   }

   unsigned podium[3] = {1000, 1000, 1000};
   for (size_t i = 0; i < seen_i; ++i) {
      if (cnts[seen[i]] < cnts[podium[2]]) podium[2] = seen[i];
      sort3(podium, cnts);
   }
   printf("%u\n", podium[0] * podium[1] * podium[2]);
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
