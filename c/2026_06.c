#if 0
cc -Wall -Wextra -g $0
./a.out $@
exit
#endif
#include <assert.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "aoc.h"

Pair(uint16_t, const char*)
parse_u16(const char* str, const char* end) {
   uint16_t n = 0;
   while (str != end) {
      auto c = *str - '0';
      if (c < 0 || c > 9) break;
      n = (n * 10) + c;
      ++str;
   }
   return (__typeof(parse_u16(str, end))){n, str};
}

typedef struct {
   uint16_t grid[41][41];
   Pair(uint8_t, uint8_t) lbls[2026];
} Graph;

Graph*
parse(const char* str, const char* end) {
   uint16_t nodes[2026][4] = {0};
   uint8_t degs[2026] = {0};
   while (str != end) {
      auto label = parse_u16(str, end);
      str = label._1;
      if (label._0 < 1 || label._0 > 2026 || str == end || *str != '-')
         return NULL;
      ++str;

      auto node = nodes + label._0 - 1;
      for (size_t i = 0;; ++i) {
         auto nbr = parse_u16(str, end);
         str = nbr._1;
         if (nbr._0 < 1 || nbr._0 > 2026) return NULL;
         auto d = degs + (label._0 - 1);
         auto e = degs + (nbr._0 -1);
         if (*d == 4 || *e == 4) return NULL;
         (*node)[(*d)++] = nbr._0;
         nodes[nbr._0 - 1][(*e)++] = label._0;
         if (str == end || *str++ == '\n') break;
         if (*(str - 1) != ',' || i == 3) return NULL;
      }
   }

   size_t corner = 0xffff;
   for (size_t i = 0; i < 2026; ++i) {
      if (degs[i] != 2) continue;
      corner = i;
      break;
   }
   if (corner == 0xffff) return NULL;

   uint8_t dist[2026];
   __builtin_memset(dist, 0xff, sizeof(dist));
   uint16_t queue[64];
   size_t hd = 0, tl = 0;
   size_t adj = 0xffff;
   dist[(queue[hd++] = corner)] = 0;
   while (hd != tl) {
      auto i = queue[tl++ & 0x3f];
      for (size_t j = 0; j < 4 && nodes[i][j] != 0; ++j) {
         auto k = nodes[i][j] - 1;
         if (dist[k] != 0xff) continue;
         if ((dist[k] = dist[i] + 1) == 40 && degs[k] == 2) adj = k;
         queue[hd++ & 0x3f] = k;
      }
   }
   if (adj == 0xffff) return NULL;

   uint8_t dist_adj[2026];
   __builtin_memset(dist_adj, 0xff, sizeof(dist_adj));
   hd = tl = 0;
   dist_adj[(queue[hd++ & 0x3f] = adj)] = 0;
   while (hd != tl) {
      auto i = queue[tl++ & 0x3f];
      for (size_t j = 0; j < 4 && nodes[i][j] != 0; ++j) {
         auto k = nodes[i][j] - 1;
         if (dist_adj[k] != 0xff) continue;
         dist_adj[k] = dist_adj[i] + 1;
         queue[hd++ & 0x3f] = k;
      }
   }

   Graph* graph = xcalloc(sizeof(*graph));
   for (size_t i = 0; i < 2026; ++i) {
      if (dist[i] == 0xff) continue;
      if (dist_adj[i] == 0xff) goto fail;
      auto x = (dist[i] + dist_adj[i] - 40) / 2;
      auto y = (dist[i] - dist_adj[i] + 40) / 2;
      if (x < 0 || 41 <= x || y < 0 || 41 <= y || graph->grid[y][x] != 0)
         goto fail;
      graph->grid[y][x] = i;
      graph->lbls[i] = (__typeof(graph->lbls[i])){y, x};
   }
   return graph;
fail:
   free(graph);
   return NULL;
}

void
one(Graph* graph) {
   printf("%u\n", graph->grid[20][20] + 1);
}

void
relabel(Graph* graph) {
   __builtin_memset(graph->lbls, 0, sizeof(graph->lbls));
   for (size_t y = 0; y < 41; ++y)
      for (size_t x = 0; x < 41; ++x)
         graph->lbls[graph->grid[y][x]] = (__typeof(graph->lbls[0])){y, x};
}

void
mirror(Graph* graph) {
   for (size_t y = 0; y < 41; ++y)
      for (size_t x = 0; x < 20; ++x)
         swap(&graph->grid[y][x], &graph->grid[y][40 - x]);
   relabel(graph);
}

void
rotate(Graph* graph) {
   for (size_t y = 0; y < 41; ++y)
      for (size_t x = y + 1; x < 41; ++x)
         swap(&graph->grid[y][x], &graph->grid[x][y]);
   mirror(graph);
}

bool
good(Graph* graph) {
   return
      graph->lbls[0]._0 > graph->lbls[0]._1 &&
      graph->lbls[1]._0 < graph->lbls[1]._1 &&
      graph->lbls[2]._0 > graph->lbls[2]._1 &&
      graph->lbls[0]._0 > graph->lbls[1]._0 &&
      graph->lbls[0]._0 < graph->lbls[2]._0 &&
      graph->lbls[0]._1 < graph->lbls[1]._1 &&
      graph->lbls[0]._1 < graph->lbls[2]._1 &&
      graph->lbls[1]._0 < graph->lbls[2]._0 &&
      graph->lbls[1]._1 > graph->lbls[2]._1;

}

void
two(Graph* graph) {
   for (unsigned i = 0; !good(graph); ++i)
      if (i % 2 == 0) mirror(graph); else rotate(graph);
   auto dy = (int16_t)(47 - graph->lbls[0]._0);
   auto dx = (int16_t)(30 - graph->lbls[0]._1);
   printf("%d, %d\n", graph->lbls[2025]._0 + dy, graph->lbls[2025]._1 + dx);
}

int
main(int argc, char **argv) {
   if (argc != 2) goto fail;
   auto str = slurp(argv[1]);
   if (!str._0) goto fail;
   auto graph = try (parse(str._0, str._0 + str._1));

   one(graph);
   two(graph);
   return 0;
fail:
   fprintf(stderr, "invalid arguments\n");
   return -1;
}
