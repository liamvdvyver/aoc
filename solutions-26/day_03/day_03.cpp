#include <chrono>
#include <iostream>

// include <libOc/parsing.h>
#include <libOc/grid.h>

using namespace std;

int main() {
  auto start_time = chrono::steady_clock::now();

  uint64_t ret_01 = 0;
  uint64_t ret_02 = 0;

  Grid<bool> g = match_grid(cin, '#');

  vector<Coord> cnrs;
  for (auto c : g.coords()) {
    if (g[c]) {
      cnrs.push_back(c);
    }
  }

  // Solve
  for (size_t idx = 0; idx + 1 < cnrs.size(); idx++) {
    Coord top = cnrs[idx]; // top left (topmost)
    for (size_t jdx = idx + 1; jdx < cnrs.size(); jdx++) {
      Coord mid_r = cnrs[jdx]; // top right
      if (!(mid_r.first >= top.first && mid_r.second > top.second))
        continue;
      int64_t di = mid_r.first - top.first, dj = mid_r.second - top.second;
      Coord mid_l = top + Coord(dj, -di), bot = mid_r + Coord(dj, -di);
      bool square = g.in_bounds(mid_l) && g.in_bounds(bot) && g[mid_l] && g[bot];
      ret_02 += square;
      ret_01 += square && di == 0;
    }
  }

  cout << ret_01 << '\n' << ret_02 << '\n';

  auto end_time = chrono::steady_clock::now();
  cerr << chrono::duration<double, milli>(end_time - start_time) << '\n';
}
