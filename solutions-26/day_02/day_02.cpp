#include <chrono>
#include <iostream>

#include <string>

using namespace std;

int main() {
  auto start_time = chrono::steady_clock::now();

  uint64_t ret_01 = 0;
  uint64_t ret_02 = 0;

  // Position map, mod
  constexpr size_t n_colour = 6;
  vector<size_t> pos(26);
  pos['r' - 'a'] = 0;
  pos['o' - 'a'] = 1;
  pos['y' - 'a'] = 2;
  pos['g' - 'a'] = 3;
  pos['b' - 'a'] = 4;
  pos['v' - 'a'] = 5;

  string ln;
  getline(cin, ln);

  vector<size_t> n(n_colour);

  // Compute part 1 and count
  size_t cur{};
  for (const char c : ln) {
    size_t next = pos[c - 'a'];
    ret_01 += cur < next ? next - cur : next + n_colour - cur;
    cur = next;
    n[next]++;
  }

  // Compute part 2

  // First process reds
  ret_02 += n[0] * n_colour;
  // Then process v to o
  cur = 6;
  for (size_t next = cur - 1; next > 0; next--) {
    if (!n[next])
      continue;
    // Cost to get to first occurrence
    ret_02 += next + n_colour - cur;
    // Cost to get to last occurrence
    ret_02 += max(n[next] - 1, 0uz) * n_colour;
    cur = next;
  }

  cout << ret_01 << '\n' << ret_02 << '\n';

  auto end_time = chrono::steady_clock::now();
  cerr << chrono::duration<double, milli>(end_time - start_time) << '\n';
}
