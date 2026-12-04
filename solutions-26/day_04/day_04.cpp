#include <chrono>
#include <iostream>
#include <string_view>

using namespace std;

bool try_solve(const string_view sv, size_t instruction_count) {
  for (int s = 0; s < instruction_count; s++) {
    char instruction = '?';
    for (int cur = s; cur < sv.length(); cur += instruction_count) {
      if (sv[cur] == '?') {
        continue;
      } else if (instruction != '?' && instruction != sv[cur]) {
        return false;
      } else {
        instruction = sv[cur];
      }
    }
  }
  return true;
}

int solve_line(const string_view sv) {
  for (int l = 1; l <= sv.length(); l++) {
    if (try_solve(sv, l))
      return l;
  }
  return -1;
}

int main() {
  auto start_time = chrono::steady_clock::now();

  uint64_t ret_01 = 0;
  uint64_t ret_02 = 0;

  string full;
  for (string ln; getline(cin, ln);) {
    ret_01 += solve_line(ln);
    full.append(ln);
  }

  ret_02 = solve_line(full);

  cout << ret_01 << '\n' << ret_02 << '\n';

  auto end_time = chrono::steady_clock::now();
  cerr << chrono::duration<double, milli>(end_time - start_time) << '\n';
}
