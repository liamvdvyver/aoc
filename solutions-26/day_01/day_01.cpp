#include <algorithm>
#include <chrono>
#include <cstdint>
#include <iostream>
#include <string>
#include <unordered_map>
#include <vector>

using namespace std;

int main() {
  auto start_time = chrono::steady_clock::now();

  uint64_t ret_01 = 0;
  uint64_t ret_02 = 0;

  unordered_map<int, uint> f;

  for (std::string ln; getline(cin, ln);) {
    int i = stoi(ln);
    f[i]++;
  }

  vector<pair<int, uint64_t>> fs;
  for (auto &e : f) {
    fs.push_back(e);
  }
  auto cmp = [](const auto &a, const auto &b) { return a.second > b.second; };
  sort(fs.begin(), fs.end(), cmp);

  ret_01 = fs[0].first * fs[1].first * fs[2].first;
  ret_02 = fs[fs.size() - 1].first * fs[fs.size() - 2].first *
           fs[fs.size() - 3].first;

  cout << ret_01 << '\n' << ret_02 << '\n';

  auto end_time = chrono::steady_clock::now();
  cerr << chrono::duration<double, milli>(end_time - start_time) << '\n';
}
