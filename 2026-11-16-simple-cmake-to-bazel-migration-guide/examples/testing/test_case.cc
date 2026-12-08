#include <cassert>
#include <chrono>
#include <thread>

int main(int argc, char **) {
  const auto sleep_time = std::chrono::seconds(5);
  const auto start = std::chrono::steady_clock::now();
  std::this_thread::sleep_for(sleep_time);
  const auto elapsed = std::chrono::steady_clock::now() - start;
  // note: use assert from unittest framework such as gtest in real project
  // C assert is omitted in release build
  assert(elapsed <= sleep_time + std::chrono::milliseconds(10));
}
