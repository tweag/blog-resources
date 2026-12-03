#include <cassert>
#include <chrono>
#include <thread>

int main(int argc, char **) {
  const auto sleep_time = std::chrono::seconds(5);
  const auto start = std::chrono::steady_clock::now();
  std::this_thread::sleep_for(sleep_time);
  const auto end = std::chrono::steady_clock::now();
  assert(end - start < sleep_time + std::chrono::milliseconds(10));
}
