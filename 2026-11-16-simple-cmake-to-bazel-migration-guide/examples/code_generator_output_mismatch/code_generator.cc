#include <cassert>
#include <fstream>

int main(int argc, char **argv) {
  // treat first arg as input file, second arg as output file
  assert(argc == 3);
  std::ifstream in_file(argv[argc - 2]);
  assert(in_file.good());
  std::ofstream out_file(argv[argc - 1]);

  out_file << in_file.rdbuf();

  assert(out_file.good());
}
