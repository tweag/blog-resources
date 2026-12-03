cmake_minimum_required(VERSION 3.28)
project(test_exe)

enable_testing()

add_executable(test_case_exe test_case.cc)
add_test(test_case test_case_exe)
