cmake_minimum_required(VERSION 3.28)
project(c_example)

add_library(lib_a SHARED lib_a.h lib_a.c)
add_library(lib_b SHARED lib_b.h lib_b.c)

target_link_libraries(lib_a lib_b)
target_link_libraries(lib_b lib_a)

