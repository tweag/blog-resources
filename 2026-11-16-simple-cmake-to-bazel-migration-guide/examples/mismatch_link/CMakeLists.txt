cmake_minimum_required(VERSION 3.28)
project(c_example)

add_library(foo foo.h foo.c)

add_executable(main main.c)
target_link_libraries(main foobar)
