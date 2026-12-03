cmake_minimum_required(VERSION 4.0)
project(c_example)

add_library(impl)

target_sources(
  impl
  INTERFACE impl.h
  PRIVATE impl.c)

add_library(my_lib)

target_sources(
  my_lib
  INTERFACE my_lib.h
  PRIVATE my_lib.c)

target_link_libraries(my_lib PRIVATE impl)

add_executable(use_my_lib use_my_lib.c)
target_link_libraries(use_my_lib my_lib)
