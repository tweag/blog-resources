cmake_minimum_required(VERSION 3.28)
project(transitive_dep)

add_library(impl)

target_sources(
  impl
  INTERFACE impl.h
  PRIVATE impl.c)

add_library(lib_pub)

target_sources(
  lib_pub
  INTERFACE lib_pub.h
  PRIVATE lib_pub.c)

target_link_libraries(lib_pub PRIVATE impl)

add_executable(main main.c)
target_link_libraries(main lib_pub)
