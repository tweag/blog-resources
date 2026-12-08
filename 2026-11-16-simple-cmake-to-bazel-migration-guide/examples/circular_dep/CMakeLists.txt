cmake_minimum_required(VERSION 3.28)
project(circular_dep)

add_library(static_foo STATIC lib_foo.h lib_foo.c)
add_library(static_bar STATIC lib_bar.h lib_bar.c)

target_link_libraries(static_foo static_bar)
target_link_libraries(static_bar static_foo)

add_library(share_foo SHARED lib_foo.h lib_foo.c)
add_library(share_bar SHARED lib_bar.h lib_bar.c)

target_link_libraries(share_foo share_bar)
target_link_libraries(share_bar share_foo)
