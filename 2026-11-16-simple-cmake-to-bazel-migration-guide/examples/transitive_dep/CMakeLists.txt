cmake_minimum_required(VERSION 3.28)
project(transitive_dep)

add_library(impl impl.c)
target_include_directories(impl PUBLIC ${CMAKE_CURRENT_SOURCE_DIR})

add_library(lib_pub lib_pub.c)
target_include_directories(lib_pub PUBLIC ${CMAKE_CURRENT_SOURCE_DIR})

target_link_libraries(lib_pub PRIVATE impl)

add_executable(main main.c)
target_link_libraries(main lib_pub)
