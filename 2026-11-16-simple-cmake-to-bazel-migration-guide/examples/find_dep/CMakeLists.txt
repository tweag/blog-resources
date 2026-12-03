cmake_minimum_required(VERSION 3.28)
project(c_example)

find_package(ZLIB REQUIRED)

add_executable(main main.c)
target_link_libraries(main ZLIB::ZLIB)
