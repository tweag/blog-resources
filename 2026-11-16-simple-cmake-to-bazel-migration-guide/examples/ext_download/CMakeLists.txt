cmake_minimum_required(VERSION 3.28)
project(c_example)

include(FetchContent)


FetchContent_Declare(
  googletest
  GIT_REPOSITORY https://github.com/google/googletest.git
  GIT_TAG        063de7e9578f82b369302001269680b4b1553359 # v1.18.0
)

FetchContent_MakeAvailable(googletest)

add_executable(main main.cc)

target_link_libraries(main gtest_main)
