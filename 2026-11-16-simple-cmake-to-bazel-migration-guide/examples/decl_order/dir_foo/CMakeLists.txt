add_library(lib_foo lib_foo.c)
target_include_directories(lib_foo PUBLIC ${CMAKE_CURRENT_SOURCE_DIR})

add_executable(link_bar link_bar.c)
target_link_libraries(link_bar PRIVATE lib_bar)
