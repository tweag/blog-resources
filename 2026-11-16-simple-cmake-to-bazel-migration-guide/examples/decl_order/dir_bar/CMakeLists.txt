add_library(lib_bar lib_bar.c)
target_include_directories(lib_bar PUBLIC ${CMAKE_CURRENT_SOURCE_DIR})

add_executable(link_foo link_foo.c)
target_link_libraries(link_foo PRIVATE lib_foo)
