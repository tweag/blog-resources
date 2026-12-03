add_library(lib_b)
target_sources(lib_b
    INTERFACE lib_b.h
    PRIVATE lib_b.c)

target_include_directories(lib_b INTERFACE ${CMAKE_CURRENT_SOURCE_DIR})

add_executable(use_a use_a.c)
target_link_libraries(use_a PRIVATE lib_a)
