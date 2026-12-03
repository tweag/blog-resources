
add_library(lib_a)
target_sources(lib_a 
    INTERFACE lib_a.h
    PRIVATE lib_a.c)

target_include_directories(lib_a INTERFACE ${CMAKE_CURRENT_SOURCE_DIR})

add_executable(use_b use_b.c)
target_link_libraries(use_b PRIVATE lib_b)
