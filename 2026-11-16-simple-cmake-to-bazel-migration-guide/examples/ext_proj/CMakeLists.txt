cmake_minimum_required(VERSION 3.28)
project(c_example)

include(ExternalProject)

find_program(BAZEL_BIN NAMES bazel)

if(NOT BAZEL_BIN)
  message(FATAL_ERROR "requires bazel in PATH")
endif()

set(ZLIB_PREFIX ${CMAKE_CURRENT_BINARY_DIR}/zlib_install_prefix)
set(ZLIB_INC "${ZLIB_PREFIX}/include")
set(ZLIB_LIB "${ZLIB_PREFIX}/lib/libz.a")

file(MAKE_DIRECTORY "${ZLIB_INC}")

ExternalProject_Add(
  zlib_proj
  GIT_REPOSITORY https://github.com/madler/zlib
  # v1.4
  GIT_TAG 99623ef7097352da7993ba614161fd6a311e046e
  BUILD_IN_SOURCE TRUE
  CONFIGURE_COMMAND ""
  BUILD_COMMAND "CC=${CMAKE_C_COMPILER}" "${BAZEL_BIN}" build //:zlib
                //:copy_public_headers
  # libz.a doesn't have write permission, makes rerun failed
  INSTALL_COMMAND rm -rf ${ZLIB_LIB}
  COMMAND cp zconf.h zlib.h "${ZLIB_INC}"
  COMMAND cp bazel-bin/libz.a "${ZLIB_LIB}"
  # required by ninja
  BUILD_BYPRODUCTS "${ZLIB_LIB}")

add_library(zlib STATIC IMPORTED)

add_dependencies(zlib zlib_proj)

set_target_properties(
  zlib PROPERTIES IMPORTED_LOCATION "${ZLIB_LIB}" INTERFACE_INCLUDE_DIRECTORIES
                                                  "${ZLIB_INC}")

add_executable(main main.c)
target_link_libraries(main zlib)
