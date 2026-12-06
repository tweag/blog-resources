cmake_minimum_required(VERSION 3.28)
project(c_example)

add_executable(code_generator code_generator.cc)

set(IN_FILE ${CMAKE_CURRENT_SOURCE_DIR}/input)
set(OUT_FILE ${CMAKE_CURRENT_BINARY_DIR}/generator_output.c)

add_custom_command(
  OUTPUT ${OUT_FILE}
  COMMENT "using ${IN_FILE} to generate ${OUT_FILE}"
  COMMAND code_generator ${IN_FILE} ${OUT_FILE}
  DEPENDS ${IN_FILE})

add_executable(main ${OUT_FILE})

# demonstrate the input argument mismatch condition

set(SECOND_OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/second_output.c")

add_custom_command(
  OUTPUT "${SECOND_OUTPUT}"
  COMMAND code_generator "input.mismatch" "${SECOND_OUTPUT}"
  DEPENDS "${IN_FILE}")

add_executable(main2 "${SECOND_OUTPUT}")
