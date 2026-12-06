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


set(SECOND_INPUT "${CMAKE_CURRENT_SOURCE_DIR}/input2")
set(SECOND_OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/second_output.c")

# demonstrate output mismatch and overwrite
add_custom_command(
  OUTPUT ${SECOND_OUTPUT}
  COMMENT "input mismatch example"
  COMMAND code_generator ${SECOND_INPUT} ${OUT_FILE}
  DEPENDS ${SECOND_INPUT})

add_executable(break_output
  ${SECOND_OUTPUT})
