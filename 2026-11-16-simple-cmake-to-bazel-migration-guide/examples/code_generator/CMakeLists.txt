cmake_minimum_required(VERSION 4.0)
project(c_example)

add_executable(code_generator code_generator.cc)

set(IN_FILE ${CMAKE_CURRENT_SOURCE_DIR}/input)
set(OUT_FILE ${CMAKE_CURRENT_BINARY_DIR}/generator_output.c)

add_custom_command(
  OUTPUT ${OUT_FILE}
  COMMENT "using ${IN_FILE} to generate ${OUT_FILE}"
  COMMAND code_generator ${IN_FILE} ${OUT_FILE}
  DEPENDS ${IN_FILE})

add_executable(use_codegen ${OUT_FILE})

# demonstrate input mismatch condition
add_custom_command(
  OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/input_mismatch.c
  COMMENT "input mismatch example"
  COMMAND code_generator ${CMAKE_CURRENT_SOURCE_DIR}/input.mismatch
          ${CMAKE_CURRENT_BINARY_DIR}/input_mismatch.c
  DEPENDS ${IN_FILE})

add_executable(use_input_mismatch ${CMAKE_CURRENT_BINARY_DIR}/input_mismatch.c)

# demonstrate output mismatch and overwrite
add_custom_command(
  OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/output_mismatch.c
  COMMENT "input mismatch example"
  COMMAND code_generator ${CMAKE_CURRENT_SOURCE_DIR}/input2 ${OUT_FILE}
  DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/input2)

add_executable(use_output_mismatch
               ${CMAKE_CURRENT_BINARY_DIR}/output_mismatch.c)
