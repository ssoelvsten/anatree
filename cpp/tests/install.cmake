# Run from cpp/ with cmake -P tests/install.cmake.
cmake_minimum_required(VERSION 3.19)

# Keep the test install and its manifest separate from a normal installation.
set(build "${CMAKE_CURRENT_BINARY_DIR}/build/install-test")
set(prefix "${build}/prefix")
execute_process(
  COMMAND "${CMAKE_COMMAND}" -S "${CMAKE_CURRENT_LIST_DIR}/../src" -B "${build}"
  COMMAND_ERROR_IS_FATAL ANY)
execute_process(
  COMMAND "${CMAKE_COMMAND}" --install "${build}" --prefix "${prefix}"
  COMMAND_ERROR_IS_FATAL ANY)

file(STRINGS "${build}/install_manifest.txt" files)
string(REPLACE "${prefix}/" "" files "${files}")
list(FILTER files INCLUDE REGEX "^include/")
if(NOT files STREQUAL "include/anatree.h")
  message(FATAL_ERROR "Expected only include/anatree.h, installed: ${files}")
endif()
