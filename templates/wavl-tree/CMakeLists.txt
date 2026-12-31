cmake_minimum_required(VERSION 3.19)

project(wavl-tree Fortran)

if(CMAKE_SOURCE_DIR STREQUAL PROJECT_SOURCE_DIR)
  enable_testing()
endif()

add_subdirectory(src)
add_subdirectory(test)
#add_subdirectory(example)
