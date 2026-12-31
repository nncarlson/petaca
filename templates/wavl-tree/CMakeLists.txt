cmake_minimum_required(VERSION 3.19)

project(wavl-tree Fortran)

if(PROJECT_IS_TOP_LEVEL)
  enable_testing()
endif()

add_subdirectory(src)
add_subdirectory(test)
#add_subdirectory(example)
