cmake_minimum_required(VERSION 3.21)

set(PETACA_VERSION_FILE "${CMAKE_CURRENT_SOURCE_DIR}/VERSION")
file(STRINGS "${PETACA_VERSION_FILE}" PETACA_VERSION LIMIT_COUNT 1)
project(Petaca VERSION "${PETACA_VERSION}" LANGUAGES Fortran)
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${PETACA_VERSION_FILE}")

# CMake does not currently provide the PIC flag for LLVMFlang on Linux.
# LLVMFlang 23 requires it for shared-library builds; older tested versions
# happen to link without it. Remove this once CMake handles LLVMFlang PIC.
if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND
   CMAKE_Fortran_COMPILER_ID STREQUAL "LLVMFlang" AND
   CMAKE_Fortran_COMPILER_VERSION VERSION_GREATER_EQUAL 23 AND
   CMAKE_Fortran_COMPILER_VERSION VERSION_LESS 24 AND
   NOT CMAKE_Fortran_COMPILE_OPTIONS_PIC)
  set(CMAKE_Fortran_COMPILE_OPTIONS_PIC "-fPIC")
endif()

if(PROJECT_IS_TOP_LEVEL)
  option(BUILD_SHARED_LIBS "Build shared libraries" OFF)
  if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
    set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
  endif()
endif()
option(PETACA_BUILD_TESTING "Build Petaca tests" ${PROJECT_IS_TOP_LEVEL})
option(PETACA_ENABLE_INSTALL "Install Petaca and its dependencies" ${PROJECT_IS_TOP_LEVEL})
option(PETACA_BUILD_EXAMPLES "Build Petaca examples" OFF)
option(PETACA_BUILD_HTML "Build HTML documentation (requires Sphinx)" OFF)
option(ENABLE_STD_MOD_PROC_NAME "Build with -assume std_mod_proc_name when using Intel" OFF)

include(cmake/FetchParameterList.cmake)
include(CheckFortranSourceCompiles)
check_fortran_source_compiles("
  use iso_fortran_env, only: real128
  real(real128) :: x
  end
" PETACA_REAL128 SRC_EXT ".f90")

function(petaca_compile_settings target)
  target_compile_definitions(${target} PRIVATE
    $<$<BOOL:${PETACA_REAL128}>:HAVE_REAL128>
    $<$<CONFIG:Release,RelWithDebInfo>:NDEBUG>)
  target_compile_options(${target} PRIVATE
    $<$<Fortran_COMPILER_ID:NAG>:-f2018>
    # Expanded assertion macros include the source path and can exceed 132 columns.
    $<$<Fortran_COMPILER_ID:GNU>:-ffree-line-length-none>
    $<$<Fortran_COMPILER_ID:Intel,IntelLLVM>:-standard-semantics>
    "$<$<AND:$<NOT:$<BOOL:${ENABLE_STD_MOD_PROC_NAME}>>,$<Fortran_COMPILER_ID:Intel,IntelLLVM>>:SHELL:-assume nostd_mod_proc_name>")
endfunction()

add_subdirectory(src)
if(PETACA_BUILD_TESTING)
  enable_testing()
  add_subdirectory(test)
  add_subdirectory(templates)
endif()
if(PETACA_BUILD_EXAMPLES OR PETACA_BUILD_TESTING)
  add_subdirectory(example)
endif()
if(PETACA_BUILD_HTML)
  list(PREPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/cmake")
  find_package(Sphinx REQUIRED)
  add_subdirectory(doc/sphinx)
endif()
