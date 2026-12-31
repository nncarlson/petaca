cmake_minimum_required(VERSION 3.21)

project(Petaca Fortran)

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
check_fortran_source_compiles("use::iso_fortran_env;real(real128)::x;end" PETACA_REAL128 SRC_EXT ".f90")

function(petaca_compile_settings target)
  target_compile_definitions(${target} PRIVATE
    $<$<BOOL:${PETACA_REAL128}>:HAVE_REAL128>
    $<$<CONFIG:Release,RelWithDebInfo>:NDEBUG>
    $<$<Fortran_COMPILER_ID:IntelLLVM>:INTEL_BUG20231122>
    $<$<Fortran_COMPILER_ID:Intel,IntelLLVM>:INTEL_BUG20231123>
    $<$<Fortran_COMPILER_ID:GNU>:GNU_PR114827>)
  target_compile_options(${target} PRIVATE
    $<$<Fortran_COMPILER_ID:NAG>:-f2018>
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
if(PETACA_BUILD_EXAMPLES)
  add_subdirectory(examples)
endif()
if(PETACA_BUILD_HTML)
  list(PREPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/cmake")
  find_package(Sphinx REQUIRED)
  add_subdirectory(doc/sphinx)
endif()
if(PETACA_BUILD_EXAMPLES OR PETACA_BUILD_TESTING)
  add_executable(petaca_collection examples/collection.F90)
  target_link_libraries(petaca_collection PRIVATE Petaca::petaca)
  petaca_compile_settings(petaca_collection)
  if(PETACA_BUILD_TESTING)
    add_test(NAME petaca_collection COMMAND petaca_collection)
  endif()
endif()
