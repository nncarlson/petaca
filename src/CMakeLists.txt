set(SRC
    f90_assert.F90
    fortran_dynamic_loader.F90
    map_any_type.F90
    state_history_type.F90
    secure_hash/secure_hash_class.F90
    secure_hash/secure_hash_factory.F90
    secure_hash/md5_hash_type.F90
    secure_hash/sha1_hash_type.F90
    timer_tree_type.F90
)

if(CMAKE_Fortran_COMPILER_ID MATCHES GNU)
  set_property (SOURCE secure_hash/md5_hash_type.F90
                       secure_hash/sha1_hash_type.F90
                PROPERTY COMPILE_FLAGS -fno-range-check)
endif()


add_library(petaca ${SRC})
add_library(Petaca::petaca ALIAS petaca)
petaca_compile_settings(petaca)

set(LIB_MOD_DIR "${CMAKE_CURRENT_BINARY_DIR}/mod_files/")
set_target_properties(petaca PROPERTIES Fortran_MODULE_DIRECTORY "${LIB_MOD_DIR}")
if(NOT BUILD_SHARED_LIBS AND NOT DEFINED CMAKE_POSITION_INDEPENDENT_CODE)
  set_property(TARGET petaca PROPERTY POSITION_INDEPENDENT_CODE ON)
endif()

target_link_libraries(petaca PUBLIC ${CMAKE_DL_LIBS} ParameterList::parameter_list)
target_include_directories(petaca PUBLIC
    "$<BUILD_INTERFACE:${PROJECT_SOURCE_DIR}/include>"
    "$<BUILD_INTERFACE:${LIB_MOD_DIR}>"
    "$<INSTALL_INTERFACE:lib>")

if(PETACA_ENABLE_INSTALL)
  install(TARGETS petaca EXPORT PetacaTargets LIBRARY DESTINATION lib ARCHIVE DESTINATION lib)
  install(DIRECTORY "${LIB_MOD_DIR}" DESTINATION lib)
endif()
