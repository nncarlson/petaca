if(TARGET ParameterList::parameter_list)
  return()
endif()

include(FetchContent)
FetchContent_Declare(parameter_list
  GIT_REPOSITORY https://github.com/nncarlson/parameter-list.git
  GIT_TAG 87b6e422884489a3d191e1bb7b7a2c0ec61f441a) # v1.0.2

# Use ParameterList's pinned parser unless the parent supplies a target.
set(PARAMETER_LIST_FYAJL_PROVIDER FETCH)
set(PARAMETER_LIST_ENABLE_INSTALL "${PETACA_ENABLE_INSTALL}")
FetchContent_MakeAvailable(parameter_list)
