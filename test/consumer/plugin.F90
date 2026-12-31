subroutine load_settings()
  use parameter_list_type, only: parameter_list
  use parameter_list_json, only: parameter_list_from_json_string
  use map_any_type, only: map_any
  implicit none
  type(parameter_list), pointer :: settings
  type(map_any) :: entries
  character(:), allocatable :: message

  call parameter_list_from_json_string('{}', settings, message)
  if (.not.associated(settings)) error stop message
  call entries%insert('count', 0)
  deallocate(settings)
end subroutine
