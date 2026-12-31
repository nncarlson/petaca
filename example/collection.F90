program collection
  use parameter_list_type, only: parameter_list
  use parameter_list_json, only: parameter_list_from_json_string
  use map_any_type, only: map_any
  implicit none

  type(parameter_list), pointer :: settings
  type(map_any) :: flags
  character(:), allocatable :: message
  logical :: enabled
  integer :: stat

  call parameter_list_from_json_string('{"enabled":true}', settings, message)
  if (.not.associated(settings)) error stop message
  call settings%get('enabled', enabled, stat)
  if (stat /= 0) error stop 'Missing enabled setting'
  deallocate(settings)

  if (enabled) call flags%insert('verbose', enabled)
  if (.not.flags%mapped('verbose')) error stop 'Expected verbose flag'
  print *, 'Verbose mode enabled'
end program
