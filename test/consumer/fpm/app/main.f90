program consumer
  use map_any_type, only: map_any
  use parameter_list_type, only: parameter_list
  use parameter_list_json, only: parameter_list_from_json_string
  use fyajl_parser_type, only: fyajl_parser
  use fortran_dynamic_loader, only: shlib, RTLD_NOW
  implicit none

  type(map_any) :: entries
  type(parameter_list), pointer :: settings
  type(fyajl_parser) :: parser
  type(shlib) :: library
  character(:), allocatable :: message
  integer :: stat
  logical :: enabled

  if (parser%bytes_consumed() /= 0) error stop 'Expected a fresh parser'
  call parameter_list_from_json_string('{"enabled":true}', settings, message)
  if (.not.associated(settings)) error stop message
  call settings%get('enabled', enabled, stat)
  if (stat /= 0) error stop 'Missing setting'
  deallocate(settings)
  if (enabled) call entries%insert('enabled', enabled)
  if (.not.entries%mapped('enabled')) error stop 'Missing map entry'

  ! Exercise the loader linkage without needing a shared library fixture.
  call library%open('/nonexistent/petaca-test-library', RTLD_NOW, stat, message)
  if (stat == 0) error stop 'Unexpected library'
end program
