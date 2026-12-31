subroutine petaca_assert(file, line)

  use, intrinsic :: iso_fortran_env, only: error_unit
  implicit none

  character(*), intent(in) :: file
  integer, intent(in) :: line

  write(error_unit,'(/,3a,i0)') 'Petaca assertion failed at ', file, ':', line
  flush(error_unit)
  error stop

end subroutine petaca_assert
