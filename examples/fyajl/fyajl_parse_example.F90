!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!! Copyright (c) 2011, 2013, Neil N. Carlson
!!
!! Permission is hereby granted, free of charge, to any person obtaining a
!! copy of this software and associated documentation files (the "Software"),
!! to deal in the Software without restriction, including without limitation
!! the rights to use, copy, modify, merge, publish, distribute, sublicense,
!! and/or sell copies of the Software, and to permit persons to whom the
!! Software is furnished to do so, subject to the following conditions:
!!
!! The above copyright notice and this permission notice shall be included
!! in all copies or substantial portions of the Software.
!!
!! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
!! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
!! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
!! THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
!! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
!! FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
!! DEALINGS IN THE SOFTWARE.
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

module echo_callbacks_type

  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fyajl_parser_type, only: fyajl_callbacks
  implicit none
  private

  type, extends(fyajl_callbacks), public :: echo_callbacks
    ! no context data is needed
  contains
    procedure :: start_object
    procedure :: end_object
    procedure :: member_name
    procedure :: null_value
    procedure :: logical_value
    procedure :: integer_value
    procedure :: real_value
    procedure :: string_value
    procedure :: start_array
    procedure :: end_array
  end type

contains

  subroutine null_value (this, message)
    class(echo_callbacks), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    write(*,*) '(null)'
  end subroutine

  subroutine logical_value (this, value, message)
    class(echo_callbacks), intent(inout) :: this
    logical, intent(in) :: value
    character(:), allocatable, intent(out) :: message
    write(*,*) value
  end subroutine

  subroutine integer_value (this, value, message)
    class(echo_callbacks), intent(inout) :: this
    integer(int64), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    write(*,*) value
  end subroutine

  subroutine real_value (this, value, message)
    class(echo_callbacks), intent(inout) :: this
    real(real64), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    write(*,*) value
  end subroutine

  subroutine string_value (this, value, message)
    class(echo_callbacks), intent(inout) :: this
    character(*), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    write(*,*) '"', value, '"'
  end subroutine

  subroutine member_name (this, value, message)
    class(echo_callbacks), intent(inout) :: this
    character(*), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    write(*,*) '"', value, '":'
  end subroutine

  subroutine start_object (this, message)
    class(echo_callbacks), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    write(*,*) '{'
  end subroutine

  subroutine end_object (this, message)
    class(echo_callbacks), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    write(*,*) '}'
  end subroutine

  subroutine start_array (this, message)
    class(echo_callbacks), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    write(*,*) '['
  end subroutine

  subroutine end_array (this, message)
    class(echo_callbacks), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    write(*,*) ']'
  end subroutine

end module echo_callbacks_type

program fyajl_parse_example

  use, intrinsic :: iso_fortran_env, only: error_unit
  use fyajl_parser_type, only: fyajl_parser, FYAJL_ALLOW_COMMENTS, FYAJL_STATUS_OK
  use echo_callbacks_type, only: echo_callbacks
  implicit none

  integer :: unit, stat, length
  character(:), allocatable :: file
  character(512) :: iomsg
  type(echo_callbacks), target :: callbacks
  type(fyajl_parser) :: parser

  if (command_argument_count() /= 1) then
    write(error_unit,'(a)') 'usage: fyajl_parse_example file'
    stop 1
  end if
  call get_command_argument(1, length=length)
  allocate(character(length) :: file)
  call get_command_argument(1, file)

  open(newunit=unit, file=file, status='old', action='read', access='stream', form='unformatted', &
      iostat=stat, iomsg=iomsg)
  if (stat /= 0) then
    write(error_unit,'(a)') trim(iomsg)
    stop 1
  end if

  call parser%init(callbacks, FYAJL_ALLOW_COMMENTS, stat)
  if (stat == FYAJL_STATUS_OK) call parser%parse_unit(unit, stat)
  close(unit)
  if (stat /= FYAJL_STATUS_OK) then
    write(error_unit,'(a)') parser%get_error()
    stop 1
  end if

end program fyajl_parse_example
