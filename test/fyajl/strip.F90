!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!! Copyright (c) 2018, Neil N. Carlson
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

module strip_cb_type

  use,intrinsic :: iso_fortran_env, only: output_unit, int64, real64
  use fyajl_parser_type, only: fyajl_callbacks
  implicit none
  private

  type, extends(fyajl_callbacks), public :: strip_cb
    integer :: top = 1
    logical :: comma(99) = .false.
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

  subroutine push(this)
    class(strip_cb), intent(inout) :: this
    this%top = this%top + 1
    this%comma(this%top) = .false.
  end subroutine

  subroutine pop(this)
    class(strip_cb), intent(inout) :: this
    this%top = this%top - 1
  end subroutine

  subroutine write_comma(this, next)
    class(strip_cb), intent(inout) :: this
    logical, intent(in) :: next
    if (this%comma(this%top)) write(output_unit,'(",")',advance='no')
    this%comma(this%top) = next
  end subroutine

  subroutine null_value (this, message)
    class(strip_cb), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.true.)
    write(output_unit,'("null")',advance='no')
  end subroutine

  subroutine logical_value (this, value, message)
    class(strip_cb), intent(inout) :: this
    logical, intent(in) :: value
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.true.)
    if (value) then
      write(output_unit,'("true")',advance='no')
    else
      write(output_unit,'("false")',advance='no')
    end if
  end subroutine

  subroutine integer_value (this, value, message)
    class(strip_cb), intent(inout) :: this
    integer(int64), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.true.)
    write(output_unit,'(i0)',advance='no') value
  end subroutine

  subroutine real_value (this, value, message)
    class(strip_cb), intent(inout) :: this
    real(real64), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.true.)
    write(output_unit,'(es12.5)',advance='no') value
  end subroutine

  subroutine string_value (this, value, message)
    class(strip_cb), intent(inout) :: this
    character(*), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.true.)
    write(output_unit,'(3a)',advance='no') '"', value, '"'
  end subroutine

  subroutine member_name (this, value, message)
    class(strip_cb), intent(inout) :: this
    character(*), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.false.)
    write(output_unit,'(3a)',advance='no') '"', value, '":'
  end subroutine

  subroutine start_object (this, message)
    class(strip_cb), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.true.)
    write(output_unit,'("{")',advance='no')
    call push(this)
  end subroutine

  subroutine end_object (this, message)
    class(strip_cb), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    write(output_unit,'("}")',advance='no')
    call pop(this)
  end subroutine

  subroutine start_array (this, message)
    class(strip_cb), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    call write_comma(this, next=.true.)
    write(output_unit,'("[")',advance='no')
    call push(this)
  end subroutine

  subroutine end_array (this, message)
    class(strip_cb), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    write(output_unit,'("]")',advance='no')
    call pop(this)
  end subroutine

end module

program strip_json

  use, intrinsic :: iso_fortran_env, only: error_unit
  use fyajl_parser_type, only: fyajl_parser, FYAJL_ALLOW_COMMENTS, FYAJL_STATUS_OK
  use strip_cb_type, only: strip_cb
  implicit none

  integer :: unit, stat, length
  character(:), allocatable :: file
  character(512) :: iomsg
  type(strip_cb), target :: callbacks
  type(fyajl_parser) :: parser

  if (command_argument_count() /= 1) then
    write(error_unit,'(a)') 'usage: json-strip file'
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

end program strip_json
