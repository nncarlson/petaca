!!
!! YAJL_FORT -- Native streaming JSON parser with application callbacks.
!!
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

module yajl_fort

  use, intrinsic :: iso_fortran_env, only: int64, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use, intrinsic :: ieee_exceptions, only: ieee_status_type, ieee_get_status, ieee_set_status, &
      ieee_support_halting, ieee_set_halting_mode, ieee_overflow, ieee_underflow, ieee_inexact
  implicit none
  private

  integer, parameter, public :: FYAJL_TERMINATE_PARSING = 0, FYAJL_CONTINUE_PARSING = 1
  integer, parameter, public :: FYAJL_INTEGER_KIND = int64, FYAJL_REAL_KIND = real64

  type, abstract, public :: fyajl_callbacks
  contains
    procedure(cb_no_args), deferred :: start_map, end_map, null_value, start_array, end_array
    procedure(cb_string), deferred :: map_key, string_value
    procedure(cb_logical), deferred :: logical_value
    procedure(cb_integer), deferred :: integer_value
    procedure(cb_double), deferred :: double_value
  end type fyajl_callbacks

  abstract interface
    integer function cb_no_args (this)
      import fyajl_callbacks
      class(fyajl_callbacks) :: this
    end function
    integer function cb_integer (this, value)
      import fyajl_callbacks, FYAJL_INTEGER_KIND
      class(fyajl_callbacks) :: this
      integer(FYAJL_INTEGER_KIND), intent(in) :: value
    end function
    integer function cb_double (this, value)
      import fyajl_callbacks, FYAJL_REAL_KIND
      class(fyajl_callbacks) :: this
      real(FYAJL_REAL_KIND), intent(in) :: value
    end function
    integer function cb_logical (this, value)
      import fyajl_callbacks
      class(fyajl_callbacks) :: this
      logical, intent(in) :: value
    end function
    integer function cb_string (this, value)
      import fyajl_callbacks
      class(fyajl_callbacks) :: this
      character(*), intent(in) :: value
    end function
  end interface

  type, public :: fyajl_status
    private
    integer :: value
  contains
    procedure, private :: status_eq, status_ne
    generic :: operator(==) => status_eq
    generic :: operator(/=) => status_ne
  end type fyajl_status

  type(fyajl_status), parameter, public :: FYAJL_STATUS_OK = fyajl_status(0), &
      FYAJL_STATUS_CLIENT_CANCELED = fyajl_status(1), FYAJL_STATUS_ERROR = fyajl_status(2)
  public :: fyajl_get_error, fyajl_status_to_string

  integer, parameter, public :: FYAJL_ALLOW_COMMENTS = 1, FYAJL_ALLOW_BANG_COMMENTS = 32, &
      FYAJL_ALLOW_TRAILING_COMMAS = 64, FYAJL_ALLOW_LEADING_DECIMAL_POINT = 128
  ! Retain the legacy identifiers so callers can detect unsupported options at run time.
  integer, parameter, public :: FYAJL_DONT_VALIDATE_STRINGS = 2, FYAJL_ALLOW_TRAILING_GARBAGE = 4, &
      FYAJL_ALLOW_MULTIPLE_DOCUMENTS = 8, FYAJL_ALLOW_PARTIAL_DOCUMENT = 16

  integer, parameter :: uninitialized = 0, active = 1, completed = 2, failed = 3, canceled = 4
  integer, parameter :: root_value = 1, root_end = 2, object_first = 3, object_key = 4, &
      object_colon = 5, object_value = 6, object_next = 7, array_first = 8, array_value = 9, array_next = 10

  integer, parameter :: no_token = 0, map_open = 1, map_close = 2, array_open = 3, array_close = 4, &
      colon = 5, comma = 6, string_token = 7, number_token = 8, null_token = 9, true_token = 10, false_token = 11
  integer, parameter :: between_tokens = 0, after_slash = 1, line_comment = 2, block_comment = 3, &
      block_star = 4, in_string = 5, in_escape = 6, in_literal = 7, in_number = 8
  integer, parameter :: number_start = 1, number_minus = 2, number_zero = 3, number_whole = 4, &
      number_dot = 5, number_fraction = 6, number_e = 7, number_esign = 8, number_exponent = 9

  integer, parameter :: depth_limit = 4096, token_limit = 64 * 1024 * 1024
  integer, parameter :: excerpt_radius = 64, history_size = 2 * excerpt_radius
  character, parameter :: tab = achar(9), lf = achar(10), cr = achar(13), backslash = achar(92)

  type :: source_position
    integer(int64) :: byte = 1, line = 1, column = 1
  end type source_position

  type :: scanner
    integer :: state = between_tokens
    logical :: allow_comments = .false., allow_bang_comments = .false., allow_leading_point = .false.
    logical :: newline_pending = .false., token_after_newline = .false.
    type(source_position) :: token_start
    character(:), allocatable :: text
    integer :: length = 0, number_state = number_start
    character(5) :: literal = ''
    integer :: literal_length = 0, literal_matched = 0, literal_token = no_token
    character(128) :: message = ''
    type(source_position) :: error_at
  end type scanner

  type, public :: fyajl_parser
    private
    class(fyajl_callbacks), pointer :: callbacks => null()
    integer :: state = uninitialized
    logical :: started = .false., allow_trailing_commas = .false.
    type(scanner) :: lexer
    integer :: root = root_value
    integer, allocatable :: stack(:)
    integer :: depth = 0, used = 0
    type(source_position) :: position, error_at
    logical :: previous_cr = .false.
    character :: history(history_size) = ' '
    character(128) :: message = ''
    character(8 * excerpt_radius + 8) :: excerpt = ''
    integer :: excerpt_length = 0, caret_offset = 0
  contains
    procedure :: init, complete_parse, set_option, unset_option, bytes_consumed
    procedure, private :: parse_string, parse_array
    generic :: parse => parse_string, parse_array
  end type fyajl_parser

contains

  subroutine init (this, callbacks)
    class(fyajl_parser), intent(out) :: this
    class(fyajl_callbacks), intent(inout), target :: callbacks

    this%callbacks => callbacks
    this%state = active
  end subroutine init

  subroutine set_option (this, option, stat)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: option
    type(fyajl_status), intent(out), optional :: stat

    call configure(this, option, .true., stat)
  end subroutine set_option

  subroutine unset_option (this, option, stat)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: option
    type(fyajl_status), intent(out), optional :: stat

    call configure(this, option, .false., stat)
  end subroutine unset_option

  subroutine configure (this, option, enable, stat)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: option
    logical, intent(in) :: enable
    type(fyajl_status), intent(out), optional :: stat

    if (present(stat)) stat = FYAJL_STATUS_ERROR
    if (this%state == failed .or. this%state == canceled) return
    if (this%state == uninitialized) then
      call fail(this, 'Initialize the parser before configuring it.', this%position)
    else if (this%state /= active .or. this%started) then
      call fail(this, 'Set parser options before supplying input.', this%position)
    else
      select case (option)
      case (FYAJL_ALLOW_COMMENTS)
        this%lexer%allow_comments = enable
      case (FYAJL_ALLOW_BANG_COMMENTS)
        this%lexer%allow_bang_comments = enable
      case (FYAJL_ALLOW_TRAILING_COMMAS)
        this%allow_trailing_commas = enable
      case (FYAJL_ALLOW_LEADING_DECIMAL_POINT)
        this%lexer%allow_leading_point = enable
      case default
        call fail(this, 'Unsupported parser option.', this%position)
      end select
    end if
    if (this%state == failed) then
      call capture_excerpt(this, '', .false.)
    else if (present(stat)) then
      stat = FYAJL_STATUS_OK
    end if
  end subroutine configure

  subroutine parse_string (this, buffer, stat)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: buffer
    type(fyajl_status), intent(out) :: stat

#ifdef NAG_BUG20261205
    ! NAG -O3 can forward an empty substring as an absent optional argument.
    if (len(buffer, kind=int64) == 0) then
      call parse_input(this, stat, string='')
      return
    end if
#endif
    call parse_input(this, stat, string=buffer)
  end subroutine parse_string

  subroutine parse_array (this, buffer, stat)
    class(fyajl_parser), intent(inout) :: this
    character, intent(in) :: buffer(:)
    type(fyajl_status), intent(out) :: stat

    call parse_input(this, stat, bytes=buffer)
  end subroutine parse_array

  subroutine parse_input (this, stat, string, bytes)
    class(fyajl_parser), intent(inout) :: this
    type(fyajl_status), intent(out) :: stat
    character(*), intent(in), optional :: string
    character, intent(in), optional :: bytes(:)
    integer(int64) :: length, i
    integer :: token, count, k
    logical :: consumed
    character :: byte
    character(excerpt_radius) :: following

    this%used = 0
    select case (this%state)
    case (failed, canceled)
      stat = current_status(this)
      return
    case (uninitialized, completed)
      call fail(this, 'Initialize the parser before supplying input.', this%position)
      call capture_excerpt(this, '', .false.)
      stat = FYAJL_STATUS_ERROR
      return
    end select

    if (present(string)) then
      length = len(string, kind=int64)
    else
      length = size(bytes, kind=int64)
    end if
    if (length > huge(this%used)) then
      call fail(this, 'Input buffer exceeds the per-call byte limit.', this%position)
    else if (length > huge(this%position%byte) - this%position%byte) then
      call fail(this, 'Input exceeds the source position range.', this%position)
    end if
    if (length > 0) this%started = .true.

    do while (int(this%used, int64) < length .and. this%state == active)
      i = int(this%used, int64) + 1
      if (present(string)) then
        byte = string(i:i)
      else
        byte = bytes(i)
      end if
      call scan_byte(this%lexer, byte, this%position, token, consumed)
      if (consumed) then
        call remember_byte(this, byte)
        this%used = this%used + 1
      end if
      if (this%lexer%message /= '') then
        call fail(this, this%lexer%message, this%lexer%error_at)
      else if (token /= no_token) then
        call accept_token(this, token)
      end if
    end do

    if (this%state /= active) then
      count = int(min(int(excerpt_radius, int64), length - this%used, huge(this%position%byte) - this%position%byte))
      i = int(this%used, int64)
      if (present(string)) then
        following(:count) = string(i+1:i+count)
      else
        do k = 1, count
          following(k:k) = bytes(i+k)
        end do
      end if
      call capture_excerpt(this, following(:count), length - this%used > count)
    end if
    stat = current_status(this)
  end subroutine parse_input

  subroutine complete_parse (this, stat)
    class(fyajl_parser), intent(inout) :: this
    type(fyajl_status), intent(out) :: stat
    integer :: token

    select case (this%state)
    case (active)
      call scan_eof(this%lexer, this%position, token)
      if (this%lexer%message /= '') then
        call fail(this, this%lexer%message, this%lexer%error_at)
      else if (token /= no_token) then
        call accept_token(this, token)
      end if
      if (this%state == active) then
        if (this%depth /= 0) then
          call fail(this, 'Unexpected end of input. ' // expected_input(this%stack(this%depth)), this%position)
        else if (this%root == root_value) then
          call fail(this, 'Unexpected end of input. Expected a JSON value.', this%position)
        else
          this%state = completed
        end if
      end if
      if (this%state /= completed) call capture_excerpt(this, '', .false.)
    case (uninitialized)
      call fail(this, 'Initialize the parser before completing it.', this%position)
      call capture_excerpt(this, '', .false.)
    end select
    stat = current_status(this)
  end subroutine complete_parse

  integer function bytes_consumed (this)
    class(fyajl_parser), intent(in) :: this

    bytes_consumed = this%used
  end function bytes_consumed

  type(fyajl_status) function current_status (this) result(stat)
    class(fyajl_parser), intent(in) :: this

    select case (this%state)
    case (active, completed)
      stat = FYAJL_STATUS_OK
    case (canceled)
      stat = FYAJL_STATUS_CLIENT_CANCELED
    case default
      stat = FYAJL_STATUS_ERROR
    end select
  end function current_status

  pure logical function status_eq (this, other)
    class(fyajl_status), intent(in) :: this
    type(fyajl_status), intent(in) :: other

    status_eq = this%value == other%value
  end function status_eq

  pure logical function status_ne (this, other)
    class(fyajl_status), intent(in) :: this
    type(fyajl_status), intent(in) :: other

    status_ne = .not. status_eq(this, other)
  end function status_ne

  function fyajl_status_to_string (code) result(string)
    type(fyajl_status), intent(in) :: code
    character(:), allocatable :: string

    select case (code%value)
    case (FYAJL_STATUS_OK%value)
      string = 'ok'
    case (FYAJL_STATUS_CLIENT_CANCELED%value)
      string = 'client canceled parsing'
    case (FYAJL_STATUS_ERROR%value)
      string = 'parse error'
    case default
      string = 'unknown status'
    end select
  end function fyajl_status_to_string

  ! The scanner recognizes one byte at a time. A number or literal can emit
  ! a token without consuming the byte that delimits it.
  subroutine scan_byte (lex, byte, position, token, consumed)
    type(scanner), intent(inout) :: lex
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer, intent(out) :: token
    logical, intent(out) :: consumed

    token = no_token
    consumed = .true.
    select case (lex%state)
    case (between_tokens)
      select case (byte)
      case (' ', tab, lf, cr)
        if (is_newline(byte)) lex%newline_pending = .true.
        return
      case ('/')
        if (lex%allow_comments) then
          lex%state = after_slash
          return
        end if
      case ('!')
        if (lex%allow_bang_comments) then
          lex%state = line_comment
          return
        end if
      end select
      call start_token(lex, byte, position, token)
    case (after_slash)
      select case (byte)
      case ('/')
        lex%state = line_comment
      case ('*')
        lex%state = block_comment
      case default
        lex%message = 'Expected "/" or "*" after "/" to start a comment.'
        lex%error_at = position
      end select
    case (line_comment)
      if (is_newline(byte)) then
        lex%newline_pending = .true.
        lex%state = between_tokens
      end if
    case (block_comment, block_star)
      if (is_newline(byte)) lex%newline_pending = .true.
      if (lex%state == block_star .and. byte == '/') then
        lex%state = between_tokens
      else if (byte == '*') then
        lex%state = block_star
      else
        lex%state = block_comment
      end if
    case (in_string, in_escape)
      call scan_string(lex, byte, position, token)
    case (in_number)
      if (is_delimiter(lex, byte)) then
        consumed = .false.
        call finish_number(lex, position, token)
      else
        call scan_number(lex, byte, position)
      end if
    case (in_literal)
      if (lex%literal_matched == lex%literal_length) then
        consumed = .false.
        if (is_delimiter(lex, byte)) then
          token = lex%literal_token
          lex%state = between_tokens
        else
          lex%message = 'Expected a delimiter after the JSON literal.'
          lex%error_at = position
        end if
      else if (byte == lex%literal(lex%literal_matched+1:lex%literal_matched+1)) then
        lex%literal_matched = lex%literal_matched + 1
      else
        lex%message = 'Invalid JSON literal. Expected "' // trim(lex%literal) // '".'
        lex%error_at = lex%token_start
      end if
    end select
    if (lex%message /= '') consumed = .false.
  end subroutine scan_byte

  subroutine start_token (lex, byte, position, token)
    type(scanner), intent(inout) :: lex
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer, intent(out) :: token

    lex%token_start = position
    lex%token_after_newline = lex%newline_pending
    lex%newline_pending = .false.
    token = no_token
    select case (byte)
    case ('{')
      token = map_open
    case ('}')
      token = map_close
    case ('[')
      token = array_open
    case (']')
      token = array_close
    case (':')
      token = colon
    case (',')
      token = comma
    case ('"')
      lex%state = in_string
      lex%length = 0
      if (.not. allocated(lex%text)) call grow_text(lex, position)
    case ('n', 't', 'f')
      lex%state = in_literal
      select case (byte)
      case ('n')
        lex%literal = 'null'
        lex%literal_length = 4
        lex%literal_token = null_token
      case ('t')
        lex%literal = 'true'
        lex%literal_length = 4
        lex%literal_token = true_token
      case ('f')
        lex%literal = 'false'
        lex%literal_length = 5
        lex%literal_token = false_token
      end select
      lex%literal_matched = 1
    case ('-', '0':'9', '.')
      lex%state = in_number
      lex%number_state = number_start
      lex%length = 0
      call scan_number(lex, byte, position)
    case default
      lex%message = 'Unexpected byte in JSON input.'
      lex%error_at = position
    end select
  end subroutine start_token

  subroutine scan_string (lex, byte, position, token)
    type(scanner), intent(inout) :: lex
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer, intent(out) :: token
    character :: decoded

    token = no_token
    if (lex%state == in_string) then
      select case (byte)
      case ('"')
        token = string_token
        lex%state = between_tokens
      case (backslash)
        lex%state = in_escape
      case default
        if (iachar(byte) < 32) then
          lex%message = 'Unescaped control byte in JSON string.'
          lex%error_at = position
        else
          call append_byte(lex, byte, position)
        end if
      end select
      return
    end if

    select case (byte)
    case ('"', backslash, '/')
      decoded = byte
    case ('b')
      decoded = achar(8)
    case ('f')
      decoded = achar(12)
    case ('n')
      decoded = lf
    case ('r')
      decoded = cr
    case ('t')
      decoded = tab
    case ('u')
      lex%message = 'Unicode escapes are not supported in this version.'
    case default
      lex%message = 'Invalid escape in JSON string.'
    end select
    if (lex%message == '') then
      call append_byte(lex, decoded, position)
      lex%state = in_string
    else
      lex%error_at = position
    end if
  end subroutine scan_string

  subroutine scan_number (lex, byte, position)
    type(scanner), intent(inout) :: lex
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer :: next_state
    logical :: digit

    next_state = 0
    digit = iachar(byte) >= iachar('0') .and. iachar(byte) <= iachar('9')
    select case (lex%number_state)
    case (number_start, number_minus)
      if (byte == '-' .and. lex%number_state == number_start) then
        next_state = number_minus
      else if (byte == '0') then
        next_state = number_zero
      else if (digit) then
        next_state = number_whole
      else if (byte == '.' .and. lex%allow_leading_point) then
        next_state = number_dot
      end if
    case (number_zero, number_whole)
      if (digit .and. lex%number_state == number_whole) then
        next_state = number_whole
      else if (byte == '.') then
        next_state = number_dot
      else if (byte == 'e' .or. byte == 'E') then
        next_state = number_e
      end if
    case (number_dot, number_fraction)
      if (digit) then
        next_state = number_fraction
      else if (lex%number_state == number_fraction .and. (byte == 'e' .or. byte == 'E')) then
        next_state = number_e
      end if
    case (number_e, number_esign, number_exponent)
      if (digit) then
        next_state = number_exponent
      else if (lex%number_state == number_e .and. (byte == '+' .or. byte == '-')) then
        next_state = number_esign
      end if
    end select

    if (next_state /= 0) then
      lex%number_state = next_state
      call append_byte(lex, byte, position)
    else
      lex%message = 'Invalid JSON number.'
      lex%error_at = position
    end if
  end subroutine scan_number

  subroutine finish_number (lex, position, token)
    type(scanner), intent(inout) :: lex
    type(source_position), intent(in) :: position
    integer, intent(out) :: token

    token = no_token
    select case (lex%number_state)
    case (number_zero, number_whole, number_fraction, number_exponent)
      token = number_token
      lex%state = between_tokens
    case default
      lex%message = 'Incomplete JSON number. Expected a digit.'
      lex%error_at = position
    end select
  end subroutine finish_number

  subroutine scan_eof (lex, position, token)
    type(scanner), intent(inout) :: lex
    type(source_position), intent(in) :: position
    integer, intent(out) :: token

    token = no_token
    lex%error_at = position
    select case (lex%state)
    case (between_tokens, line_comment)
      lex%state = between_tokens
    case (after_slash)
      lex%message = 'Unexpected end of input. Expected "/" or "*" to start a comment.'
    case (block_comment, block_star)
      lex%message = 'Unexpected end of input. Expected "*/" to close the block comment.'
    case (in_string)
      lex%message = 'Unexpected end of input. Expected a closing quote.'
    case (in_escape)
      lex%message = 'Unexpected end of input inside a string escape.'
    case (in_literal)
      if (lex%literal_matched == lex%literal_length) then
        token = lex%literal_token
        lex%state = between_tokens
      else
        lex%message = 'Unexpected end of input. Expected JSON literal "' // trim(lex%literal) // '".'
      end if
    case (in_number)
      call finish_number(lex, position, token)
      if (token == no_token) lex%message = 'Unexpected end of input in a JSON number. Expected a digit.'
    end select
  end subroutine scan_eof

  pure logical function is_delimiter (lex, byte)
    type(scanner), intent(in) :: lex
    character, intent(in) :: byte

    select case (byte)
    case (' ', tab, lf, cr, '{', '}', '[', ']', ',', ':')
      is_delimiter = .true.
    case ('/')
      is_delimiter = lex%allow_comments
    case ('!')
      is_delimiter = lex%allow_bang_comments
    case default
      is_delimiter = .false.
    end select
  end function is_delimiter

  pure logical function is_newline (byte)
    character, intent(in) :: byte

    is_newline = byte == lf .or. byte == cr
  end function is_newline

  subroutine append_byte (lex, byte, position)
    type(scanner), intent(inout) :: lex
    character, intent(in) :: byte
    type(source_position), intent(in) :: position

    if (.not. allocated(lex%text)) then
      call grow_text(lex, position)
    else if (lex%length == len(lex%text)) then
      call grow_text(lex, position)
    end if
    if (lex%message /= '') return

    lex%length = lex%length + 1
    lex%text(lex%length:lex%length) = byte
  end subroutine append_byte

  subroutine grow_text (lex, position)
    type(scanner), intent(inout) :: lex
    type(source_position), intent(in) :: position
    character(:), allocatable :: text
    integer :: capacity, ios

    if (lex%length == token_limit) then
      lex%message = 'JSON token exceeds the token size limit.'
      lex%error_at = position
      return
    end if

    capacity = max(128, 2 * lex%length)
    allocate(character(min(token_limit, capacity)) :: text, stat=ios)
    if (ios /= 0) then
      lex%message = 'Unable to allocate JSON token storage.'
      lex%error_at = position
      return
    end if
    if (lex%length > 0) text(:lex%length) = lex%text(:lex%length)
    call move_alloc(text, lex%text)
  end subroutine grow_text

  ! Only the structural parser decides which tokens can occur next.
  subroutine accept_token (this, token)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: token
    integer :: expected
    logical :: key

    expected = this%root
    if (this%depth > 0) expected = this%stack(this%depth)
    key = .false.

    select case (token)
    case (colon)
      if (expected == object_colon) then
        this%stack(this%depth) = object_value
        return
      end if
      call unexpected_token(this, expected)
      return
    case (comma)
      select case (expected)
      case (object_next)
        this%stack(this%depth) = object_key
      case (array_next)
        this%stack(this%depth) = array_value
      case default
        call unexpected_token(this, expected)
      end select
      return
    case (map_close)
      if (expected == object_first .or. expected == object_next .or. &
          (expected == object_key .and. this%allow_trailing_commas)) then
        this%depth = this%depth - 1
      else
        call unexpected_token(this, expected)
      end if
    case (array_close)
      if (expected == array_first .or. expected == array_next .or. &
          (expected == array_value .and. this%allow_trailing_commas)) then
        this%depth = this%depth - 1
      else
        call unexpected_token(this, expected)
      end if
    case default
      key = token == string_token .and. (expected == object_first .or. expected == object_key)
      if (key) then
        this%stack(this%depth) = object_colon
      else
        select case (expected)
        case (root_value)
          this%root = root_end
        case (object_value)
          this%stack(this%depth) = object_next
        case (array_first, array_value)
          this%stack(this%depth) = array_next
        case default
          call unexpected_token(this, expected)
        end select
        if (this%state /= active) return
        if (token == map_open) call push_frame(this, object_first)
        if (token == array_open) call push_frame(this, array_first)
      end if
    end select

    if (this%state == active) call dispatch(this, token, key)
  end subroutine accept_token

  subroutine push_frame (this, frame)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: frame
    integer, allocatable :: stack(:)
    integer :: capacity, ios

    if (this%depth == depth_limit) then
      call fail(this, 'JSON nesting depth exceeds the parser limit.', this%lexer%token_start)
      return
    end if

    capacity = 0
    if (allocated(this%stack)) capacity = size(this%stack)
    if (this%depth == capacity) then
      allocate(stack(min(depth_limit, max(16, 2*capacity))), stat=ios)
      if (ios /= 0) then
        call fail(this, 'Unable to allocate JSON nesting storage.', this%lexer%token_start)
        return
      end if
      if (this%depth > 0) stack(:this%depth) = this%stack(:this%depth)
      call move_alloc(stack, this%stack)
    end if

    this%depth = this%depth + 1
    this%stack(this%depth) = frame
  end subroutine push_frame

  subroutine unexpected_token (this, expected)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: expected

    call fail(this, expected_input(expected), this%lexer%token_start)
  end subroutine unexpected_token

  function expected_input (expected) result(message)
    integer, intent(in) :: expected
    character(64) :: message

    select case (expected)
    case (root_end)
      message = 'Unexpected input after the top-level JSON value.'
    case (object_first)
      message = 'Expected an object key or "}".'
    case (object_key)
      message = 'Expected an object key after ",".'
    case (object_colon)
      message = 'Expected ":" after the object key.'
    case (object_next)
      message = 'Expected "," or "}" after the object value.'
    case (array_first)
      message = 'Expected an array value or "]".'
    case (array_next)
      message = 'Expected "," or "]" after the array value.'
    case default
      message = 'Expected a JSON value.'
    end select
  end function expected_input

  subroutine dispatch (this, token, key)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: token
    logical, intent(in) :: key
    integer :: code, ios
    integer(FYAJL_INTEGER_KIND) :: integer_value
    real(FYAJL_REAL_KIND) :: real_value

    select case (token)
    case (map_open)
      code = this%callbacks%start_map()
    case (map_close)
      code = this%callbacks%end_map()
    case (array_open)
      code = this%callbacks%start_array()
    case (array_close)
      code = this%callbacks%end_array()
    case (null_token)
      code = this%callbacks%null_value()
    case (true_token, false_token)
      code = this%callbacks%logical_value(token == true_token)
    case (string_token)
      if (key) then
        code = this%callbacks%map_key(this%lexer%text(:this%lexer%length))
      else
        code = this%callbacks%string_value(this%lexer%text(:this%lexer%length))
      end if
    case (number_token)
      if (this%lexer%number_state == number_zero .or. this%lexer%number_state == number_whole) then
        read(this%lexer%text(:this%lexer%length), *, iostat=ios) integer_value
        if (ios /= 0) then
          call fail(this, 'JSON integer is outside the signed 64-bit range.', this%lexer%token_start)
          return
        end if
        code = this%callbacks%integer_value(integer_value)
      else
        call convert_real(this%lexer%text(:this%lexer%length), real_value, ios)
        if (ios /= 0) then
          call fail(this, 'JSON real is outside the supported range or cannot be converted.', this%lexer%token_start)
          return
        end if
        code = this%callbacks%double_value(real_value)
      end if
    case default
      return
    end select

    if (code == FYAJL_TERMINATE_PARSING) then
      this%state = canceled
      this%message = 'Client canceled parsing.'
      this%error_at = this%lexer%token_start
    end if
  end subroutine dispatch

  subroutine convert_real (text, value, ios)
    character(*), intent(in) :: text
    real(FYAJL_REAL_KIND), intent(out) :: value
    integer, intent(out) :: ios
    type(ieee_status_type) :: saved

    ! The application's IEEE halting modes must not turn a conversion error
    ! into a process failure. Restore modes and flags before any callback.
    call ieee_get_status(saved)
    if (ieee_support_halting(ieee_overflow)) call ieee_set_halting_mode(ieee_overflow, .false.)
    if (ieee_support_halting(ieee_underflow)) call ieee_set_halting_mode(ieee_underflow, .false.)
    if (ieee_support_halting(ieee_inexact)) call ieee_set_halting_mode(ieee_inexact, .false.)
    read(text, *, iostat=ios) value
    if (ios == 0) then
      if (.not. ieee_is_finite(value)) ios = 1
    end if
    call ieee_set_status(saved)
  end subroutine convert_real

  subroutine fail (this, message, position)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: message
    type(source_position), intent(in) :: position

    this%state = failed
    this%message = message
    this%error_at = position
  end subroutine fail

  subroutine remember_byte (this, byte)
    class(fyajl_parser), intent(inout) :: this
    character, intent(in) :: byte

    this%history(history_slot(this%position%byte)) = byte
    this%position%byte = this%position%byte + 1
    select case (byte)
    case (cr)
      this%position%line = this%position%line + 1
      this%position%column = 1
    case (lf)
      if (.not. this%previous_cr) this%position%line = this%position%line + 1
      this%position%column = 1
    case default
      this%position%column = this%position%column + 1
    end select
    this%previous_cr = byte == cr
  end subroutine remember_byte

  pure integer function history_slot (offset)
    integer(int64), intent(in) :: offset

    history_slot = 1 + int(modulo(offset - 1, int(history_size, int64)))
  end function history_slot

  subroutine capture_excerpt (this, following, more)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: following
    logical, intent(in) :: more
    integer(int64) :: oldest, available_end, left, right, i
    integer :: n
    logical :: truncate_right
    character :: byte
    character(4) :: rendered

    oldest = max(1_int64, this%position%byte - history_size)
    available_end = this%position%byte + len(following)
    if (this%error_at%byte < oldest) this%error_at = this%position

    left = this%error_at%byte
    do while (left > oldest .and. this%error_at%byte - left < excerpt_radius)
      if (is_newline(source_byte(this, left - 1, following))) exit
      left = left - 1
    end do
    right = this%error_at%byte
    do while (right < available_end .and. right - this%error_at%byte < excerpt_radius)
      if (is_newline(source_byte(this, right, following))) exit
      right = right + 1
    end do
    truncate_right = more
    if (right < available_end) truncate_right = .not. is_newline(source_byte(this, right, following))

    this%excerpt_length = 0
    if (this%error_at%byte - left < this%error_at%column - 1) then
      this%excerpt(:3) = '...'
      this%excerpt_length = 3
    end if

    this%caret_offset = this%excerpt_length
    do i = left, right - 1
      byte = source_byte(this, i, following)
      n = 1
      if (byte == tab) then
        rendered = backslash // 't'
        n = 2
      else if (iachar(byte) < 32 .or. iachar(byte) == 127) then
        write(rendered, '(2a,z2.2)') backslash, 'x', iachar(byte)
        n = 4
      else
        rendered = byte
      end if
      this%excerpt(this%excerpt_length+1:this%excerpt_length+n) = rendered(:n)
      this%excerpt_length = this%excerpt_length + n
      if (i < this%error_at%byte) this%caret_offset = this%caret_offset + n
    end do
    if (truncate_right) then
      this%excerpt(this%excerpt_length+1:this%excerpt_length+3) = '...'
      this%excerpt_length = this%excerpt_length + 3
    end if
  end subroutine capture_excerpt

  pure character function source_byte (this, offset, following)
    class(fyajl_parser), intent(in) :: this
    integer(int64), intent(in) :: offset
    character(*), intent(in) :: following
    integer :: i

    if (offset < this%position%byte) then
      source_byte = this%history(history_slot(offset))
    else
      i = int(offset - this%position%byte) + 1
      source_byte = following(i:i)
    end if
  end function source_byte

  function fyajl_get_error (this, verbose, buffer) result(string)
    class(fyajl_parser), intent(in) :: this
    logical, intent(in), optional :: verbose
    ! The parser retains source context. This argument is accepted for old callers.
    character, intent(in), optional :: buffer(:)
    character(:), allocatable :: string
    character(96) :: location

    string = trim(this%message)
    if (string == '') return
    if (present(verbose)) then
      if (.not. verbose) return
    end if
    write(location, '(" (line ",i0,", byte column ",i0,", byte ",i0,")")') &
        this%error_at%line, this%error_at%column, this%error_at%byte
    string = string // trim(location) // lf // this%excerpt(:this%excerpt_length) // lf // &
        repeat(' ', this%caret_offset) // '^'
  end function fyajl_get_error

end module yajl_fort
