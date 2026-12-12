!!
!! FYAJL_PARSER_TYPE -- Native streaming JSON parser with application callbacks.
!!
!! SPDX-License-Identifier: MIT
!!

module fyajl_parser_type

  use, intrinsic :: iso_fortran_env, only: int64, real64, iostat_end
  implicit none
  private

  type, abstract, public :: fyajl_callbacks
  contains
    procedure(cb_no_args), deferred :: start_object, end_object, null_value, start_array, end_array
    procedure(cb_string), deferred :: member_name, string_value
    procedure(cb_logical), deferred :: logical_value
    procedure(cb_integer), deferred :: integer_value
    procedure(cb_real), deferred :: real_value
  end type fyajl_callbacks

  abstract interface
    subroutine cb_no_args (this, message)
      import fyajl_callbacks
      class(fyajl_callbacks), intent(inout) :: this
      character(:), allocatable, intent(out) :: message
    end subroutine
    subroutine cb_integer (this, value, message)
      import fyajl_callbacks, int64
      class(fyajl_callbacks), intent(inout) :: this
      integer(int64), intent(in) :: value
      character(:), allocatable, intent(out) :: message
    end subroutine
    subroutine cb_real (this, value, message)
      import fyajl_callbacks, real64
      class(fyajl_callbacks), intent(inout) :: this
      real(real64), intent(in) :: value
      character(:), allocatable, intent(out) :: message
    end subroutine
    subroutine cb_logical (this, value, message)
      import fyajl_callbacks
      class(fyajl_callbacks), intent(inout) :: this
      logical, intent(in) :: value
      character(:), allocatable, intent(out) :: message
    end subroutine
    subroutine cb_string (this, value, message)
      import fyajl_callbacks
      class(fyajl_callbacks), intent(inout) :: this
      character(*), intent(in) :: value
      character(:), allocatable, intent(out) :: message
    end subroutine
  end interface

  integer, parameter, public :: FYAJL_STATUS_OK = 0, FYAJL_STATUS_CLIENT_CANCELED = 1, FYAJL_STATUS_ERROR = 2, &
      FYAJL_STATUS_DONE = 3, FYAJL_STATUS_NO_DOCUMENT = 4
  public :: fyajl_get_version

  integer, parameter, public :: FYAJL_ALLOW_COMMENTS = 1, FYAJL_DONT_VALIDATE_STRINGS = 2, FYAJL_STOP_AFTER_DOCUMENT = 4, &
      FYAJL_ALLOW_BANG_COMMENTS = 32, &
      FYAJL_ALLOW_TRAILING_COMMAS = 64, FYAJL_ALLOW_LEADING_DECIMAL_POINT = 128
  integer, parameter :: known_options = iany([FYAJL_ALLOW_COMMENTS, FYAJL_DONT_VALIDATE_STRINGS, &
      FYAJL_STOP_AFTER_DOCUMENT, FYAJL_ALLOW_BANG_COMMENTS, FYAJL_ALLOW_TRAILING_COMMAS, FYAJL_ALLOW_LEADING_DECIMAL_POINT])

  integer, parameter :: uninitialized = 0, active = 1, completed = 2, failed = 3, canceled = 4
  integer, parameter :: input_unselected = 0, buffer_input = 1, unit_input = 2, string_input = 3
  integer, parameter :: syntax_error = 1, parser_error = 2, validation_error = 3
  integer, parameter :: root_value = 1, root_end = 2, object_first = 3, object_key = 4, &
      object_colon = 5, object_value = 6, object_next = 7, array_first = 8, array_value = 9, array_next = 10

  integer, parameter :: no_token = 0, map_open = 1, map_close = 2, array_open = 3, array_close = 4, &
      colon = 5, comma = 6, string_token = 7, number_token = 8, null_token = 9, true_token = 10, false_token = 11
  integer, parameter :: between_tokens = 0, after_slash = 1, line_comment = 2, block_comment = 3, &
      block_star = 4, in_string = 5, in_escape = 6, in_literal = 7, in_number = 8, &
      in_unicode = 9, expect_low_backslash = 10, expect_low_u = 11
  integer, parameter :: number_start = 1, number_minus = 2, number_zero = 3, number_whole = 4, &
      number_dot = 5, number_fraction = 6, number_e = 7, number_esign = 8, number_exponent = 9

  integer, parameter :: depth_limit = 4096, token_limit = 64 * 1024 * 1024, unit_buffer_size = 4096
  integer, parameter :: excerpt_right_bytes = 64, excerpt_left_width = 32
  integer, parameter :: excerpt_lookahead = excerpt_right_bytes + 4  ! inspect one more UTF-8 character
  integer, parameter :: history_size = 2 * excerpt_right_bytes
  integer, parameter :: high_surrogate_first = int(z'D800'), low_surrogate_first = int(z'DC00'), &
      low_surrogate_last = int(z'DFFF')
  character, parameter :: tab = achar(9), lf = achar(10), cr = achar(13), backslash = achar(92)

  type :: source_position
    integer(int64) :: byte = 1, line = 1, column = 1
  end type

  type :: source_excerpt
    character(history_size + excerpt_left_width + 4 * excerpt_right_bytes + 6) :: text = ''
    integer :: length = 0, caret_offset = 0
  end type

  type :: excerpt_character
    character(4) :: text
    integer :: byte_count, length, width
  end type

  type :: parser_diagnostic
    character(:), allocatable :: message
    integer :: kind = parser_error
    logical :: has_position = .false.
    type(source_position) :: position
    type(source_excerpt) :: excerpt
  contains
    procedure :: set => set_diagnostic
    procedure :: format => format_diagnostic
  end type parser_diagnostic

  ! The scanner holds the state needed to turn a stream of bytes into JSON tokens.
  ! It can resume a partial token or comment in the next input buffer. Its reusable
  ! text buffer holds decoded string contents or the original spelling of a number.
  type :: scanner
    integer :: state = between_tokens
    logical :: allow_comments = .false., allow_bang_comments = .false., allow_leading_point = .false.
    logical :: validate_utf8 = .true.
    logical :: newline_pending = .false., token_after_newline = .false.
    type(source_position) :: token_start
    character(:), allocatable :: text  ! reusable token buffer
    integer :: length = 0, number_state = number_start
    integer :: unicode_unit = 0, unicode_digits = 0, high_surrogate = 0
    integer :: utf8_remaining = 0, utf8_min = 128, utf8_max = 191
    character(5) :: literal = ''
    integer :: literal_length = 0, literal_matched = 0, literal_token = no_token
    ! Allocating the message signals an error and stops scanning.
    character(:), allocatable :: message
    type(source_position) :: error_at
    integer :: error_kind = syntax_error
  contains
    procedure :: scan_byte, scan_eof, scan_whitespace
    procedure :: start_token, scan_string, scan_number, finish_number, is_delimiter
    procedure :: scan_unicode, scan_utf8, append_utf8
    procedure :: append_byte, grow_text
  end type

  type, public :: fyajl_parser
    private
    class(fyajl_callbacks), pointer :: callbacks => null()
    integer :: state = uninitialized
    integer :: input_mode = input_unselected, unit = 0
    logical :: unit_at_eof = .false.
    character(unit_buffer_size), allocatable :: unit_buffer
    integer :: unit_first = 1, unit_last = 0
    logical :: allow_trailing_commas = .false.
    logical :: stop_after_document = .false.
    type(scanner) :: lexer
    integer :: root = root_value
    integer, allocatable :: stack(:)
    integer :: depth = 0, used = 0
    type(source_position) :: position
    logical :: previous_cr = .false.
    character :: history(history_size) = ' '
    integer(int64) :: saved_token_start = 0
    type(source_excerpt) :: saved_token_excerpt
    type(parser_diagnostic) :: diagnostic
  contains
    procedure :: complete_parse, bytes_consumed, get_error, parse_unit, parse_string, next_document
    procedure, private :: init_default, init_with_options
    procedure, private :: parse_buffer_string, parse_buffer_array
    generic :: init => init_default, init_with_options
    generic :: parse_buffer => parse_buffer_string, parse_buffer_array
  end type

contains

  function fyajl_get_version() result(string)
    character(:), allocatable :: string
    ! The release script stamps this string in the archived source.
    string = '2.0'
  end function fyajl_get_version

  subroutine init_default(this, callbacks)
    class(fyajl_parser), intent(out) :: this
    class(fyajl_callbacks), intent(in), target :: callbacks

    this%callbacks => callbacks
    this%state = active
  end subroutine init_default

  subroutine init_with_options(this, callbacks, options, stat)
    class(fyajl_parser), intent(out) :: this
    class(fyajl_callbacks), intent(in), target :: callbacks
    integer, intent(in) :: options
    integer, intent(out) :: stat

    if (iand(options, not(known_options)) /= 0) then
      call fail(this, 'Unsupported parser option bits')
      stat = FYAJL_STATUS_ERROR
      return
    end if

    this%callbacks => callbacks
    this%state = active
    this%lexer%allow_comments = iand(options, FYAJL_ALLOW_COMMENTS) /= 0
    this%lexer%validate_utf8 = iand(options, FYAJL_DONT_VALIDATE_STRINGS) == 0
    this%stop_after_document = iand(options, FYAJL_STOP_AFTER_DOCUMENT) /= 0
    this%lexer%allow_bang_comments = iand(options, FYAJL_ALLOW_BANG_COMMENTS) /= 0
    this%allow_trailing_commas = iand(options, FYAJL_ALLOW_TRAILING_COMMAS) /= 0
    this%lexer%allow_leading_point = iand(options, FYAJL_ALLOW_LEADING_DECIMAL_POINT) /= 0
    stat = FYAJL_STATUS_OK
  end subroutine init_with_options

  subroutine parse_string(this, text, stat)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: text
    integer, intent(out) :: stat

    if (.not. select_input_mode(this, string_input)) then
      stat = FYAJL_STATUS_ERROR
      return
    end if
    if (this%state == active .and. this%stop_after_document) then
      call fail(this, 'parse_string() requires FYAJL_STOP_AFTER_DOCUMENT to be disabled')
      stat = FYAJL_STATUS_ERROR
      return
    end if

    call parse_input(this, len(text, kind=int64), text, stat)
    if (stat == FYAJL_STATUS_OK) call finish_input(this, stat)
  end subroutine parse_string

  subroutine parse_buffer_string(this, buffer, stat)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: buffer
    integer, intent(out) :: stat
    ! Sequence association views the scalar string as length-one characters.
    if (select_input_mode(this, buffer_input)) then
      call parse_input(this, len(buffer, kind=int64), buffer, stat)
    else
      stat = FYAJL_STATUS_ERROR
    end if
  end subroutine

  subroutine parse_buffer_array(this, buffer, stat)
    class(fyajl_parser), intent(inout) :: this
    character, intent(in) :: buffer(:)
    integer, intent(out) :: stat
    if (select_input_mode(this, buffer_input)) then
      call parse_input(this, size(buffer, kind=int64), buffer, stat)
    else
      stat = FYAJL_STATUS_ERROR
    end if
  end subroutine

  logical function select_input_mode(this, mode) result(selected)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: mode

    selected = this%input_mode == input_unselected .or. this%input_mode == mode
    if (.not. selected) then
      this%used = 0
      call fail(this, 'Call init() before changing input methods')
    else if (this%state == active) then
      this%input_mode = mode
    end if
  end function select_input_mode

  ! Feed chunks to the common parser and keep the unconsumed suffix for
  ! the next call when stop mode reaches a document boundary.
  subroutine parse_unit(this, unit, stat)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: unit
    integer, intent(out) :: stat
    character(unit_buffer_size), allocatable :: buffer
    integer(int64) :: count

    call begin_unit_input(this, unit, stat)
    if (stat /= FYAJL_STATUS_OK) return

    do while (unit_input_available(this, unit_buffer_size))
      count = int(this%unit_last - this%unit_first + 1, int64)
      ! Pass the input separately from the parser without copying the suffix.
      call move_alloc(this%unit_buffer, buffer)
      call parse_input(this, count, buffer(this%unit_first:this%unit_last), stat)
      call move_alloc(buffer, this%unit_buffer)
      this%unit_first = this%unit_first + this%used
      if (stat /= FYAJL_STATUS_OK) return
    end do

    call finish_input(this, stat)
  end subroutine parse_unit

  ! Scan leading whitespace and comments without starting a token or
  ! invoking a callback. At EOF, finish_input can only report NO_DOCUMENT
  ! or a bad comment because the scanner has not started a value.
  subroutine next_document(this, unit, stat)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: unit
    integer, intent(out) :: stat
    logical :: consumed
    character :: byte
    character(excerpt_lookahead) :: following
    integer :: remaining, count

    call begin_unit_input(this, unit, stat)
    if (stat /= FYAJL_STATUS_OK) return
    if (.not. this%stop_after_document) then
      call fail(this, 'next_document() requires FYAJL_STOP_AFTER_DOCUMENT')
      stat = FYAJL_STATUS_ERROR
      return
    end if

    ! Use any buffered suffix first. Read only as needed once it runs out.
    do while (unit_input_available(this, 1))
      if (this%position%byte == huge(this%position%byte)) then
        call fail(this, 'Input exceeds the source position range', this%position)
        call capture_excerpt(this, '', .false.)
        exit
      end if
      byte = this%unit_buffer(this%unit_first:this%unit_first)
      call this%lexer%scan_whitespace(byte, this%position, consumed)
      if (allocated(this%lexer%message)) then
        call fail(this, this%lexer%message, this%lexer%error_at, this%lexer%error_kind)
        remaining = this%unit_last - this%unit_first + 1
        count = int(min(int(remaining, int64), int(excerpt_lookahead, int64), huge(this%position%byte) - this%position%byte))
        following = this%unit_buffer(this%unit_first:this%unit_first + count - 1)
        call capture_excerpt(this, following(:count), remaining > count)
        exit
      end if
      if (.not. consumed) exit
      call remember_byte(this, byte)
      this%unit_first = this%unit_first + 1
    end do

    if (this%unit_at_eof .and. this%unit_first > this%unit_last) then
      call finish_input(this, stat)
    else
      stat = current_status(this)
    end if
  end subroutine next_document

  subroutine begin_unit_input(this, unit, stat)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: unit
    integer, intent(out) :: stat
    logical :: first_call, opened
    character(12) :: access, form, action
    character(512) :: iom
    integer :: ios

    first_call = this%input_mode == input_unselected
    if (.not. select_input_mode(this, unit_input)) then
      stat = FYAJL_STATUS_ERROR
      return
    end if
    if (this%state == uninitialized) call fail(this, 'Initialize the parser before supplying input')
    if (this%state == failed .or. this%state == canceled) then
      stat = current_status(this)
      return
    end if

    if (first_call) then
      inquire(unit=unit, opened=opened, access=access, form=form, action=action, iostat=ios, iomsg=iom)
      if (ios /= 0) then
        call fail_io(this, 'Unit inquiry', ios, iom)
      else if (.not. opened) then
        call fail(this, 'Input unit is not open')
      else if (access /= 'STREAM' .or. form /= 'UNFORMATTED') then
        call fail(this, 'Input unit must have unformatted stream access')
      else if (action /= 'READ' .and. action /= 'READWRITE') then
        call fail(this, 'Input unit is not open for reading')
      else
        this%unit = unit
        allocate(this%unit_buffer, stat=ios)
        if (ios == 0) then
          this%unit_buffer = ''
        else
          call fail(this, 'Unable to allocate the unit input buffer')
        end if
      end if
    else if (this%unit /= unit) then
      call fail(this, 'Call init() before changing input units')
    else if (this%state == completed) then
      if (.not. this%stop_after_document) then
        call fail(this, 'Initialize the parser before supplying input')
      else if (this%root == root_end) then
        ! The scanner is between tokens and all containers have closed.
        ! Preserve the source position, buffered input, and callback association.
        this%root = root_value
        this%saved_token_start = 0
        this%state = active
      end if
    end if

    stat = current_status(this)
  end subroutine begin_unit_input

  ! A failed input statement leaves its input item undefined. Read single
  ! bytes so EOF does not discard a partially filled chunk.
  logical function unit_input_available(this, limit) result(available)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: limit
    character :: byte
    character(512) :: iom
    integer :: i, ios

    available = this%unit_first <= this%unit_last
    if (available .or. this%unit_at_eof) return
    this%unit_first = 1
    this%unit_last = 0
    do i = 1, limit
      read(this%unit, iostat=ios, iomsg=iom) byte
      select case (ios)
      case (0)
        this%unit_buffer(i:i) = byte
        this%unit_last = i
      case (iostat_end)
        this%unit_at_eof = .true.
        exit
      case default
        call fail_io(this, 'Read', ios, iom)
        return
      end select
    end do
    available = this%unit_last > 0
  end function unit_input_available

  subroutine fail_io(this, operation, ios, iom)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: operation, iom
    integer, intent(in) :: ios
    character(32) :: code

    write(code, '(i0)') ios
    call fail(this, operation // ' failed (IOSTAT=' // trim(code) // '): ' // trim(iom))
  end subroutine fail_io

  ! Parse one buffer. Retain scanner and grammar state across calls so
  ! tokens and containers can span buffers.
  ! Return the parser status in STAT. BYTES_CONSUMED gives the number of bytes
  ! consumed from this buffer. FINISH_INPUT signals the end of input.
  !
  ! Parser state   Meaning
  ! uninitialized  Initial state before INIT.
  ! active         Ready to scan input after INIT.
  ! completed      Reached end of input or stopped at the document boundary.
  ! failed         The parser recorded an error.
  ! canceled       A callback requested that parsing stop.

  subroutine parse_input(this, length, buffer, stat)

    class(fyajl_parser), intent(inout) :: this
    integer(int64), intent(in) :: length
    character, intent(in) :: buffer(length)
    integer, intent(out) :: stat

    integer(int64) :: i
    integer :: token, count, k
    logical :: consumed
    character :: byte
    character(excerpt_lookahead) :: following

    this%used = 0

    ! Require an active parser before scanning any input.
    select case (this%state)
    case (failed, canceled)
      stat = current_status(this)
      return
    case (uninitialized, completed)
      call fail(this, 'Initialize the parser before supplying input')
      stat = FYAJL_STATUS_ERROR
      return
    end select

    ! Guard both byte counters against overflow on extremely large inputs.
    if (length > huge(this%used)) then
      call fail(this, 'Input buffer exceeds the per-call byte limit', this%position)
    else if (length > huge(this%position%byte) - this%position%byte) then
      call fail(this, 'Input exceeds the source position range', this%position)
    end if

    ! Scan the buffer one byte at a time. Advance only when SCAN_BYTE
    ! consumes the byte, so a delimiter that completes a token can be
    ! scanned again. Pass each complete token to ACCEPT_TOKEN to check
    ! the grammar and dispatch any applicable callback. After the top-level
    ! value, either stop at the boundary or accept whitespace and enabled
    ! comments until EOF.

    do while (int(this%used, int64) < length .and. this%state == active)
      i = int(this%used, int64) + 1
      byte = buffer(i)
      if (this%root == root_end .and. this%depth == 0) then
        token = no_token
        call this%lexer%scan_whitespace(byte, this%position, consumed)
        if (.not. consumed .and. .not. allocated(this%lexer%message)) then
          call fail(this, expected_input(root_end), this%position, syntax_error)
          exit
        end if
      else
        call this%lexer%scan_byte(byte, this%position, token, consumed, &
                                  .not. this%stop_after_document .or. this%depth > 0)
      end if
      if (consumed) then
        call remember_byte(this, byte)  ! update the circular history and source position
        this%used = this%used + 1
      end if
      if (allocated(this%lexer%message)) then
        call fail(this, this%lexer%message, this%lexer%error_at, this%lexer%error_kind)
      else if (token /= no_token) then
        call accept_token(this, token)
        if (this%state == active .and. this%stop_after_document .and. this%root == root_end .and. this%depth == 0) then
          this%state = completed
        end if
      end if
    end do

    if (this%state == failed .or. this%state == canceled) then
      count = int(min(int(excerpt_lookahead, int64), length - this%used, &
                      huge(this%position%byte) - this%position%byte))
      i = int(this%used, int64)
      do k = 1, count
        following(k:k) = buffer(i+k)
      end do
      call capture_excerpt(this, following(:count), length - this%used > count)
    end if

    stat = current_status(this)

  end subroutine parse_input

  integer function bytes_consumed(this)
    class(fyajl_parser), intent(in) :: this
    bytes_consumed = 0
    if (this%input_mode == buffer_input) bytes_consumed = this%used
  end function

  subroutine complete_parse(this, stat)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(out) :: stat

    if (select_input_mode(this, buffer_input)) then
      call finish_input(this, stat)
    else
      stat = FYAJL_STATUS_ERROR
    end if
  end subroutine complete_parse

  ! Signal end of input to SCAN_EOF and pass any final token to ACCEPT_TOKEN.
  ! All containers must be closed. In stop-after-document mode, EOF may
  ! also occur before a document begins.
  ! For a completed, failed, or canceled parser, return its existing status.

  subroutine finish_input(this, stat)

    class(fyajl_parser), intent(inout) :: this
    integer, intent(out) :: stat

    integer :: token

    select case (this%state)
    case (active)
      call this%lexer%scan_eof(this%position, token)
      if (allocated(this%lexer%message)) then
        call fail(this, this%lexer%message, this%lexer%error_at, this%lexer%error_kind)
      else if (token /= no_token) then
        call accept_token(this, token)
      end if
      if (this%state == active) then
        if (this%depth /= 0) then
          call fail(this, 'End of input. ' // expected_input(this%stack(this%depth)), this%position, syntax_error)
        else if (this%root == root_value .and. .not. this%stop_after_document) then
          call fail(this, 'Expected a JSON value before end of input', this%position, syntax_error)
        else
          this%state = completed
        end if
      end if
      if (this%state /= completed) call capture_excerpt(this, '', .false.)
    case (uninitialized)
      call fail(this, 'Initialize the parser before completing it')
    end select

    stat = current_status(this)

  end subroutine finish_input

  ! In stop-after-document mode, report whether completion delivered a
  ! document or reached EOF before one began.

  integer function current_status(this) result(stat)
    class(fyajl_parser), intent(in) :: this
    select case (this%state)
    case (active)
      stat = FYAJL_STATUS_OK
    case (completed)
      stat = FYAJL_STATUS_OK
      if (this%stop_after_document) then
        stat = merge(FYAJL_STATUS_NO_DOCUMENT, FYAJL_STATUS_DONE, this%root == root_value)
      end if
    case (canceled)
      stat = FYAJL_STATUS_CLIENT_CANCELED
    case default
      stat = FYAJL_STATUS_ERROR
    end select
  end function

  ! Check a complete scanner token against the top stack frame, or the root
  ! state at depth zero. Advance the enclosing state before pushing a new
  ! container frame.
  !
  ! State          Expected input
  ! root_value     Top-level value.
  ! root_end       Whitespace, enabled comments, and end of input.
  ! object_first   String key or "}" for an empty object.
  ! object_key     String key after a comma.
  ! object_colon   ":" after a key.
  ! object_value   Value after a colon.
  ! object_next    "," or "}" after a value.
  ! array_first    Value or "]" for an empty array.
  ! array_value    Value after a comma.
  ! array_next     "," or "]" after a value.
  !
  ! The trailing-comma option also allows "}" in object_key and "]" in array_value.
  !
  ! Commas and colons advance the grammar without a callback. Dispatch the
  ! remaining accepted tokens, marking strings in key position as object keys.
  ! DISPATCH can fail on numeric conversion or stop on callback cancellation.

  subroutine accept_token(this, token)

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

  ! Push the initial grammar state for a newly opened array or object.
  ! Grow the stack as needed up to depth_limit. A depth or allocation error
  ! is reported at the opening token, before the stack depth changes.
  ! ACCEPT_TOKEN pops a frame by decrementing depth when a container closes,
  ! leaving the allocated stack available for reuse.

  subroutine push_frame(this, frame)

    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: frame
    integer, allocatable :: stack(:)
    integer :: capacity, ios

    if (this%depth == depth_limit) then
      call fail(this, 'JSON nesting depth exceeds the parser limit', this%lexer%token_start)
      return
    end if

    capacity = 0
    if (allocated(this%stack)) capacity = size(this%stack)
    if (this%depth == capacity) then
      allocate(stack(min(depth_limit, max(16, 2*capacity))), stat=ios)
      if (ios /= 0) then
        call fail(this, 'Unable to allocate JSON nesting storage', this%lexer%token_start)
        return
      end if
      if (this%depth > 0) stack(:this%depth) = this%stack(:this%depth)
      call move_alloc(stack, this%stack)
    end if

    this%depth = this%depth + 1
    this%stack(this%depth) = frame

  end subroutine push_frame

  ! Invoke the callback for a token accepted by ACCEPT_TOKEN. The key flag
  ! selects the object-key callback for a string. Convert number text to an
  ! integer or real according to the final number state before invoking its
  ! callback. Report conversion errors and callback cancellation at the token start.

  subroutine dispatch(this, token, key)

    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: token
    logical, intent(in) :: key

    integer :: ios, i, byte_code
    character(:), allocatable :: message
    integer(int64) :: integer_value
    real(real64) :: real_value

    select case (token)
    case (map_open)
      call this%callbacks%start_object(message)
    case (map_close)
      call this%callbacks%end_object(message)
    case (array_open)
      call this%callbacks%start_array(message)
    case (array_close)
      call this%callbacks%end_array(message)
    case (null_token)
      call this%callbacks%null_value(message)
    case (true_token, false_token)
      call this%callbacks%logical_value(token == true_token, message)
    case (string_token)
      if (key) then
        call this%callbacks%member_name(this%lexer%text(:this%lexer%length), message)
      else
        call this%callbacks%string_value(this%lexer%text(:this%lexer%length), message)
      end if
    case (number_token)
      if (this%lexer%number_state == number_zero .or. this%lexer%number_state == number_whole) then
        read(this%lexer%text(:this%lexer%length), *, iostat=ios) integer_value
        if (ios /= 0) then
          call fail(this, 'Integer outside signed 64-bit range', this%lexer%token_start)
          return
        end if
        call this%callbacks%integer_value(integer_value, message)
      else
        call convert_real(this%lexer%text(:this%lexer%length), real_value, ios)
        if (ios /= 0) then
          call fail(this, 'Real out of range or conversion failed', this%lexer%token_start)
          return
        end if
        call this%callbacks%real_value(real_value, message)
      end if
    case default
      return
    end select

    if (allocated(message)) then
      ! Replace control characters to keep the explanation on the caret line.
      do i = 1, len(message)
        byte_code = iachar(message(i:i))
        if (byte_code < 32 .or. byte_code == 127) message(i:i) = ' '
      end do
      if (message == '') message = 'Client canceled parsing'
      call fail(this, message, this%lexer%token_start, validation_error)
    end if

  end subroutine dispatch

  ! Convert a syntax-checked number token with an internal READ. Mask the
  ! supported overflow, underflow, and inexact traps during conversion so the
  ! parser can handle failures. Return a nonzero ios if the READ fails or the
  ! result is nonfinite. Restore the caller's IEEE modes and flags before
  ! returning to DISPATCH.

  subroutine convert_real(text, value, ios)

    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use, intrinsic :: ieee_exceptions, only: ieee_status_type, ieee_get_status, ieee_set_status, &
        ieee_support_halting, ieee_set_halting_mode, ieee_overflow, ieee_underflow, ieee_inexact

    character(*), intent(in) :: text
    real(real64), intent(out) :: value
    integer, intent(out) :: ios

    type(ieee_status_type) :: saved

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

  ! UNEXPECTED_TOKEN uses EXPECTED_INPUT to describe what the grammar
  ! expected and reports the error at the start of the offending token.
  ! FAIL stops the parser and records the diagnostic.
  ! CAPTURE_EXCERPT attaches source context when the parser has it.

  subroutine unexpected_token(this, expected)
    class(fyajl_parser), intent(inout) :: this
    integer, intent(in) :: expected
    call fail(this, expected_input(expected), this%lexer%token_start, syntax_error)
  end subroutine

  function expected_input(expected) result(message)
    integer, intent(in) :: expected
    character(64) :: message
    select case (expected)
    case (root_end)
      message = 'Unexpected input after the top-level JSON value'
    case (object_first)
      message = 'Expected an object key or "}"'
    case (object_key)
      message = 'Expected an object key after ","'
    case (object_colon)
      message = 'Expected ":" after the object key'
    case (object_next)
      message = 'Expected "," or "}" after the object value'
    case (array_first)
      message = 'Expected an array value or "]"'
    case (array_next)
      message = 'Expected "," or "]" after the array value'
    case default
      message = 'Expected a JSON value'
    end select
  end function expected_input

  subroutine fail(this, message, position, kind)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: message
    type(source_position), intent(in), optional :: position
    integer, intent(in), optional :: kind

    call this%diagnostic%set(message, position, kind)
    this%state = failed
    if (this%diagnostic%kind == validation_error) this%state = canceled
  end subroutine fail

  subroutine set_diagnostic(this, message, position, kind)
    class(parser_diagnostic), intent(out) :: this
    character(*), intent(in) :: message
    type(source_position), intent(in), optional :: position
    integer, intent(in), optional :: kind

    this%message = trim(message)
    if (present(kind)) this%kind = kind
    this%has_position = present(position)
    if (present(position)) this%position = position
  end subroutine set_diagnostic

  ! Return an empty string when there is no diagnostic. By default, include
  ! the category and any source context. Set VERBOSE to .false. to return
  ! only the explanation.
  function get_error(this, verbose) result(string)
    class(fyajl_parser), intent(in) :: this
    logical, intent(in), optional :: verbose
    character(:), allocatable :: string

    string = this%diagnostic%format(verbose)
  end function get_error

  function format_diagnostic(this, verbose) result(string)
    class(parser_diagnostic), intent(in) :: this
    logical, intent(in), optional :: verbose
    character(:), allocatable :: string, category
    character(96) :: location

    string = ''
    if (.not. allocated(this%message)) return
    string = this%message
    if (present(verbose)) then
      if (.not. verbose) return
    end if
    select case (this%kind)
    case (syntax_error)
      category = 'JSON syntax error'
    case (validation_error)
      category = 'Validation error'
    case default
      category = 'Parser error'
    end select
    if (this%has_position) then
      write(location, '(" (line ",i0,", byte column ",i0,", byte ",i0,")")') &
          this%position%line, this%position%column, this%position%byte
      string = category // trim(location) // lf // this%excerpt%text(:this%excerpt%length) // lf // &
          repeat(' ', this%excerpt%caret_offset) // '^ ' // string
    else
      string = category // ': ' // string
    end if
  end function format_diagnostic

  ! The circular history retains the last HISTORY_SIZE consumed bytes across
  ! input buffers so error excerpts can include preceding context.
  ! HISTORY_SLOT maps an absolute byte position to a slot for both writing
  ! and reading. REMEMBER_BYTE overwrites the oldest byte when the history
  ! is full.

  pure integer function history_slot(offset)
    integer(int64), intent(in) :: offset
    history_slot = 1 + int(modulo(offset - 1, int(history_size, int64)))
  end function

  ! Store the consumed byte in the history slot for its current position,
  ! then update the byte offset, line, and byte column for the next input byte.
  ! Remember whether the byte was a CR so a following LF counts as part of
  ! the same line break even across input buffers.

  subroutine remember_byte(this, byte)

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

    ! Save a long token's opening while the full excerpt is still in history.
    if (this%position%byte - this%lexer%token_start%byte == excerpt_lookahead) then
      select case (this%lexer%state)
      case (in_string, in_escape, in_number, in_unicode, expect_low_backslash, expect_low_u)
        this%saved_token_excerpt = make_excerpt(this, this%lexer%token_start, '', .false.)
        this%saved_token_start = this%lexer%token_start%byte
      end select
    end if

  end subroutine remember_byte

  ! Retrieve a byte by its absolute input position. Positions before the
  ! next input byte refer to the circular history. The next byte and any
  ! later bytes come from FOLLOWING, the unconsumed input for the excerpt.
  ! The requested position must be within the retained history or FOLLOWING.

  pure character function source_byte(this, offset, following)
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
  end function

  ! Reuse a long token's saved excerpt for errors at its opening byte.
  ! Otherwise, build the excerpt from the history and available input.
  subroutine capture_excerpt(this, following, more)
    class(fyajl_parser), intent(inout) :: this
    character(*), intent(in) :: following
    logical, intent(in) :: more

    if (this%diagnostic%position%byte == this%saved_token_start) then
      this%diagnostic%excerpt = this%saved_token_excerpt
    else
      this%diagnostic%excerpt = make_excerpt(this, this%diagnostic%position, following, more)
    end if
  end subroutine capture_excerpt

  ! Build a bounded excerpt around AT. Fit the left context by display
  ! width and the right context by source bytes. Both ends keep complete
  ! UTF-8 characters and their common combining accents together.

  function make_excerpt(this, at, following, more) result(excerpt)

    class(fyajl_parser), intent(in) :: this
    type(source_position), intent(in) :: at
    character(*), intent(in) :: following
    logical, intent(in) :: more

    type(source_excerpt) :: excerpt
    type(excerpt_character) :: characters(history_size + excerpt_right_bytes), item
    integer(int64) :: line_start, offset, available_end
    integer :: first, last, left_width, base_character, i, n, code
    logical :: truncate_left, truncate_right

    line_start = at%byte - at%column + 1
    offset = max(line_start, this%position%byte - history_size)
    available_end = this%position%byte + len(following)

    ! The history can start partway through a UTF-8 character.
    truncate_left = offset > line_start
    if (truncate_left) then
      do while (offset < at%byte)
        code = iachar(source_byte(this, offset, following))
        if (code < 128 .or. code > 191) exit
        offset = offset + 1
      end do
    end if

    last = 0
    left_width = 0
    do while (offset < at%byte)
      item = excerpt_character_at(this, offset, at%byte, following)
      last = last + 1
      characters(last) = item
      left_width = left_width + item%width
      offset = offset + item%byte_count
    end do

    first = 1
    do while (left_width > excerpt_left_width)
      left_width = left_width - characters(first)%width
      first = first + 1
    end do
    if (truncate_left .or. first > 1) then
      do while (first <= last)
        if (characters(first)%width /= 0) exit
        first = first + 1
      end do
      excerpt%text(:3) = '...'
      excerpt%length = 3
    end if
    excerpt%caret_offset = excerpt%length + left_width

    truncate_right = more
    base_character = last + 1
    do while (offset < available_end)
      if (is_newline(source_byte(this, offset, following))) then
        truncate_right = .false.
        exit
      end if
      item = excerpt_character_at(this, offset, available_end, following)
      if (offset - at%byte + item%byte_count > excerpt_right_bytes) then
        if (item%width == 0) last = base_character - 1
        truncate_right = .true.
        exit
      end if
      if (item%width /= 0) base_character = last + 1
      last = last + 1
      characters(last) = item
      offset = offset + item%byte_count
    end do

    do i = first, last
      n = characters(i)%length
      excerpt%text(excerpt%length+1:excerpt%length+n) = characters(i)%text(:n)
      excerpt%length = excerpt%length + n
    end do

    if (truncate_right) then
      excerpt%text(excerpt%length+1:excerpt%length+3) = '...'
      excerpt%length = excerpt%length + 3
    end if

  end function make_excerpt

  ! A printable character uses one column, except that the Combining
  ! Diacritical Marks block (U+0300 through U+036F) adds no width.
  ! Escape control bytes and malformed UTF-8 so the excerpt stays readable.
  function excerpt_character_at(this, offset, limit, following) result(item)
    class(fyajl_parser), intent(in) :: this
    integer(int64), intent(in) :: offset, limit
    character(*), intent(in) :: following
    type(excerpt_character) :: item
    integer :: code, length, codepoint

    item = excerpt_character(source_byte(this, offset, following), 1, 1, 1)
    code = iachar(item%text(1:1))
    select case (code)
    case (32:126)
      return
    case (9)
      item = excerpt_character(backslash // 't', 1, 2, 2)
      return
    case (194:244)
      call read_excerpt_utf8(this, offset, limit, following, code, item%text, length, codepoint)
      if (length > 0) then
        item%byte_count = length
        item%length = length
        if (codepoint >= int(z'0300') .and. codepoint <= int(z'036F')) item%width = 0
        return
      end if
    end select

    write(item%text, '(2a,z2.2)') backslash, 'x', code
    item%length = 4
    item%width = 4
  end function excerpt_character_at

  ! Decode a character whose leading byte is in 194:244. A zero length
  ! leaves the caller at the first byte of an invalid or incomplete sequence.
  pure subroutine read_excerpt_utf8(this, offset, limit, following, lead, bytes, length, codepoint)
    class(fyajl_parser), intent(in) :: this
    integer(int64), intent(in) :: offset, limit
    character(*), intent(in) :: following
    integer, intent(in) :: lead
    character(4), intent(inout) :: bytes
    integer, intent(out) :: length, codepoint
    integer :: required, minimum, i, code

    length = 0
    select case (lead)
    case (:223)
      required = 2
      minimum = 128
      codepoint = lead - 192
    case (224:239)
      required = 3
      minimum = 2048
      codepoint = lead - 224
    case default
      required = 4
      minimum = 65536
      codepoint = lead - 240
    end select
    if (required > limit - offset) return

    do i = 2, required
      bytes(i:i) = source_byte(this, offset + (i - 1), following)
      code = iachar(bytes(i:i))
      if (code < 128 .or. code > 191) return
      codepoint = 64 * codepoint + code - 128
    end do
    if (codepoint < minimum .or. codepoint > int(z'10FFFF')) return
    if (codepoint >= high_surrogate_first .and. codepoint <= low_surrogate_last) return
    length = required
  end subroutine read_excerpt_utf8

  ! Scan whitespace and enabled comments without starting a token. Leave
  ! the first byte of other input unconsumed.

  subroutine scan_whitespace(this, byte, position, consumed)

    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    logical, intent(out) :: consumed

    consumed = .true.
    select case (this%state)
    case (between_tokens)
      select case (byte)
      case (' ', tab, lf, cr)
        if (is_newline(byte)) this%newline_pending = .true.
      case ('/')
        consumed = this%allow_comments
        if (consumed) this%state = after_slash
      case ('!')
        consumed = this%allow_bang_comments
        if (consumed) this%state = line_comment
      case default
        consumed = .false.
      end select

    case (after_slash)
      select case (byte)
      case ('/')
        this%state = line_comment
      case ('*')
        this%state = block_comment
      case default
        this%message = 'Expected "/" or "*" after "/"'
        this%error_at = position
        consumed = .false.
      end select

    case (line_comment)
      if (is_newline(byte)) then
        this%newline_pending = .true.
        this%state = between_tokens
      end if

    case (block_comment, block_star)
      if (is_newline(byte)) this%newline_pending = .true.
      if (this%state == block_star .and. byte == '/') then
        this%state = between_tokens
      else if (byte == '*') then
        this%state = block_star
      else
        this%state = block_comment
      end if

    case default
      consumed = .false.
    end select

  end subroutine scan_whitespace

  ! Scan one input byte at POSITION. The scanner state lets a token or
  ! comment span input buffers. Return NO_TOKEN when this byte does not
  ! complete a token. CONSUMED tells PARSE_INPUT whether to advance.
  !
  ! State                 Meaning
  ! between_tokens        Skip whitespace, check for comments, or call START_TOKEN.
  ! after_slash           Expect "/" or "*" to choose the comment kind.
  ! line_comment          Consume comment text up to a line break.
  ! block_comment         Consume comment text and look for "*".
  ! block_star            A "*" was seen in a block comment. "/" closes it.
  ! in_string             Read quoted text with SCAN_STRING.
  ! in_escape             Read the byte after a backslash with SCAN_STRING.
  ! in_unicode            Read four hex digits with SCAN_UNICODE.
  ! expect_low_backslash  Expect a backslash to start the low-surrogate escape.
  ! expect_low_u          Expect "u" after the low-surrogate backslash.
  ! in_number             Scan number text with SCAN_NUMBER.
  ! in_literal            Match null, true, or false and check for a delimiter.
  !
  ! Within in_number, number_state tracks the syntax of the number.
  !
  ! A string token consumes its closing quote. A number or literal can
  ! emit a token with CONSUMED false so the parser can scan the delimiter
  ! again. If REQUIRE_DELIMITER is false, emit a matched literal immediately
  ! and let a complete number end at any byte that cannot extend it. This
  ! applies at the root in stop-after-document mode.
  ! SCAN_EOF handles a pending token at end of input. On error,
  ! MESSAGE and ERROR_AT describe the failure and CONSUMED is false.

  subroutine scan_byte(this, byte, position, token, consumed, require_delimiter)

    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer, intent(out) :: token
    logical, intent(out) :: consumed
    logical, intent(in) :: require_delimiter

    token = no_token
    consumed = .true.

    select case (this%state)
    case (between_tokens, after_slash, line_comment, block_comment, block_star)
      call this%scan_whitespace(byte, position, consumed)
      if (.not. consumed .and. .not. allocated(this%message)) then
        call this%start_token(byte, position, token)
        consumed = .true.
      end if

    case (in_string, in_escape)
      call this%scan_string(byte, position, token)

    case (in_unicode, expect_low_backslash, expect_low_u)
      call this%scan_unicode(byte, position)

    case (in_number)
      if (this%is_delimiter(byte)) then
        consumed = .false.
        call this%finish_number(position, token)
      else if (.not. require_delimiter) then
        call this%scan_number(byte, position, token)
        consumed = token == no_token
      else
        call this%scan_number(byte, position)
      end if

    case (in_literal)
      if (this%literal_matched == this%literal_length) then
        consumed = .false.
        if (this%is_delimiter(byte)) then
          token = this%literal_token
          this%state = between_tokens
        else
          this%message = 'Expected a delimiter after the JSON literal'
          this%error_at = position
        end if
      else if (byte == this%literal(this%literal_matched+1:this%literal_matched+1)) then
        this%literal_matched = this%literal_matched + 1
        if (.not. require_delimiter .and. this%literal_matched == this%literal_length) then
          token = this%literal_token
          this%state = between_tokens
        end if
      else
        this%message = 'Invalid JSON literal. Expected "' // trim(this%literal) // '"'
        this%error_at = this%token_start
      end if
    end select

    if (allocated(this%message)) consumed = .false.

  end subroutine scan_byte


  subroutine start_token(this, byte, position, token)

    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer, intent(out) :: token

    this%token_start = position
    this%token_after_newline = this%newline_pending
    this%newline_pending = .false.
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
      this%state = in_string
      this%length = 0
      this%utf8_remaining = 0
      this%high_surrogate = 0
      if (.not. allocated(this%text)) call this%grow_text(position)
    case ('n', 't', 'f')
      this%state = in_literal
      select case (byte)
      case ('n')
        this%literal = 'null'
        this%literal_length = 4
        this%literal_token = null_token
      case ('t')
        this%literal = 'true'
        this%literal_length = 4
        this%literal_token = true_token
      case ('f')
        this%literal = 'false'
        this%literal_length = 5
        this%literal_token = false_token
      end select
      this%literal_matched = 1
    case ('-', '0':'9', '.')
      this%state = in_number
      this%number_state = number_start
      this%length = 0
      call this%scan_number(byte, position)
    case default
      this%message = 'Unexpected byte in JSON input'
      this%error_at = position
    end select

  end subroutine start_token

  ! Scan one byte of a quoted string, decoding ordinary escapes into the
  ! token buffer. Validate literal UTF-8 bytes and start a Unicode escape
  ! when a backslash is followed by "u". Emit a token at the closing quote.
  ! SCAN_BYTE calls this in state in_string or in_escape. In the latter state,
  ! the current byte follows a backslash.

  subroutine scan_string(this, byte, position, token)

    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer, intent(out) :: token

    character :: decoded

    token = no_token
    if (this%state == in_string) then
      if (this%validate_utf8 .and. (this%utf8_remaining > 0 .or. iachar(byte) >= 128)) then
        call this%scan_utf8(byte, position)
        return
      end if
      select case (byte)
      case ('"')
        token = string_token
        this%state = between_tokens
      case (backslash)
        this%state = in_escape
      case default
        if (iachar(byte) < 32) then
          this%message = 'Unescaped control byte in JSON string'
          this%error_at = position
        else
          call this%append_byte(byte, position)
        end if
      end select
    else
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
        this%unicode_unit = 0
        this%unicode_digits = 0
        this%state = in_unicode
        return
      case default
        this%message = 'Invalid escape in JSON string'
      end select

      if (.not. allocated(this%message)) then
        call this%append_byte(decoded, position)
        this%state = in_string
      else
        this%error_at = position
      end if
    end if

  end subroutine scan_string

  ! Accumulate four hex digits per Unicode escape. A high surrogate
  ! requires a second escape with a low surrogate before emitting UTF-8.
  ! Keep the digits and any pending surrogate across input buffers.

  subroutine scan_unicode(this, byte, position)

    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position

    integer :: digit, codepoint

    select case (this%state)
    case (expect_low_backslash)
      if (byte == backslash) then
        this%state = expect_low_u
      else
        this%message = 'Expected a low surrogate after a high surrogate'
        this%error_at = position
      end if
      return
    case (expect_low_u)
      if (byte == 'u') then
        this%unicode_unit = 0
        this%unicode_digits = 0
        this%state = in_unicode
      else
        this%message = 'Expected a low surrogate after a high surrogate'
        this%error_at = position
      end if
      return
    end select

    select case (byte)
    case ('0':'9')
      digit = iachar(byte) - iachar('0')
    case ('A':'F')
      digit = iachar(byte) - iachar('A') + 10
    case ('a':'f')
      digit = iachar(byte) - iachar('a') + 10
    case default
      this%message = 'Expected a hexadecimal digit in a Unicode escape'
      this%error_at = position
      return
    end select
    this%unicode_unit = 16*this%unicode_unit + digit
    this%unicode_digits = this%unicode_digits + 1
    if (this%unicode_digits < 4) return

    codepoint = this%unicode_unit
    if (this%high_surrogate /= 0) then
      if (codepoint < low_surrogate_first .or. codepoint > low_surrogate_last) then
        this%message = 'Expected a low surrogate after a high surrogate'
        this%error_at = position
        return
      end if
      codepoint = 65536 + 1024*(this%high_surrogate - high_surrogate_first) + (codepoint - low_surrogate_first)
      this%high_surrogate = 0
    else if (codepoint >= high_surrogate_first .and. codepoint < low_surrogate_first) then
      this%high_surrogate = codepoint
      this%state = expect_low_backslash
      return
    else if (codepoint >= low_surrogate_first .and. codepoint <= low_surrogate_last) then
      this%message = 'Unexpected low surrogate in a Unicode escape'
      this%error_at = position
      return
    end if

    call this%append_utf8(codepoint, position)
    this%state = in_string

  end subroutine scan_unicode

  ! Validate and append one literal UTF-8 byte. Restricted first continuation
  ! ranges reject overlong encodings, surrogates, and values above U+10FFFF.

  subroutine scan_utf8(this, byte, position)

    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position

    integer :: code

    code = iachar(byte)
    if (this%utf8_remaining > 0) then
      if (code < this%utf8_min .or. code > this%utf8_max) then
        this%message = 'Invalid UTF-8 continuation byte in JSON string'
        this%error_at = position
        return
      end if
      this%utf8_remaining = this%utf8_remaining - 1
      this%utf8_min = 128
      this%utf8_max = 191
    else
      select case (code)
      case (194:223)
        this%utf8_remaining = 1
      case (224:239)
        this%utf8_remaining = 2
        if (code == 224) this%utf8_min = 160
        if (code == 237) this%utf8_max = 159
      case (240:244)
        this%utf8_remaining = 3
        if (code == 240) this%utf8_min = 144
        if (code == 244) this%utf8_max = 143
      case default
        this%message = 'Invalid UTF-8 leading byte in JSON string'
        this%error_at = position
        return
      end select
    end if
    call this%append_byte(byte, position)

  end subroutine scan_utf8

  ! Encode a Unicode scalar value as UTF-8 and append it to the token buffer.

  subroutine append_utf8(this, codepoint, position)

    class(scanner), intent(inout) :: this
    integer, intent(in) :: codepoint
    type(source_position), intent(in) :: position

    character(4) :: bytes
    integer :: length, lead, remaining, i

    select case (codepoint)
    case (:127)
      length = 1
      lead = 0
    case (128:2047)
      length = 2
      lead = 192
    case (2048:65535)
      length = 3
      lead = 224
    case default
      length = 4
      lead = 240
    end select
    remaining = codepoint
    do i = length, 2, -1
      bytes(i:i) = char(128 + mod(remaining, 64))
      remaining = remaining / 64
    end do
    bytes(1:1) = char(lead + remaining)
    do i = 1, length
      call this%append_byte(bytes(i:i), position)
      if (allocated(this%message)) return
    end do

  end subroutine append_utf8

  ! Scan one byte of a number. START_TOKEN passes the first byte with state
  ! set to in_number and number_state set to number_start. A valid byte advances
  ! the number state and is appended to the token buffer. FINISH_NUMBER checks
  ! whether the token can end at a delimiter or at end of input.
  ! If TOKEN is present, also try to finish when the byte cannot extend the
  ! number. SCAN_BYTE uses this form when a root value needs no delimiter.

  subroutine scan_number(this, byte, position, token)

    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    integer, intent(out), optional :: token

    integer :: next_state
    logical :: digit

    if (present(token)) token = no_token
    next_state = 0
    digit = iachar(byte) >= iachar('0') .and. iachar(byte) <= iachar('9')
    select case (this%number_state)
    case (number_start, number_minus)
      if (byte == '-' .and. this%number_state == number_start) then
        next_state = number_minus
      else if (byte == '0') then
        next_state = number_zero
      else if (digit) then
        next_state = number_whole
      else if (byte == '.' .and. this%allow_leading_point) then
        next_state = number_dot
      end if
    case (number_zero, number_whole)
      if (digit .and. this%number_state == number_whole) then
        next_state = number_whole
      else if (byte == '.') then
        next_state = number_dot
      else if (byte == 'e' .or. byte == 'E') then
        next_state = number_e
      end if
    case (number_dot, number_fraction)
      if (digit) then
        next_state = number_fraction
      else if (this%number_state == number_fraction .and. (byte == 'e' .or. byte == 'E')) then
        next_state = number_e
      end if
    case (number_e, number_esign, number_exponent)
      if (digit) then
        next_state = number_exponent
      else if (this%number_state == number_e .and. (byte == '+' .or. byte == '-')) then
        next_state = number_esign
      end if
    end select

    if (next_state /= 0) then
      this%number_state = next_state
      call this%append_byte(byte, position)
    else if (present(token)) then
      call this%finish_number(position, token)
    else
      this%message = 'Invalid JSON number'
      this%error_at = position
    end if

  end subroutine scan_number


  subroutine finish_number(this, position, token)

    class(scanner), intent(inout) :: this
    type(source_position), intent(in) :: position
    integer, intent(out) :: token

    token = no_token
    select case (this%number_state)
    case (number_zero, number_whole, number_fraction, number_exponent)
      token = number_token
      this%state = between_tokens
    case default
      this%message = 'Incomplete JSON number. Expected a digit'
      this%error_at = position
    end select

  end subroutine finish_number

  ! Finish scanning when COMPLETE_PARSE signals end of input. Emit a pending
  ! number or literal if it is complete, and let EOF terminate a line comment.
  ! Report unfinished strings, block comments, and other tokens at EOF.

  subroutine scan_eof(this, position, token)

    class(scanner), intent(inout) :: this
    type(source_position), intent(in) :: position
    integer, intent(out) :: token

    token = no_token
    this%error_at = position
    select case (this%state)
    case (between_tokens, line_comment)
      this%state = between_tokens
    case (after_slash)
      this%message = 'Expected "/" or "*" before end of input'
    case (block_comment, block_star)
      this%message = 'Missing "*/" at end of input'
    case (in_string)
      if (this%utf8_remaining > 0) then
        this%message = 'Truncated UTF-8 sequence'
      else
        this%message = 'Missing closing quote'
      end if
    case (in_escape)
      this%message = 'Incomplete string escape'
    case (in_unicode)
      this%message = 'Incomplete Unicode escape'
    case (expect_low_backslash, expect_low_u)
      this%message = 'Missing low surrogate'
    case (in_literal)
      if (this%literal_matched == this%literal_length) then
        token = this%literal_token
        this%state = between_tokens
      else
        this%message = 'Incomplete literal. Expected "' // trim(this%literal) // '"'
      end if
    case (in_number)
      call this%finish_number(position, token)
      if (token == no_token) this%message = 'Expected a digit before end of input'
    end select

  end subroutine scan_eof

  pure logical function is_delimiter(this, byte)
    class(scanner), intent(in) :: this
    character, intent(in) :: byte
    select case (byte)
    case (' ', tab, lf, cr, '{', '}', '[', ']', ',', ':')
      is_delimiter = .true.
    case ('/')
      is_delimiter = this%allow_comments
    case ('!')
      is_delimiter = this%allow_bang_comments
    case default
      is_delimiter = .false.
    end select
  end function

  ! Recognize individual CR and LF bytes. REMEMBER_BYTE uses previous_cr
  ! to count CR followed by LF as one line ending, even across input buffers.

  pure logical function is_newline(byte)
    character, intent(in) :: byte
    is_newline = (byte == lf .or. byte == cr)
  end function

  ! Append one byte to the current token's text. The caller supplies a decoded
  ! byte for a string or the original input byte for a number. If the buffer
  ! needs to grow, GROW_TEXT reports any error at the supplied source position.

  subroutine append_byte(this, byte, position)
    class(scanner), intent(inout) :: this
    character, intent(in) :: byte
    type(source_position), intent(in) :: position
    if (.not. allocated(this%text)) then
      call this%grow_text(position)
    else if (this%length == len(this%text)) then
      call this%grow_text(position)
    end if
    if (allocated(this%message)) return
    this%length = this%length + 1
    this%text(this%length:this%length) = byte
  end subroutine


  subroutine grow_text(this, position)

    class(scanner), intent(inout) :: this
    type(source_position), intent(in) :: position

    character(:), allocatable :: text
    integer :: capacity, ios

    if (this%length == token_limit) then
      this%message = 'JSON token exceeds the token size limit'
      this%error_at = position
      this%error_kind = parser_error
      return
    end if

    capacity = max(128, 2*this%length)
    allocate(character(min(token_limit, capacity)) :: text, stat=ios)
    if (ios /= 0) then
      this%message = 'Unable to allocate JSON token storage'
      this%error_at = position
      this%error_kind = parser_error
      return
    end if
    if (this%length > 0) text(:this%length) = this%text(:this%length)
    call move_alloc(text, this%text)

  end subroutine grow_text

end module fyajl_parser_type
