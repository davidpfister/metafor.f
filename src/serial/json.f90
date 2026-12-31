! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_serial_json JSON
!! JSON serialization of any reflected derived type.
!!
!! @ref metafor_json::to_json "to_json" writes an object as a JSON object,
!! one member per component in component order; @ref metafor_json::from_json
!! "from_json" sets the components a JSON object names. The module knows
!! nothing about the types it handles: it uses only the runtime API of
!! @ref group_runtime (`fields`, `get`, `set`, `create`).
!!
!! Features:
!! - components of type integer (any kind), real (`real32`, `real64`),
!!   logical and character, as scalars or rank-1 arrays, fixed-size or
!!   allocatable;
!! - components of a reflected derived type, scalars or rank-1 arrays,
!!   written as nested objects; when such a component is not allocated, the
!!   reader makes it with `create` and fills it; an allocatable array of them
!!   is resized to the number of elements in the text;
!! - an unallocated component is written as `null`, and a component the text
!!   leaves out or gives as `null` is left as it is;
!! - reals are written with the fewest digits that read back to the same
!!   value (`59.99`, not `59.990000000000002`).
!!
!! @par Design decisions
!! The text is read in two passes: the first checks that it is well-formed
!! JSON, so that a syntax error leaves the object as it was; the second sets
!! the components as it meets them, without building a tree. The kind of a
!! number is found by trial, since `set` refuses a value of another kind.
!!
!! @par Limitations
!! Pointer, polymorphic and procedure components are skipped, and so are
!! arrays of rank 2 or more. A fixed-size array of a derived type must have
!! as many elements in the text as in the type. A new object is made with
!! `create` and no arguments.
!!
!! @section json_examples Examples
!!
!! 1. Write an object and read it back:
!! @code{.f90}
!!    use metafor_json, only: to_json, from_json
!!    type(library), target :: lib, copy
!!    character(:), allocatable :: text, msg
!!    integer :: stat
!!
!!    text = to_json(lib)
!!    call from_json(text, copy, stat, msg)
!!    if (stat /= 0) print '(a)', msg
!!    ...
!! @endcode
!!
!! 2. Set some components from a text:
!! @code{.f90}
!!    call from_json('{"name": "Annex", "books": [{"year": 2001}, {}]}', lib, stat, msg)
!!    ! lib%name = 'Annex', lib%books(1)%year = 2001; the rest is unchanged
!!    ...
!! @endcode
module metafor_json
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    use metafor, only: field_info, value_ref, fields, get, set, create, is_registered, type_name, &
            META_OK, META_NOT_DEFINED, META_TYPE_MISMATCH, &
            FIELD_ALLOCATABLE, FIELD_POINTER, FIELD_POLYMORPHIC, FIELD_PROCEDURE, FIELD_SETTABLE
    implicit none
    private
    public :: to_json, from_json

    !> @name Status codes
    !! The values of `stat` returned by @ref metafor_json::from_json "from_json".
    !! @{
    integer, parameter, public :: JSON_OK = 0           !< Success.
    integer, parameter, public :: JSON_SYNTAX = 1       !< The text is not well-formed JSON.
    integer, parameter, public :: JSON_MISMATCH = 2     !< A value does not fit its component.
    integer, parameter, public :: JSON_UNSUPPORTED = 3  !< The object or a component cannot be read.
    !> @}

    !> @cond
    character(*), parameter :: NL = new_line('a')
    integer, parameter :: SKIPPED = FIELD_POINTER + FIELD_POLYMORPHIC + FIELD_PROCEDURE

    type :: string
        character(:), allocatable :: s
    end type
    !> @endcond

contains

    !> Returns the JSON text of an object.
    !!
    !! @param[in] obj
    !!   An object of a reflected type.
    !! @return The text, indented by two spaces and ending with a newline;
    !!   `''` when the type of `obj` is not reflected.
    !!
    !! @ingroup group_serial_json
    function to_json(obj) result(text)
        class(*), intent(in), target :: obj
        character(:), allocatable    :: text

        text = ''
        if (.not. is_registered(obj)) return
        call write_object(obj, 0, text)
        text = text // NL
    end function

    !> Sets the components of an object from a JSON object.
    !!
    !! @param[in] text
    !!   The JSON text: one object.
    !! @param[inout] obj
    !!   An object of a reflected type; the components the text does not name
    !!   keep their values.
    !! @param[out] stat
    !!   `JSON_OK`, or the code of the first error.
    !! @param[out] msg
    !!   Why it failed, `''` on success (optional).
    !!
    !! @ingroup group_serial_json
    subroutine from_json(text, obj, stat, msg)
        character(*), intent(in)                         :: text
        class(*), intent(inout), target                  :: obj
        integer, intent(out)                             :: stat
        character(:), allocatable, intent(out), optional :: msg
        !private
        character(:), allocatable :: m
        integer :: p, start

        m = ''
        p = 1
        call skip_ws(text, p)
        start = p
        call skip_value(text, p, m)
        if (len(m) == 0) then
            call skip_ws(text, p)
            if (p <= len(text)) m = 'text after the value at ' // where(text, p)
        end if
        if (len(m) == 0 .and. .not. at(text, start, '{')) m = 'not a JSON object'
        if (len(m) > 0) then
            stat = JSON_SYNTAX
        else
            p = start
            call read_object(text, p, obj, stat, m)
        end if
        if (present(msg)) msg = m
    end subroutine

    ! ---- writing --------------------------------------------------------------

    recursive subroutine write_object(obj, ind, out)
        class(*), intent(in), target             :: obj
        integer, intent(in)                      :: ind
        character(:), allocatable, intent(inout) :: out
        !private
        type(field_info), allocatable :: f(:)
        type(value_ref) :: v
        integer :: i, k, st, n
        logical :: fixed, inline

        f = fields(obj)
        out = out // '{'
        n = 0
        do i = 1, size(f)
            if (iand(f(i)%flags, SKIPPED) /= 0 .or. f(i)%rank > 1) cycle
            v = get(obj, i, st)
            if (st /= META_OK .and. st /= META_NOT_DEFINED) cycle
            if (n > 0) out = out // ','
            n = n + 1
            out = out // NL // repeat(' ', ind + 2) // quoted(f(i)%name) // ': '
            if (st == META_NOT_DEFINED) then
                out = out // 'null'
                cycle
            end if
            ! A fixed-length character is written without its trailing blanks.
            fixed = iand(f(i)%flags, FIELD_ALLOCATABLE) == 0
            if (v%rank == 0) then
                call write_value(v%scalar, fixed, ind + 2, out)
            else
                ! An array of scalars on one line; of objects, one per line.
                inline = .true.
                if (size(v%r1) > 0) inline = .not. is_object(v%at(1))
                out = out // '['
                do k = 1, size(v%r1)
                    if (k > 1) out = out // ','
                    if (inline) then
                        if (k > 1) out = out // ' '
                    else
                        out = out // NL // repeat(' ', ind + 4)
                    end if
                    call write_value(v%at(k), fixed, ind + 4, out)
                end do
                if (.not. inline .and. size(v%r1) > 0) out = out // NL // repeat(' ', ind + 2)
                out = out // ']'
            end if
        end do
        if (n > 0) out = out // NL // repeat(' ', ind)
        out = out // '}'
    end subroutine

    recursive subroutine write_value(x, fixed, ind, out)
        class(*), intent(in), target             :: x
        logical, intent(in)                      :: fixed
        integer, intent(in)                      :: ind
        character(:), allocatable, intent(inout) :: out

        select type (x)
        type is (integer(int8))
            out = out // int_text(int(x, int64))
        type is (integer(int16))
            out = out // int_text(int(x, int64))
        type is (integer(int32))
            out = out // int_text(int(x, int64))
        type is (integer(int64))
            out = out // int_text(x)
        type is (real(real32))
            out = out // real_text(real(x, real64), .true.)
        type is (real(real64))
            out = out // real_text(x, .false.)
        type is (logical)
            out = out // trim(merge('true ', 'false', x))
        type is (character(*))
            if (fixed) then
                out = out // quoted(trim(x))
            else
                out = out // quoted(x)
            end if
        class default
            if (is_registered(x)) then
                call write_object(x, ind, out)
            else
                out = out // 'null'
            end if
        end select
    end subroutine

    function quoted(s) result(q)
        character(*), intent(in)  :: s
        character(:), allocatable :: q
        !private
        character(6) :: u
        integer :: i, c

        q = '"'
        do i = 1, len(s)
            c = iachar(s(i:i))
            select case (c)
            case (34); q = q // '\"'
            case (92); q = q // '\\'
            case (10); q = q // '\n'
            case (13); q = q // '\r'
            case (9); q = q // '\t'
            case (0:8, 11:12, 14:31)
                write(u, '("\u",z4.4)') c
                q = q // u
            case default; q = q // s(i:i)
            end select
        end do
        q = q // '"'
    end function

    ! ---- reading into an object ----------------------------------------------

    !> Sets the components of obj from the object at text(p:) (p on its '{');
    !! p moves past it. The text is well-formed (from_json checked it).
    recursive subroutine read_object(text, p, obj, stat, msg)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        class(*), intent(inout), target          :: obj
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        type(field_info), allocatable :: f(:)
        character(:), allocatable :: key, m
        integer :: i

        stat = JSON_OK
        m = ''
        if (.not. is_registered(obj)) then
            stat = JSON_UNSUPPORTED
            msg = 'type not reflected'
            return
        end if
        f = fields(obj)
        p = p + 1
        call skip_ws(text, p)
        if (at(text, p, '}')) then
            p = p + 1
            return
        end if
        do
            call skip_ws(text, p)
            key = parse_string(text, p, m)
            call skip_ws(text, p)
            p = p + 1                                      ! past ':'
            call skip_ws(text, p)
            i = find_field(f, key)
            if (i > 0) then
                if (iand(f(i)%flags, SKIPPED) /= 0 .or. iand(f(i)%flags, FIELD_SETTABLE) == 0 &
                        .or. f(i)%rank > 1 .or. starts(text, p, 'null')) i = 0
            end if
            if (i == 0) then
                call skip_value(text, p, m)
            else
                call read_member(text, p, obj, f(i), stat, msg)
                if (stat /= JSON_OK) then
                    msg = type_name(obj) // '%' // f(i)%name // ': ' // msg
                    return
                end if
            end if
            call skip_ws(text, p)
            p = p + 1                                      ! past ',' or '}'
            if (text(p - 1:p - 1) == '}') exit
        end do
    end subroutine

    !> Sets component f of obj from the value at text(p:); p moves past it.
    recursive subroutine read_member(text, p, obj, f, stat, msg)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        class(*), intent(inout), target          :: obj
        type(field_info), intent(in)             :: f
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        type(string), allocatable :: items(:)
        class(*), allocatable :: tmp, proto, arr(:)
        type(value_ref) :: v
        character(:), allocatable :: m
        integer :: st, n, j, have, q

        stat = JSON_OK
        m = ''
        if (f%rank == 0) then
            if (is_intrinsic(f)) then
                if (at(text, p, '{') .or. at(text, p, '[')) then
                    call skip_value(text, p, m)
                    call fail('expected a value')
                    return
                end if
                call set_scalar(obj, f, scalar_token(text, p), stat, msg)
                return
            end if
            ! A derived type: read into a copy of the current value, or into a
            ! new object when the component is not allocated, then set it.
            if (.not. at(text, p, '{')) then
                call skip_value(text, p, m)
                call fail('expected an object')
                return
            end if
            v = get(obj, f%name, st)
            if (st == META_OK) then
                allocate(tmp, source=v%scalar)
            else
                call create(qualified(f), tmp, stat=st)
                if (st /= META_OK) then
                    call skip_value(text, p, m)
                    call fail('cannot create a ' // f%type_name, JSON_UNSUPPORTED)
                    return
                end if
            end if
            call read_object(text, p, tmp, stat, msg)
            if (stat /= JSON_OK) return
            call set(obj, f%name, tmp, st)
            if (st /= META_OK) call fail('value of another type, kind or shape')
            return
        end if

        if (.not. at(text, p, '[')) then
            call skip_value(text, p, m)
            call fail('expected an array')
            return
        end if
        if (is_intrinsic(f)) then
            allocate(items(0))
            p = p + 1
            call skip_ws(text, p)
            if (at(text, p, ']')) then
                p = p + 1
            else
                do
                    call skip_ws(text, p)
                    if (at(text, p, '{') .or. at(text, p, '[')) then
                        call skip_value(text, p, m)
                        call fail('expected a value')
                        return
                    end if
                    call push(items, scalar_token(text, p))
                    call skip_ws(text, p)
                    p = p + 1                              ! past ',' or ']'
                    if (text(p - 1:p - 1) == ']') exit
                end do
            end if
            call set_array(obj, f, items, stat, msg)
            return
        end if

        ! An array of a derived type: as for a scalar, through a copy of the
        ! current elements when they are as many as the text gives; else, for
        ! an allocatable array, through n new objects.
        q = p
        n = count_items(text, q)
        v = get(obj, f%name, st)
        have = 0
        if (st == META_OK) then
            have = size(v%r1)
            if (have == n) allocate(arr, source=v%r1)
        end if
        if (.not. allocated(arr)) then
            if (iand(f%flags, FIELD_ALLOCATABLE) == 0) then
                p = q
                call fail('expected ' // int_text(int(have, int64)) // ' elements, got ' // int_text(int(n, int64)))
                return
            end if
            call create(qualified(f), proto, stat=st)
            if (st /= META_OK) then
                p = q
                call fail('cannot create a ' // f%type_name, JSON_UNSUPPORTED)
                return
            end if
            allocate(arr(n), source=proto)
        end if
        p = p + 1
        do j = 1, n
            call skip_ws(text, p)
            if (.not. at(text, p, '{')) then
                p = q
                call fail('expected an object')
                return
            end if
            call read_object(text, p, arr(j), stat, msg)
            if (stat /= JSON_OK) return
            call skip_ws(text, p)
            p = p + 1                                      ! past ',' or ']'
        end do
        if (n == 0) p = q
        call set(obj, f%name, arr, st)
        if (st /= META_OK) call fail('value of another type, kind or shape')
    contains
        subroutine fail(why, code)
            character(*), intent(in)      :: why
            integer, intent(in), optional :: code

            stat = JSON_MISMATCH
            if (present(code)) stat = code
            msg = why
        end subroutine
    end subroutine

    !> The text of the scalar at text(p:): a string unescaped, or a number or
    !! a literal as written; p moves past it.
    function scalar_token(text, p) result(s)
        character(*), intent(in)  :: text
        integer, intent(inout)    :: p
        character(:), allocatable :: s
        !private
        character(:), allocatable :: m
        integer :: q

        m = ''
        if (at(text, p, '"')) then
            s = parse_string(text, p, m)
            return
        end if
        q = p
        do while (p <= len(text))
            if (index(',]} ' // achar(9) // achar(10) // achar(13), text(p:p)) > 0) exit
            p = p + 1
        end do
        s = text(q:p - 1)
    end function

    !> The number of elements of the array at text(p:) (p on its '['); p
    !! moves past it.
    integer function count_items(text, p) result(n)
        character(*), intent(in) :: text
        integer, intent(inout)   :: p
        !private
        character(:), allocatable :: m

        m = ''
        n = 0
        p = p + 1
        call skip_ws(text, p)
        if (at(text, p, ']')) then
            p = p + 1
            return
        end if
        do
            call skip_value(text, p, m)
            n = n + 1
            call skip_ws(text, p)
            p = p + 1                                      ! past ',' or ']'
            if (text(p - 1:p - 1) == ']') exit
        end do
    end function

    ! ---- syntax ---------------------------------------------------------------

    !> Checks and skips the value at text(p:); m: '' or the error.
    recursive subroutine skip_value(text, p, m)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        character(:), allocatable, intent(inout) :: m
        !private
        character(:), allocatable :: key

        call skip_ws(text, p)
        if (p > len(text)) then
            m = 'unexpected end of text'
            return
        end if
        select case (text(p:p))
        case ('{')
            p = p + 1
            call skip_ws(text, p)
            if (at(text, p, '}')) then
                p = p + 1
                return
            end if
            do
                call skip_ws(text, p)
                if (.not. at(text, p, '"')) then
                    m = 'expected a member name at ' // where(text, p)
                    return
                end if
                key = parse_string(text, p, m)
                if (len(m) > 0) return
                call skip_ws(text, p)
                if (.not. at(text, p, ':')) then
                    m = 'expected ":" at ' // where(text, p)
                    return
                end if
                p = p + 1
                call skip_value(text, p, m)
                if (len(m) > 0) return
                call skip_ws(text, p)
                if (at(text, p, ',')) then
                    p = p + 1
                else if (at(text, p, '}')) then
                    p = p + 1
                    return
                else
                    m = 'expected "," or "}" at ' // where(text, p)
                    return
                end if
            end do
        case ('[')
            p = p + 1
            call skip_ws(text, p)
            if (at(text, p, ']')) then
                p = p + 1
                return
            end if
            do
                call skip_value(text, p, m)
                if (len(m) > 0) return
                call skip_ws(text, p)
                if (at(text, p, ',')) then
                    p = p + 1
                else if (at(text, p, ']')) then
                    p = p + 1
                    return
                else
                    m = 'expected "," or "]" at ' // where(text, p)
                    return
                end if
            end do
        case ('"')
            key = parse_string(text, p, m)
        case ('t', 'f', 'n')
            if (starts(text, p, 'true')) then
                p = p + 4
            else if (starts(text, p, 'false')) then
                p = p + 5
            else if (starts(text, p, 'null')) then
                p = p + 4
            else
                m = 'unexpected word at ' // where(text, p)
            end if
        case ('-', '0':'9')
            do while (p <= len(text))
                if (index('+-0123456789.eE', text(p:p)) == 0) exit
                p = p + 1
            end do
        case default
            m = 'unexpected "' // text(p:p) // '" at ' // where(text, p)
        end select
    end subroutine

    !> The string starting at the quote text(p:p), unescaped; p moves past it.
    function parse_string(text, p, m) result(s)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        character(:), allocatable, intent(inout) :: m
        character(:), allocatable                :: s
        !private
        integer :: code, ios

        s = ''
        p = p + 1
        do while (p <= len(text))
            select case (text(p:p))
            case ('"')
                p = p + 1
                return
            case ('\')
                if (p + 1 > len(text)) exit
                p = p + 1
                select case (text(p:p))
                case ('"', '\', '/'); s = s // text(p:p)
                case ('n'); s = s // achar(10)
                case ('r'); s = s // achar(13)
                case ('t'); s = s // achar(9)
                case ('b'); s = s // achar(8)
                case ('f'); s = s // achar(12)
                case ('u')
                    if (p + 4 > len(text)) exit
                    read(text(p + 1:p + 4), '(z4)', iostat=ios) code
                    if (ios /= 0) then
                        m = 'bad \u escape at ' // where(text, p)
                        return
                    end if
                    s = s // utf8(code)
                    p = p + 4
                case default
                    m = 'bad escape at ' // where(text, p)
                    return
                end select
                p = p + 1
            case default
                s = s // text(p:p)
                p = p + 1
            end select
        end do
        m = 'unterminated string'
    end function

    !> The UTF-8 bytes of a code point of the basic multilingual plane.
    function utf8(code) result(s)
        integer, intent(in)       :: code
        character(:), allocatable :: s

        if (code < 128) then
            s = achar(code)
        else if (code < 2048) then
            s = achar(192 + code / 64) // achar(128 + mod(code, 64))
        else
            s = achar(224 + code / 4096) // achar(128 + mod(code / 64, 64)) // achar(128 + mod(code, 64))
        end if
    end function

    subroutine skip_ws(text, p)
        character(*), intent(in) :: text
        integer, intent(inout)   :: p

        do while (p <= len(text))
            if (index(' ' // achar(9) // achar(10) // achar(13), text(p:p)) == 0) exit
            p = p + 1
        end do
    end subroutine

    logical function at(text, p, c)
        character(*), intent(in) :: text, c
        integer, intent(in)      :: p

        at = .false.
        if (p >= 1 .and. p <= len(text)) at = text(p:p) == c
    end function

    logical function starts(text, p, word)
        character(*), intent(in) :: text, word
        integer, intent(in)      :: p

        starts = .false.
        if (p >= 1 .and. p + len(word) - 1 <= len(text)) starts = text(p:p + len(word) - 1) == word
    end function

    !> 'line L, column C' of position p.
    function where(text, p) result(s)
        character(*), intent(in)  :: text
        integer, intent(in)       :: p
        character(:), allocatable :: s
        !private
        character(32) :: buf
        integer :: i, line, col

        line = 1
        col = 1
        do i = 1, min(p, len(text) + 1) - 1
            if (text(i:i) == achar(10)) then
                line = line + 1
                col = 1
            else
                col = col + 1
            end if
        end do
        write(buf, '("line ",i0,", column ",i0)') line, col
        s = trim(buf)
    end function

    ! ---- values and components (the same in each format) ---------------------

    !> Sets the scalar component f of obj from its text.
    subroutine set_scalar(obj, f, text, stat, msg)
        class(*), intent(inout), target          :: obj
        type(field_info), intent(in)             :: f
        character(*), intent(in)                 :: text
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        integer(int64) :: iv
        real(real64) :: rv
        integer :: ios, st

        stat = JSON_OK
        st = META_OK
        select case (f%type_name)
        case ('integer')
            read(text, *, iostat=ios) iv
            if (ios /= 0 .or. len_trim(text) == 0) then
                call fail('not an integer: "' // text // '"')
                return
            end if
            ! The kind is unknown here: set() refuses a value of another kind.
            call set(obj, f%name, int(iv, int32), st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, iv, st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, int(iv, int16), st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, int(iv, int8), st)
        case ('real', 'double precision')
            read(text, *, iostat=ios) rv
            if (ios /= 0 .or. len_trim(text) == 0) then
                call fail('not a number: "' // text // '"')
                return
            end if
            call set(obj, f%name, rv, st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, real(rv, real32), st)
        case ('logical')
            call set(obj, f%name, is_true(text), st)
        case ('character')
            call set(obj, f%name, text, st)
        end select
        if (st /= META_OK) call fail('value of another type, kind or shape')
    contains
        subroutine fail(why)
            character(*), intent(in) :: why

            stat = JSON_MISMATCH
            msg = why
        end subroutine
    end subroutine

    !> Sets the rank-1 component f of obj from the texts of its elements.
    subroutine set_array(obj, f, items, stat, msg)
        class(*), intent(inout), target          :: obj
        type(field_info), intent(in)             :: f
        type(string), intent(in)                 :: items(:)
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        integer(int64), allocatable :: iv(:)
        real(real64), allocatable :: rv(:)
        logical, allocatable :: lv(:)
        character(:), allocatable :: cv(:)
        integer :: n, j, ios, st, w

        stat = JSON_OK
        st = META_OK
        n = size(items)
        select case (f%type_name)
        case ('integer')
            allocate(iv(n))
            do j = 1, n
                read(items(j)%s, *, iostat=ios) iv(j)
                if (ios /= 0 .or. len_trim(items(j)%s) == 0) then
                    call fail('not an integer: "' // items(j)%s // '"')
                    return
                end if
            end do
            call set(obj, f%name, int(iv, int32), st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, iv, st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, int(iv, int16), st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, int(iv, int8), st)
        case ('real', 'double precision')
            allocate(rv(n))
            do j = 1, n
                read(items(j)%s, *, iostat=ios) rv(j)
                if (ios /= 0 .or. len_trim(items(j)%s) == 0) then
                    call fail('not a number: "' // items(j)%s // '"')
                    return
                end if
            end do
            call set(obj, f%name, rv, st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, real(rv, real32), st)
        case ('logical')
            allocate(lv(n))
            do j = 1, n
                lv(j) = is_true(items(j)%s)
            end do
            call set(obj, f%name, lv, st)
        case ('character')
            w = 0
            do j = 1, n
                w = max(w, len(items(j)%s))
            end do
            allocate(character(w) :: cv(n))
            do j = 1, n
                cv(j) = items(j)%s
            end do
            call set(obj, f%name, cv, st)
        end select
        if (st /= META_OK) call fail('value of another type, kind or shape')
    contains
        subroutine fail(why)
            character(*), intent(in) :: why

            stat = JSON_MISMATCH
            msg = why
        end subroutine
    end subroutine

    !> Appends s to items.
    subroutine push(items, s)
        type(string), allocatable, intent(inout) :: items(:)
        character(*), intent(in)                 :: s
        !private
        type(string), allocatable :: tmp(:)
        integer :: k

        allocate(tmp(size(items) + 1))
        do k = 1, size(items)
            call move_alloc(items(k)%s, tmp(k)%s)
        end do
        tmp(size(tmp))%s = s
        call move_alloc(tmp, items)
    end subroutine

    !> The index of the component named name (in any case), 0 if none.
    integer function find_field(f, name) result(i)
        type(field_info), intent(in) :: f(:)
        character(*), intent(in)     :: name

        do i = 1, size(f)
            if (lower(f(i)%name) == lower(name)) return
        end do
        i = 0
    end function

    !> Whether component f has an intrinsic type the format reads.
    logical function is_intrinsic(f)
        type(field_info), intent(in) :: f

        select case (f%type_name)
        case ('integer', 'real', 'double precision', 'logical', 'character')
            is_intrinsic = .true.
        case default
            is_intrinsic = .false.
        end select
    end function

    !> Whether x is an object of a reflected derived type.
    logical function is_object(x)
        class(*), intent(in) :: x

        select type (x)
        type is (integer(int8))
            is_object = .false.
        type is (integer(int16))
            is_object = .false.
        type is (integer(int32))
            is_object = .false.
        type is (integer(int64))
            is_object = .false.
        type is (real(real32))
            is_object = .false.
        type is (real(real64))
            is_object = .false.
        type is (logical)
            is_object = .false.
        type is (character(*))
            is_object = .false.
        class default
            is_object = is_registered(x)
        end select
    end function

    !> The type of component f as module::type, for create(); its plain name
    !> when the module is not known.
    function qualified(f) result(name)
        type(field_info), intent(in) :: f
        character(:), allocatable    :: name

        if (f%type_module /= '') then
            name = f%type_module // '::' // f%type_name
        else
            name = f%type_name
        end if
    end function

    logical function is_true(text)
        character(*), intent(in) :: text

        select case (trim(adjustl(text)))
        case ('true', 'True', 'TRUE', '.true.', 'T', 't', '1')
            is_true = .true.
        case default
            is_true = .false.
        end select
    end function

    function lower(s) result(t)
        character(*), intent(in) :: s
        character(len(s))        :: t
        !private
        integer :: i

        t = s
        do i = 1, len(s)
            if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') t(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function

    function int_text(i) result(s)
        integer(int64), intent(in) :: i
        character(:), allocatable  :: s
        !private
        character(24) :: buf

        write(buf, '(i0)') i
        s = trim(buf)
    end function

    !> A real with the fewest significant digits that read back to the same
    !> value (59.99, not 59.990000000000002), without trailing zeros.
    function real_text(x, single) result(s)
        real(real64), intent(in)  :: x
        logical, intent(in)       :: single
        character(:), allocatable :: s
        !private
        character(:), allocatable :: mantissa, expo
        character(40) :: buf
        character(16) :: fmt
        real(real32) :: y32
        real(real64) :: y64
        integer :: e, d, ios

        do d = 1, merge(9, 17, single)
            write(fmt, '("(g0.",i0,")")') d
            if (single) then
                write(buf, fmt) real(x, real32)
                read(buf, *, iostat=ios) y32
                if (ios == 0 .and. y32 == real(x, real32)) exit
            else
                write(buf, fmt) x
                read(buf, *, iostat=ios) y64
                if (ios == 0 .and. y64 == x) exit
            end if
        end do
        s = trim(adjustl(buf))
        e = scan(s, 'eE')
        if (e > 0) then
            mantissa = s(:e - 1)
            expo = s(e:)
        else
            mantissa = s
            expo = ''
        end if
        if (index(mantissa, '.') > 0) then
            do while (mantissa(len(mantissa):) == '0')
                mantissa = mantissa(:len(mantissa) - 1)
            end do
            if (mantissa(len(mantissa):) == '.') mantissa = mantissa // '0'
            if (mantissa(1:1) == '.') mantissa = '0' // mantissa
            if (mantissa(1:2) == '-.') mantissa = '-0' // mantissa(2:)
        end if
        s = mantissa // expo
    end function

end module
