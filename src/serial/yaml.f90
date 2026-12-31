! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_serial_yaml YAML
!! YAML serialization of any reflected derived type.
!!
!! @ref metafor_yaml::to_yaml "to_yaml" writes an object as a YAML block
!! mapping, one key per component in component order; @ref
!! metafor_yaml::from_yaml "from_yaml" sets the components a YAML mapping
!! names. The module uses only the runtime API of @ref group_runtime.
!!
!! Features:
!! - the components @ref group_serial_json reads and writes, with the same
!!   rules: nested mappings for reflected derived types, made with `create`
!!   when not allocated, allocatable arrays resized to the text;
!! - arrays of scalars are written as flow sequences (`[1, 2, 3]`), arrays of
!!   objects as block sequences (`- name: ...`);
!! - strings are written plain when that is safe, double-quoted otherwise;
!! - an unallocated component is written as `null`, and a component the text
!!   leaves out or gives as `null` or `~` is left as it is;
!! - the reader takes block mappings and sequences (also a sequence at the
!!   indentation of its key), plain, single- and double-quoted scalars, flow
!!   sequences of scalars, `{}`, comments and the `---` and `...` markers.
!!
!! @par Design decisions
!! The text is split into lines first, each with its indentation; a `- `
!! that starts an item becomes a line of its own, so that the content of
!! the item is a block like any other. A first pass checks the structure,
!! so that a syntax error leaves the object as it was; a second pass sets
!! the components. Keys are matched to the component names in any case.
!!
!! @par Limitations
!! Those of @ref group_serial_json. The reader takes a subset of YAML 1.2:
!! no block scalars (`|`, `>`), multi-line plain or quoted scalars, flow
!! mappings other than `{}`, nested flow collections, anchors, aliases,
!! tags or several documents. Tabs may not indent.
!!
!! @section yaml_examples Examples
!!
!! 1. Write an object and read it back:
!! @code{.f90}
!!    use metafor_yaml, only: to_yaml, from_yaml
!!    type(library), target :: lib, copy
!!    character(:), allocatable :: text, msg
!!    integer :: stat
!!
!!    text = to_yaml(lib)
!!    call from_yaml(text, copy, stat, msg)
!!    if (stat /= 0) print '(a)', msg
!!    ...
!! @endcode
!!
!! 2. The text of a small object:
!! @code{.unparsed}
!! name: Ada Lovelace
!! born: 1815
!! books:
!!   - title: Notes
!!     ratings: [4.5, 5.0]
!! ...
!! @endcode
module metafor_yaml
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    use metafor, only: field_info, value_ref, fields, get, set, create, is_registered, type_name, &
            META_OK, META_NOT_DEFINED, META_TYPE_MISMATCH, &
            FIELD_ALLOCATABLE, FIELD_POINTER, FIELD_POLYMORPHIC, FIELD_PROCEDURE, FIELD_SETTABLE
    implicit none
    private
    public :: to_yaml, from_yaml

    !> @name Status codes
    !! The values of `stat` returned by @ref metafor_yaml::from_yaml "from_yaml".
    !! @{
    integer, parameter, public :: YAML_OK = 0           !< Success.
    integer, parameter, public :: YAML_SYNTAX = 1       !< The text is not YAML the reader takes.
    integer, parameter, public :: YAML_MISMATCH = 2     !< A value does not fit its component.
    integer, parameter, public :: YAML_UNSUPPORTED = 3  !< The object or a component cannot be read.
    !> @}

    !> @cond
    character(*), parameter :: NL = new_line('a')
    integer, parameter :: SKIPPED = FIELD_POINTER + FIELD_POLYMORPHIC + FIELD_PROCEDURE

    type :: string
        character(:), allocatable :: s
    end type

    ! A line of the text, without its indentation and comment; dash: the
    ! '- ' that starts a sequence item (its content is the next line).
    type :: yaml_line
        integer :: indent = 0, number = 0
        logical :: dash = .false.
        character(:), allocatable :: text
    end type
    !> @endcond

contains

    !> Returns the YAML text of an object.
    !!
    !! @param[in] obj
    !!   An object of a reflected type.
    !! @return A block mapping, indented by two spaces, each line ending with
    !!   a newline (`{}` for an object without components); `''` when the type
    !!   of `obj` is not reflected.
    !!
    !! @ingroup group_serial_yaml
    function to_yaml(obj) result(text)
        class(*), intent(in), target :: obj
        character(:), allocatable    :: text

        text = ''
        if (.not. is_registered(obj)) return
        call write_mapping(obj, 0, text)
        if (len(text) == 0) text = '{}' // NL
    end function

    !> Sets the components of an object from a YAML mapping.
    !!
    !! @param[in] text
    !!   The YAML text: one mapping.
    !! @param[inout] obj
    !!   An object of a reflected type; the components the text does not name
    !!   keep their values.
    !! @param[out] stat
    !!   `YAML_OK`, or the code of the first error.
    !! @param[out] msg
    !!   Why it failed, `''` on success (optional).
    !!
    !! @ingroup group_serial_yaml
    subroutine from_yaml(text, obj, stat, msg)
        character(*), intent(in)                         :: text
        class(*), intent(inout), target                  :: obj
        integer, intent(out)                             :: stat
        character(:), allocatable, intent(out), optional :: msg
        !private
        type(yaml_line), allocatable :: lines(:)
        character(:), allocatable :: m, key, rest
        integer :: n, i

        m = ''
        call split_lines(text, lines, n, m)
        if (len(m) == 0 .and. n == 0) m = 'empty document'
        if (len(m) == 0) then
            i = 1
            call check_block(lines, n, i, m)
            if (len(m) == 0 .and. i <= n) m = 'expected "key: value" at line ' // int_text(int(lines(i)%number, int64))
        end if
        if (len(m) == 0) then
            if (lines(1)%dash) then
                m = 'not a YAML mapping'
            else if (.not. split_key(lines(1)%text, key, rest) .and. lines(1)%text /= '{}') then
                m = 'not a YAML mapping'
            end if
        end if
        if (len(m) > 0) then
            stat = YAML_SYNTAX
        else if (.not. is_registered(obj)) then
            stat = YAML_UNSUPPORTED
            m = 'type not reflected'
        else if (lines(1)%text == '{}') then
            stat = YAML_OK
        else
            i = 1
            call read_mapping(lines, n, i, obj, stat, m)
        end if
        if (present(msg)) msg = m
    end subroutine

    ! ---- writing --------------------------------------------------------------

    !> Appends the components of obj as the lines of a mapping indented by
    !! ind; nothing for an object without components.
    recursive subroutine write_mapping(obj, ind, out)
        class(*), intent(in), target             :: obj
        integer, intent(in)                      :: ind
        character(:), allocatable, intent(inout) :: out
        !private
        type(field_info), allocatable :: f(:)
        type(value_ref) :: v
        character(:), allocatable :: key, child, flow
        integer :: i, k, st
        logical :: fixed

        f = fields(obj)
        do i = 1, size(f)
            if (iand(f(i)%flags, SKIPPED) /= 0 .or. f(i)%rank > 1) cycle
            v = get(obj, i, st)
            if (st /= META_OK .and. st /= META_NOT_DEFINED) cycle
            key = repeat(' ', ind) // f(i)%name // ':'
            if (st == META_NOT_DEFINED) then
                out = out // key // ' null' // NL
                cycle
            end if
            ! A fixed-length character is written without its trailing blanks.
            fixed = iand(f(i)%flags, FIELD_ALLOCATABLE) == 0
            if (v%rank == 0) then
                if (is_object(v%scalar)) then
                    child = ''
                    call write_mapping(v%scalar, ind + 2, child)
                    if (len(child) == 0) then
                        out = out // key // ' {}' // NL
                    else
                        out = out // key // NL // child
                    end if
                else
                    out = out // key // ' ' // scalar_text(v%scalar, fixed) // NL
                end if
            else if (size(v%r1) == 0) then
                out = out // key // ' []' // NL
            else if (is_object(v%at(1))) then
                ! A block sequence: the first line of each item after its '- '.
                out = out // key // NL
                do k = 1, size(v%r1)
                    child = ''
                    if (is_object(v%at(k))) call write_mapping(v%at(k), ind + 4, child)
                    if (len(child) == 0) then
                        out = out // repeat(' ', ind + 2) // '- {}' // NL
                    else
                        out = out // repeat(' ', ind + 2) // '- ' // child(ind + 5:)
                    end if
                end do
            else
                flow = '['
                do k = 1, size(v%r1)
                    if (k > 1) flow = flow // ', '
                    flow = flow // scalar_text(v%at(k), fixed)
                end do
                out = out // key // ' ' // flow // ']' // NL
            end if
        end do
    end subroutine

    !> The YAML text of a scalar; null for a type the format does not write.
    function scalar_text(x, fixed) result(s)
        class(*), intent(in), target :: x
        logical, intent(in)          :: fixed
        character(:), allocatable    :: s

        select type (x)
        type is (integer(int8))
            s = int_text(int(x, int64))
        type is (integer(int16))
            s = int_text(int(x, int64))
        type is (integer(int32))
            s = int_text(int(x, int64))
        type is (integer(int64))
            s = int_text(x)
        type is (real(real32))
            s = real_text(real(x, real64), .true.)
        type is (real(real64))
            s = real_text(x, .false.)
        type is (logical)
            s = trim(merge('true ', 'false', x))
        type is (character(*))
            if (fixed) then
                s = yaml_string(trim(x))
            else
                s = yaml_string(x)
            end if
        class default
            s = 'null'
        end select
    end function

    !> s as a plain scalar when it reads back as the same string, else
    !! double-quoted.
    function yaml_string(s) result(q)
        character(*), intent(in)  :: s
        character(:), allocatable :: q
        !private
        character(6) :: u
        integer :: i, c

        if (is_plain(s)) then
            q = s
            return
        end if
        q = '"'
        do i = 1, len(s)
            c = iachar(s(i:i))
            select case (c)
            case (34); q = q // '\"'
            case (92); q = q // '\\'
            case (10); q = q // '\n'
            case (13); q = q // '\r'
            case (9); q = q // '\t'
            case (0:8, 11:12, 14:31, 127)
                write(u, '("\x",z2.2)') c
                q = q // u(1:4)
            case default; q = q // s(i:i)
            end select
        end do
        q = q // '"'
    end function

    !> Whether s can be written without quotes: letters, digits, spaces and
    !! _ . ( ) / + -, starting with a letter, _ ( or /, not ending with a
    !! space, and not a word YAML reads as a boolean or null.
    logical function is_plain(s)
        character(*), intent(in) :: s
        !private
        integer :: i

        is_plain = .false.
        if (len(s) == 0) return
        if (index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_(/', s(1:1)) == 0) return
        if (s(len(s):len(s)) == ' ') return
        do i = 1, len(s)
            if (index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789 _.()/+-', s(i:i)) == 0) return
        end do
        select case (lower(s))
        case ('true', 'false', 'null', 'yes', 'no', 'on', 'off', 'y', 'n')
            return
        end select
        is_plain = .true.
    end function

    ! ---- lines ----------------------------------------------------------------

    !> Splits text into lines: indentation measured, comments, blank lines
    !! and document markers dropped, the '- ' of each item made a line.
    subroutine split_lines(text, lines, n, m)
        character(*), intent(in)                  :: text
        type(yaml_line), allocatable, intent(out) :: lines(:)
        integer, intent(out)                      :: n
        character(:), allocatable, intent(inout)  :: m
        !private
        character(:), allocatable :: s, c
        integer :: p, e, number, ind, k

        allocate(lines(16))
        n = 0
        p = 1
        number = 0
        do while (p <= len(text))
            e = index(text(p:), NL)
            if (e == 0) then
                s = text(p:)
                p = len(text) + 1
            else
                s = text(p:p + e - 2)
                p = p + e
            end if
            number = number + 1
            if (len(s) > 0) then
                if (s(len(s):len(s)) == achar(13)) s = s(:len(s) - 1)
            end if
            ind = 0
            do while (ind < len(s))
                if (s(ind + 1:ind + 1) /= ' ') exit
                ind = ind + 1
            end do
            if (ind < len(s)) then
                if (s(ind + 1:ind + 1) == achar(9)) then
                    m = 'tab in the indentation at line ' // int_text(int(number, int64))
                    return
                end if
            end if
            c = trim(without_comment(s(ind + 1:)))
            if (len(c) == 0) cycle
            if (ind == 0) then
                if (c == '---' .or. c == '...' .or. c(1:1) == '%') cycle
                if (len(c) > 4) then
                    if (c(1:4) == '--- ') then
                        c = c(5:)
                        ind = 4
                        do while (c(1:1) == ' ')
                            c = c(2:)
                            ind = ind + 1
                        end do
                    end if
                end if
            end if
            ! Each '- ' that starts an item is a line; its content follows.
            do while (c(1:1) == '-')
                if (len(c) > 1) then
                    if (c(2:2) /= ' ') exit
                end if
                call add(ind, .true., '')
                k = 2
                do while (k <= len(c))
                    if (c(k:k) /= ' ') exit
                    k = k + 1
                end do
                ind = ind + k - 1
                c = c(k:)
                if (len(c) == 0) exit
            end do
            if (len(c) > 0) call add(ind, .false., c)
        end do
    contains
        subroutine add(indent, dash, content)
            integer, intent(in)      :: indent
            logical, intent(in)      :: dash
            character(*), intent(in) :: content
            !private
            type(yaml_line), allocatable :: tmp(:)
            integer :: j

            if (n == size(lines)) then
                allocate(tmp(2 * n))
                do j = 1, n
                    tmp(j)%indent = lines(j)%indent
                    tmp(j)%number = lines(j)%number
                    tmp(j)%dash = lines(j)%dash
                    call move_alloc(lines(j)%text, tmp(j)%text)
                end do
                call move_alloc(tmp, lines)
            end if
            n = n + 1
            lines(n)%indent = indent
            lines(n)%number = number
            lines(n)%dash = dash
            lines(n)%text = content
        end subroutine
    end subroutine

    !> s without its comment: from a '#' that starts the text or follows a
    !! space, outside quotes. A quote opens a quoted scalar only where a
    !! scalar can start: at the beginning, or after a space, '[', '{' or ','.
    function without_comment(s) result(t)
        character(*), intent(in)  :: s
        character(:), allocatable :: t
        !private
        integer :: i, quote
        logical :: opens

        quote = 0
        i = 1
        do while (i <= len(s))
            select case (quote)
            case (0)
                opens = i == 1
                if (.not. opens) opens = index(' [{,', s(i - 1:i - 1)) > 0
                if (s(i:i) == '#' .and. (i == 1 .or. opens)) then
                    t = s(:i - 1)
                    return
                end if
                if (opens .and. s(i:i) == '"') quote = 1
                if (opens .and. s(i:i) == "'") quote = 2
            case (1)
                if (s(i:i) == '\') then
                    i = i + 1
                else if (s(i:i) == '"') then
                    quote = 0
                end if
            case (2)
                if (s(i:i) == "'") then
                    quote = 0
                    if (i < len(s)) then
                        if (s(i + 1:i + 1) == "'") then        ! '' stands for '
                            quote = 2
                            i = i + 1
                        end if
                    end if
                end if
            end select
            i = i + 1
        end do
        t = s
    end function

    !> Whether line text c is a mapping entry 'key: rest' (rest may be '').
    logical function split_key(c, key, rest) result(is_key)
        character(*), intent(in)               :: c
        character(:), allocatable, intent(out) :: key, rest
        !private
        character(:), allocatable :: m
        integer :: k, e

        is_key = .false.
        key = ''
        rest = ''
        if (len(c) == 0) return
        if (c(1:1) == '"' .or. c(1:1) == "'") then
            e = closing_quote(c)
            if (e == 0) return
            k = e + 1
            do while (k <= len(c))
                if (c(k:k) /= ' ') exit
                k = k + 1
            end do
            if (k > len(c)) return
            if (c(k:k) /= ':') return
            if (k < len(c)) then
                if (c(k + 1:k + 1) /= ' ') return
            end if
            m = ''
            key = scalar_value(c(1:e), m)
            rest = trim(adjustl(c(k + 1:)))
            is_key = .true.
            return
        end if
        if (index('[{', c(1:1)) > 0) return
        do k = 1, len(c)
            if (c(k:k) /= ':') cycle
            if (k < len(c)) then
                if (c(k + 1:k + 1) /= ' ') cycle
            end if
            key = trim(c(:k - 1))
            if (len(key) == 0) return
            rest = trim(adjustl(c(k + 1:)))
            is_key = .true.
            return
        end do
    end function

    !> The position of the quote that closes the quoted scalar c(1:), 0 if none.
    integer function closing_quote(c) result(e)
        character(*), intent(in) :: c

        e = 2
        do while (e <= len(c))
            if (c(1:1) == '"') then
                if (c(e:e) == '\') then
                    e = e + 2
                    cycle
                end if
                if (c(e:e) == '"') return
            else
                if (c(e:e) == "'") then
                    if (e < len(c)) then
                        if (c(e + 1:e + 1) == "'") then
                            e = e + 2
                            cycle
                        end if
                    end if
                    return
                end if
            end if
            e = e + 1
        end do
        e = 0
    end function

    ! ---- syntax ---------------------------------------------------------------

    !> Checks the block that starts at line i (a sequence, a mapping or a
    !! scalar); i moves past it. m: '' or the error.
    recursive subroutine check_block(lines, n, i, m)
        type(yaml_line), intent(in)              :: lines(:)
        integer, intent(in)                      :: n
        integer, intent(inout)                   :: i
        character(:), allocatable, intent(inout) :: m
        !private
        character(:), allocatable :: key, rest
        integer :: ind, j

        ind = lines(i)%indent
        if (lines(i)%dash) then
            do while (i <= n)
                if (lines(i)%indent /= ind .or. .not. lines(i)%dash) exit
                i = i + 1
                if (i <= n) then
                    if (lines(i)%indent > ind) then
                        call check_block(lines, n, i, m)
                        if (len(m) > 0) return
                    end if
                end if
            end do
        else if (split_key(lines(i)%text, key, rest)) then
            do while (i <= n)
                if (lines(i)%indent /= ind .or. lines(i)%dash) exit
                if (.not. split_key(lines(i)%text, key, rest)) then
                    m = 'expected "key: value" at line ' // int_text(int(lines(i)%number, int64))
                    return
                end if
                j = i
                i = i + 1
                if (len(rest) > 0) then
                    call check_inline(rest, lines(j)%number, m)
                    if (len(m) > 0) return
                else if (i <= n) then
                    if (lines(i)%indent > ind .or. (lines(i)%indent == ind .and. lines(i)%dash)) then
                        call check_block(lines, n, i, m)
                        if (len(m) > 0) return
                    end if
                end if
            end do
        else
            call check_inline(lines(i)%text, lines(i)%number, m)
            if (len(m) > 0) return
            i = i + 1
        end if
        if (i <= n) then
            if (lines(i)%indent > ind) m = 'bad indentation at line ' // int_text(int(lines(i)%number, int64))
        end if
    end subroutine

    !> Checks a value written on the line of its key or item.
    subroutine check_inline(s, number, m)
        character(*), intent(in)                 :: s
        integer, intent(in)                      :: number
        character(:), allocatable, intent(inout) :: m
        !private
        type(string), allocatable :: items(:)
        character(:), allocatable :: v

        select case (s(1:1))
        case ('[')
            call flow_items(s, items, m)
        case ('{')
            if (s /= '{}') m = 'flow mappings other than {} are not supported'
        case ('"', "'")
            if (closing_quote(s) /= len(s)) then
                m = 'unterminated or misplaced quote'
            else
                v = scalar_value(s, m)
            end if
        case ('|', '>')
            m = 'block scalars are not supported'
        case ('&', '*', '!')
            m = 'anchors, aliases and tags are not supported'
        case ('@', '`')
            m = 'unexpected "' // s(1:1) // '"'
        end select
        if (len(m) > 0) m = m // ' at line ' // int_text(int(number, int64))
    end subroutine

    !> The items of the flow sequence s ('[a, b, ...]'), as scalars.
    subroutine flow_items(s, items, m)
        character(*), intent(in)                 :: s
        type(string), allocatable, intent(out)   :: items(:)
        character(:), allocatable, intent(inout) :: m
        !private
        character(:), allocatable :: inner, item
        integer :: i, start, e

        allocate(items(0))
        if (s(len(s):len(s)) /= ']') then
            m = 'unterminated flow sequence'
            return
        end if
        inner = trim(adjustl(s(2:len(s) - 1)))
        if (len(inner) == 0) return
        i = 1
        do
            do while (i <= len(inner))
                if (inner(i:i) /= ' ') exit
                i = i + 1
            end do
            start = i
            if (i <= len(inner)) then
                select case (inner(i:i))
                case ('"', "'")
                    e = closing_quote(inner(i:))
                    if (e == 0) then
                        m = 'unterminated quote'
                        return
                    end if
                    i = i + e
                case ('[', '{')
                    m = 'nested flow collections are not supported'
                    return
                end select
            end if
            do while (i <= len(inner))
                if (inner(i:i) == ',') exit
                i = i + 1
            end do
            item = trim(inner(start:i - 1))
            if (len(item) == 0) then
                m = 'empty item in a flow sequence'
                return
            end if
            call push(items, scalar_value(item, m))
            if (len(m) > 0) return
            if (i > len(inner)) exit
            i = i + 1
        end do
    end subroutine

    !> The string a scalar stands for: a quoted scalar unescaped, a plain
    !! scalar as it is.
    function scalar_value(s, m) result(v)
        character(*), intent(in)                 :: s
        character(:), allocatable, intent(inout) :: m
        character(:), allocatable                :: v
        !private
        integer :: i, code, ios

        if (len(s) < 2 .or. (s(1:1) /= '"' .and. s(1:1) /= "'")) then
            v = s
            return
        end if
        v = ''
        if (s(1:1) == "'") then
            i = 2
            do while (i < len(s))
                v = v // s(i:i)
                if (s(i:i) == "'") i = i + 1                  ! '' stands for '
                i = i + 1
            end do
            return
        end if
        i = 2
        do while (i < len(s))
            if (s(i:i) /= '\') then
                v = v // s(i:i)
                i = i + 1
                cycle
            end if
            i = i + 1
            select case (s(i:i))
            case ('"', '\', '/', ' '); v = v // s(i:i)
            case ('n'); v = v // achar(10)
            case ('r'); v = v // achar(13)
            case ('t'); v = v // achar(9)
            case ('0'); v = v // achar(0)
            case ('b'); v = v // achar(8)
            case ('e'); v = v // achar(27)
            case ('x')
                read(s(i + 1:min(i + 2, len(s))), '(z2)', iostat=ios) code
                if (ios /= 0) then
                    m = 'bad \x escape'
                    return
                end if
                v = v // achar(code)
                i = i + 2
            case ('u')
                read(s(i + 1:min(i + 4, len(s))), '(z4)', iostat=ios) code
                if (ios /= 0) then
                    m = 'bad \u escape'
                    return
                end if
                v = v // utf8(code)
                i = i + 4
            case default
                m = 'bad escape'
                return
            end select
            i = i + 1
        end do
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

    logical function is_null(s)
        character(*), intent(in) :: s

        select case (s)
        case ('', '~', 'null', 'Null', 'NULL')
            is_null = .true.
        case default
            is_null = .false.
        end select
    end function

    !> Moves i past the block that starts at line i.
    subroutine skip_block(lines, n, i)
        type(yaml_line), intent(in) :: lines(:)
        integer, intent(in)         :: n
        integer, intent(inout)      :: i
        !private
        integer :: ind
        logical :: dash

        ind = lines(i)%indent
        dash = lines(i)%dash
        do while (i <= n)
            if (lines(i)%indent < ind) exit
            if (dash .and. lines(i)%indent == ind .and. .not. lines(i)%dash) exit
            i = i + 1
        end do
    end subroutine

    ! ---- reading into an object ----------------------------------------------

    !> Sets the components of obj from the mapping that starts at line i; i
    !! moves past it. The text has been checked (check_block).
    recursive subroutine read_mapping(lines, n, i, obj, stat, msg)
        type(yaml_line), intent(in)              :: lines(:)
        integer, intent(in)                      :: n
        integer, intent(inout)                   :: i
        class(*), intent(inout), target          :: obj
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        type(field_info), allocatable :: f(:)
        character(:), allocatable :: key, rest
        integer :: ind, k, b
        logical :: ok

        stat = YAML_OK
        if (.not. is_registered(obj)) then
            stat = YAML_UNSUPPORTED
            msg = 'type not reflected'
            return
        end if
        f = fields(obj)
        ind = lines(i)%indent
        do while (i <= n)
            if (lines(i)%indent /= ind .or. lines(i)%dash) exit
            ok = split_key(lines(i)%text, key, rest)       ! a key: check_block made sure
            i = i + 1
            ! The value is on the line, or the block below (b), or null.
            b = 0
            if (len(rest) == 0 .and. i <= n) then
                if (lines(i)%indent > ind .or. (lines(i)%indent == ind .and. lines(i)%dash)) b = i
            end if
            k = find_field(f, key)
            if (k > 0) then
                if (iand(f(k)%flags, SKIPPED) /= 0 .or. iand(f(k)%flags, FIELD_SETTABLE) == 0 &
                        .or. f(k)%rank > 1) k = 0
            end if
            if (k > 0 .and. b == 0) then
                if (is_null(rest)) k = 0
            end if
            if (k == 0) then
                if (b > 0) call skip_block(lines, n, i)
                cycle
            end if
            call read_component(lines, n, i, b, rest, obj, f(k), stat, msg)
            if (stat /= YAML_OK) then
                msg = type_name(obj) // '%' // f(k)%name // ': ' // msg
                return
            end if
        end do
    end subroutine

    !> Sets component f of obj from rest (the value on the line of its key)
    !! or from the block at line b (b > 0, then i = b, and i moves past it).
    recursive subroutine read_component(lines, n, i, b, rest, obj, f, stat, msg)
        type(yaml_line), intent(in)              :: lines(:)
        integer, intent(in)                      :: n, b
        integer, intent(inout)                   :: i
        character(*), intent(in)                 :: rest
        class(*), intent(inout), target          :: obj
        type(field_info), intent(in)             :: f
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        type(string), allocatable :: items(:)
        class(*), allocatable :: tmp, proto, arr(:)
        type(value_ref) :: v
        character(:), allocatable :: m, key, rest2
        integer :: st, cnt, j, have, bi
        logical :: mapping

        stat = YAML_OK
        m = ''
        if (f%rank == 0) then
            if (is_intrinsic(f)) then
                if (b > 0) then
                    call skip_block(lines, n, i)
                    call fail('expected a value')
                    return
                end if
                call set_scalar(obj, f, scalar_value(rest, m), stat, msg)
                return
            end if
            ! A derived type: read into a copy of the current value, or into a
            ! new object when the component is not allocated, then set it.
            mapping = .false.
            if (b > 0) mapping = .not. lines(b)%dash
            if (.not. mapping .and. rest /= '{}') then
                if (b > 0) call skip_block(lines, n, i)
                call fail('expected a mapping')
                return
            end if
            v = get(obj, f%name, st)
            if (st == META_OK) then
                allocate(tmp, source=v%scalar)
            else
                call create(qualified(f), tmp, stat=st)
                if (st /= META_OK) then
                    if (b > 0) call skip_block(lines, n, i)
                    call fail('cannot create a ' // f%type_name, YAML_UNSUPPORTED)
                    return
                end if
            end if
            if (b > 0) then
                call read_mapping(lines, n, i, tmp, stat, msg)
                if (stat /= YAML_OK) return
            end if
            call set(obj, f%name, tmp, st)
            if (st /= META_OK) call fail('value of another type, kind or shape')
            return
        end if

        ! A rank-1 array: a flow sequence on the line, or a block sequence.
        allocate(items(0))
        cnt = 0
        if (b == 0) then
            if (rest(1:1) /= '[') then
                call fail('expected a sequence')
                return
            end if
            call flow_items(rest, items, m)
            if (is_intrinsic(f)) then
                call set_array(obj, f, items, stat, msg)
                return
            end if
            if (size(items) > 0) then
                call fail('expected a sequence of mappings')
                return
            end if
        else
            if (.not. lines(b)%dash) then
                call skip_block(lines, n, i)
                call fail('expected a sequence')
                return
            end if
            bi = lines(b)%indent
            if (is_intrinsic(f)) then
                do while (i <= n)
                    if (lines(i)%indent /= bi .or. .not. lines(i)%dash) exit
                    i = i + 1
                    if (i > n) then
                        call push(items, '')
                        exit
                    end if
                    if (lines(i)%indent <= bi) then
                        call push(items, '')                ! an empty item
                        cycle
                    end if
                    if (lines(i)%dash .or. split_key(lines(i)%text, key, rest2)) then
                        call skip_block(lines, n, i)
                        call fail('expected a value')
                        return
                    end if
                    call push(items, scalar_value(lines(i)%text, m))
                    i = i + 1
                end do
                call set_array(obj, f, items, stat, msg)
                return
            end if
            j = b
            do while (j <= n)
                if (lines(j)%indent < bi) exit
                if (lines(j)%indent == bi .and. .not. lines(j)%dash) exit
                if (lines(j)%indent == bi) cnt = cnt + 1
                j = j + 1
            end do
        end if

        ! An array of a derived type: as for a scalar, through a copy of the
        ! current elements when they are as many as the text gives; else, for
        ! an allocatable array, through cnt new objects.
        v = get(obj, f%name, st)
        have = 0
        if (st == META_OK) then
            have = size(v%r1)
            if (have == cnt) allocate(arr, source=v%r1)
        end if
        if (.not. allocated(arr)) then
            if (iand(f%flags, FIELD_ALLOCATABLE) == 0) then
                if (b > 0) call skip_block(lines, n, i)
                call fail('expected ' // int_text(int(have, int64)) // ' elements, got ' // int_text(int(cnt, int64)))
                return
            end if
            call create(qualified(f), proto, stat=st)
            if (st /= META_OK) then
                if (b > 0) call skip_block(lines, n, i)
                call fail('cannot create a ' // f%type_name, YAML_UNSUPPORTED)
                return
            end if
            allocate(arr(cnt), source=proto)
        end if
        do j = 1, cnt
            i = i + 1                                      ! past the '- '
            if (i > n) exit
            if (lines(i)%indent <= bi) cycle                ! an empty item: left as it is
            if (lines(i)%dash .or. .not. split_key(lines(i)%text, key, rest2)) then
                if (lines(i)%text == '{}' .and. .not. lines(i)%dash) then
                    i = i + 1
                    cycle
                end if
                call skip_block(lines, n, i)
                call fail('expected a mapping')
                return
            end if
            call read_mapping(lines, n, i, arr(j), stat, msg)
            if (stat /= YAML_OK) return
        end do
        call set(obj, f%name, arr, st)
        if (st /= META_OK) call fail('value of another type, kind or shape')
    contains
        subroutine fail(why, code)
            character(*), intent(in)      :: why
            integer, intent(in), optional :: code

            stat = YAML_MISMATCH
            if (present(code)) stat = code
            msg = why
        end subroutine
    end subroutine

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

        stat = YAML_OK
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

            stat = YAML_MISMATCH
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

        stat = YAML_OK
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

            stat = YAML_MISMATCH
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
