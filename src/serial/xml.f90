! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_serial_xml XML
!! XML serialization of any reflected derived type.
!!
!! @ref metafor_xml::to_xml "to_xml" writes an object as an element named
!! after its type, with one child element per component; @ref
!! metafor_xml::from_xml "from_xml" sets the components an XML document
!! names. The module uses only the runtime API of @ref group_runtime.
!!
!! Features:
!! - the components @ref group_serial_json reads and writes, with the same
!!   rules: nested objects for reflected derived types, made with `create`
!!   when not allocated, allocatable arrays resized to the text;
!! - the elements of an array are `<item>` elements;
!! - an unallocated component is left out, and a component the document does
!!   not name is left as it is;
!! - when a document is read, the XML declaration, comments and a DOCTYPE
!!   are skipped, attributes are ignored, CDATA sections are read as text,
!!   and the entity and character references are replaced.
!!
!! @par Design decisions
!! As for JSON, a first pass checks that the document is well-formed, so
!! that a syntax error leaves the object as it was; a second pass sets the
!! components as it meets their elements. The element names are matched to
!! the component names in any case.
!!
!! @par Limitations
!! Those of @ref group_serial_json. Namespaces are not understood: a
!! prefixed name is a name like any other.
!!
!! @section xml_examples Examples
!!
!! 1. Write an object and read it back:
!! @code{.f90}
!!    use metafor_xml, only: to_xml, from_xml
!!    type(library), target :: lib, copy
!!    character(:), allocatable :: text, msg
!!    integer :: stat
!!
!!    text = to_xml(lib)                 ! <library> ... </library>
!!    call from_xml(text, copy, stat, msg)
!!    ...
!! @endcode
!!
!! 2. Name the root element:
!! @code{.f90}
!!    text = to_xml(lib, 'catalog')      ! <catalog> ... </catalog>
!!    ...
!! @endcode
module metafor_xml
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    use metafor, only: field_info, value_ref, fields, get, set, create, is_registered, type_name, &
            META_OK, META_NOT_DEFINED, META_TYPE_MISMATCH, &
            FIELD_ALLOCATABLE, FIELD_POINTER, FIELD_POLYMORPHIC, FIELD_PROCEDURE, FIELD_SETTABLE
    implicit none
    private
    public :: to_xml, from_xml

    !> @name Status codes
    !! The values of `stat` returned by @ref metafor_xml::from_xml "from_xml".
    !! @{
    integer, parameter, public :: XML_OK = 0            !< Success.
    integer, parameter, public :: XML_SYNTAX = 1        !< The text is not a well-formed XML document.
    integer, parameter, public :: XML_MISMATCH = 2      !< A value does not fit its component.
    integer, parameter, public :: XML_UNSUPPORTED = 3   !< The object or a component cannot be read.
    !> @}

    !> @cond
    character(*), parameter :: NL = new_line('a')
    integer, parameter :: SKIPPED = FIELD_POINTER + FIELD_POLYMORPHIC + FIELD_PROCEDURE

    type :: string
        character(:), allocatable :: s
    end type
    !> @endcond

contains

    !> Returns the XML document of an object.
    !!
    !! @param[in] obj
    !!   An object of a reflected type.
    !! @param[in] tag
    !!   The name of the root element (optional, default: the type name).
    !! @return The document, with an XML declaration, indented by two
    !!   spaces; `''` when the type of `obj` is not reflected.
    !!
    !! @ingroup group_serial_xml
    function to_xml(obj, tag) result(text)
        class(*), intent(in), target       :: obj
        character(*), intent(in), optional :: tag
        character(:), allocatable          :: text

        text = ''
        if (.not. is_registered(obj)) return
        text = '<?xml version="1.0" encoding="UTF-8"?>' // NL
        if (present(tag)) then
            call write_element(obj, tag, 0, text)
        else
            call write_element(obj, type_name(obj), 0, text)
        end if
    end function

    !> Sets the components of an object from an XML document.
    !!
    !! @param[in] text
    !!   The document: its root element stands for the object, whatever its
    !!   name.
    !! @param[inout] obj
    !!   An object of a reflected type; the components the document does not
    !!   name keep their values.
    !! @param[out] stat
    !!   `XML_OK`, or the code of the first error.
    !! @param[out] msg
    !!   Why it failed, `''` on success (optional).
    !!
    !! @ingroup group_serial_xml
    subroutine from_xml(text, obj, stat, msg)
        character(*), intent(in)                         :: text
        class(*), intent(inout), target                  :: obj
        integer, intent(out)                             :: stat
        character(:), allocatable, intent(out), optional :: msg
        !private
        character(:), allocatable :: m
        integer :: p, start

        m = ''
        p = 1
        call skip_misc(text, p, m)
        start = p
        if (len(m) == 0) then
            if (starts(text, p, '<')) then
                call skip_element(text, p, m)
            else
                m = 'expected an element at ' // where(text, p)
            end if
        end if
        if (len(m) == 0) then
            call skip_misc(text, p, m)
            if (len(m) == 0 .and. p <= len(text)) m = 'text after the root element at ' // where(text, p)
        end if
        if (len(m) > 0) then
            stat = XML_SYNTAX
        else
            p = start
            call read_element(text, p, obj, stat, m)
        end if
        if (present(msg)) msg = m
    end subroutine

    ! ---- writing --------------------------------------------------------------

    !> Appends obj as the element name, indented by ind.
    recursive subroutine write_element(obj, name, ind, out)
        class(*), intent(in), target             :: obj
        character(*), intent(in)                 :: name
        integer, intent(in)                      :: ind
        character(:), allocatable, intent(inout) :: out
        !private
        type(field_info), allocatable :: f(:)
        type(value_ref) :: v
        character(:), allocatable :: body, items
        integer :: i, k, st
        logical :: fixed

        f = fields(obj)
        body = ''
        do i = 1, size(f)
            if (iand(f(i)%flags, SKIPPED) /= 0 .or. f(i)%rank > 1) cycle
            v = get(obj, i, st)
            if (st /= META_OK) cycle                        ! an unallocated component is left out
            ! A fixed-length character is written without its trailing blanks.
            fixed = iand(f(i)%flags, FIELD_ALLOCATABLE) == 0
            if (v%rank == 0) then
                call write_value(v%scalar, f(i)%name, fixed, ind + 2, body)
            else
                items = ''
                do k = 1, size(v%r1)
                    call write_value(v%at(k), 'item', fixed, ind + 4, items)
                end do
                if (len(items) == 0) then
                    body = body // repeat(' ', ind + 2) // '<' // f(i)%name // '/>' // NL
                else
                    body = body // repeat(' ', ind + 2) // '<' // f(i)%name // '>' // NL // items // &
                            repeat(' ', ind + 2) // '</' // f(i)%name // '>' // NL
                end if
            end if
        end do
        if (len(body) == 0) then
            out = out // repeat(' ', ind) // '<' // name // '/>' // NL
        else
            out = out // repeat(' ', ind) // '<' // name // '>' // NL // body // repeat(' ', ind) // '</' // name // &
                    '>' // NL
        end if
    end subroutine

    !> Appends the scalar x as the element name; a reflected derived type
    !! becomes an element with children, any other type is left out.
    recursive subroutine write_value(x, name, fixed, ind, out)
        class(*), intent(in), target             :: x
        character(*), intent(in)                 :: name
        logical, intent(in)                      :: fixed
        integer, intent(in)                      :: ind
        character(:), allocatable, intent(inout) :: out
        !private
        character(:), allocatable :: s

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
                s = escaped(trim(x))
            else
                s = escaped(x)
            end if
        class default
            if (is_registered(x)) call write_element(x, name, ind, out)
            return
        end select
        out = out // repeat(' ', ind) // '<' // name // '>' // s // '</' // name // '>' // NL
    end subroutine

    function escaped(s) result(e)
        character(*), intent(in)  :: s
        character(:), allocatable :: e
        !private
        integer :: i

        e = ''
        do i = 1, len(s)
            select case (s(i:i))
            case ('<'); e = e // '&lt;'
            case ('>'); e = e // '&gt;'
            case ('&'); e = e // '&amp;'
            case ('"'); e = e // '&quot;'
            case ("'"); e = e // '&apos;'
            case default; e = e // s(i:i)
            end select
        end do
    end function

    ! ---- reading into an object ----------------------------------------------

    !> Sets the components of obj from the element at text(p:) (p on its
    !! '<'); p moves past it. The document is well-formed (from_xml checked
    !! it).
    recursive subroutine read_element(text, p, obj, stat, msg)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        class(*), intent(inout), target          :: obj
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        type(field_info), allocatable :: f(:)
        character(:), allocatable :: name, m
        integer :: i, q

        stat = XML_OK
        m = ''
        if (.not. is_registered(obj)) then
            stat = XML_UNSUPPORTED
            msg = 'type not reflected'
            return
        end if
        f = fields(obj)
        if (.not. enter(text, p)) return
        do while (next_child(text, p))
            q = p + 1
            name = read_name(text, q)
            i = find_field(f, name)
            if (i > 0) then
                if (iand(f(i)%flags, SKIPPED) /= 0 .or. iand(f(i)%flags, FIELD_SETTABLE) == 0 &
                        .or. f(i)%rank > 1) i = 0
            end if
            if (i == 0) then
                call skip_element(text, p, m)
                cycle
            end if
            call read_component(text, p, obj, f(i), stat, msg)
            if (stat /= XML_OK) then
                msg = type_name(obj) // '%' // f(i)%name // ': ' // msg
                return
            end if
        end do
    end subroutine

    !> Sets component f of obj from the element at text(p:); p moves past it.
    recursive subroutine read_component(text, p, obj, f, stat, msg)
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
        character(:), allocatable :: s, m
        integer :: st, n, j, have, q
        logical :: ok

        stat = XML_OK
        m = ''
        q = p
        if (f%rank == 0) then
            if (is_intrinsic(f)) then
                s = element_text(text, p, ok)
                if (.not. ok) then
                    call fail('expected text, not elements')
                    return
                end if
                call set_scalar(obj, f, s, stat, msg)
                return
            end if
            ! A derived type: read into a copy of the current value, or into a
            ! new object when the component is not allocated, then set it.
            v = get(obj, f%name, st)
            if (st == META_OK) then
                allocate(tmp, source=v%scalar)
            else
                call create(qualified(f), tmp, stat=st)
                if (st /= META_OK) then
                    call fail('cannot create a ' // f%type_name, XML_UNSUPPORTED)
                    return
                end if
            end if
            call read_element(text, p, tmp, stat, msg)
            if (stat /= XML_OK) return
            call set(obj, f%name, tmp, st)
            if (st /= META_OK) call fail('value of another type, kind or shape')
            return
        end if

        if (is_intrinsic(f)) then
            allocate(items(0))
            if (enter(text, p)) then
                do while (next_child(text, p))
                    s = element_text(text, p, ok)
                    if (.not. ok) then
                        call fail('expected text, not elements')
                        return
                    end if
                    call push(items, s)
                end do
            end if
            call set_array(obj, f, items, stat, msg)
            return
        end if

        ! An array of a derived type: as for a scalar, through a copy of the
        ! current elements when they are as many as the document gives; else,
        ! for an allocatable array, through n new objects.
        n = 0
        if (enter(text, q)) then
            do while (next_child(text, q))
                n = n + 1
                call skip_element(text, q, m)
            end do
        end if
        v = get(obj, f%name, st)
        have = 0
        if (st == META_OK) then
            have = size(v%r1)
            if (have == n) allocate(arr, source=v%r1)
        end if
        if (.not. allocated(arr)) then
            if (iand(f%flags, FIELD_ALLOCATABLE) == 0) then
                call fail('expected ' // int_text(int(have, int64)) // ' elements, got ' // int_text(int(n, int64)))
                return
            end if
            call create(qualified(f), proto, stat=st)
            if (st /= META_OK) then
                call fail('cannot create a ' // f%type_name, XML_UNSUPPORTED)
                return
            end if
            allocate(arr(n), source=proto)
        end if
        j = 0
        if (enter(text, p)) then
            do while (next_child(text, p))
                j = j + 1
                call read_element(text, p, arr(j), stat, msg)
                if (stat /= XML_OK) return
            end do
        end if
        call set(obj, f%name, arr, st)
        if (st /= META_OK) call fail('value of another type, kind or shape')
    contains
        subroutine fail(why, code)
            character(*), intent(in)      :: why
            integer, intent(in), optional :: code

            stat = XML_MISMATCH
            if (present(code)) stat = code
            msg = why
        end subroutine
    end subroutine

    !> Moves p (on the '<' of a start tag) past the start tag. Returns
    !! .false. for an empty element (p is then past its '/>').
    logical function enter(text, p) result(has_content)
        character(*), intent(in) :: text
        integer, intent(inout)   :: p
        !private
        character(:), allocatable :: name, m

        m = ''
        p = p + 1
        name = read_name(text, p)
        call skip_attributes(text, p, m)
        has_content = .not. starts(text, p, '/>')
        if (has_content) then
            p = p + 1
        else
            p = p + 2
        end if
    end function

    !> Moves p, in the content of an element, to the '<' of its next child
    !! element and returns .true.; at the end tag, moves past it and returns
    !! .false. Text, comments and CDATA are skipped.
    logical function next_child(text, p) result(found)
        character(*), intent(in) :: text
        integer, intent(inout)   :: p
        !private
        integer :: e

        found = .false.
        do while (p <= len(text))
            if (starts(text, p, '</')) then
                e = index(text(p:), '>')
                p = p + e
                return
            else if (starts(text, p, '<!--')) then
                p = p + index(text(p:), '-->') + 2
            else if (starts(text, p, '<![CDATA[')) then
                p = p + index(text(p:), ']]>') + 2
            else if (starts(text, p, '<')) then
                found = .true.
                return
            else
                p = p + 1
            end if
        end do
    end function

    !> The text of the element at text(p:) (p on its '<'), its references
    !! replaced and its CDATA sections included; p moves past the element.
    !! ok: .false. when the element has child elements.
    function element_text(text, p, ok) result(s)
        character(*), intent(in)  :: text
        integer, intent(inout)    :: p
        logical, intent(out)      :: ok
        character(:), allocatable :: s
        !private
        character(:), allocatable :: m
        integer :: e

        s = ''
        m = ''
        ok = .true.
        if (.not. enter(text, p)) return
        do while (p <= len(text))
            if (starts(text, p, '</')) then
                p = p + index(text(p:), '>')
                return
            else if (starts(text, p, '<!--')) then
                p = p + index(text(p:), '-->') + 2
            else if (starts(text, p, '<![CDATA[')) then
                e = index(text(p:), ']]>')
                s = s // text(p + 9:p + e - 2)
                p = p + e + 2
            else if (starts(text, p, '<')) then
                ok = .false.
                call skip_element(text, p, m)
            else
                e = index(text(p:), '<')
                if (e == 0) e = len(text) - p + 2
                s = s // unescaped(text(p:p + e - 2), m)
                p = p + e - 1
            end if
        end do
    end function

    ! ---- syntax ---------------------------------------------------------------

    !> Checks and skips the element at text(p:) (p on its '<'); m: '' or the
    !! error.
    recursive subroutine skip_element(text, p, m)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        character(:), allocatable, intent(inout) :: m
        !private
        character(:), allocatable :: name, closing, s
        integer :: e

        p = p + 1
        name = read_name(text, p)
        if (len(name) == 0) then
            m = 'expected an element name at ' // where(text, p)
            return
        end if
        call skip_attributes(text, p, m)
        if (len(m) > 0) return
        if (starts(text, p, '/>')) then
            p = p + 2
            return
        end if
        p = p + 1                                          ! past '>'
        do
            if (p > len(text)) then
                m = 'element <' // name // '> is not closed'
                return
            end if
            if (starts(text, p, '</')) then
                p = p + 2
                closing = read_name(text, p)
                if (closing /= name) then
                    m = '</' // closing // '> closes <' // name // '> at ' // where(text, p)
                    return
                end if
                call skip_ws(text, p)
                if (.not. starts(text, p, '>')) then
                    m = 'expected ">" at ' // where(text, p)
                    return
                end if
                p = p + 1
                return
            else if (starts(text, p, '<!--')) then
                e = index(text(p:), '-->')
                if (e == 0) then
                    m = 'unterminated comment'
                    return
                end if
                p = p + e + 2
            else if (starts(text, p, '<![CDATA[')) then
                e = index(text(p:), ']]>')
                if (e == 0) then
                    m = 'unterminated CDATA'
                    return
                end if
                p = p + e + 2
            else if (starts(text, p, '<')) then
                call skip_element(text, p, m)
                if (len(m) > 0) return
            else
                e = index(text(p:), '<')
                if (e == 0) e = len(text) - p + 2
                s = unescaped(text(p:p + e - 2), m)
                if (len(m) > 0) return
                p = p + e - 1
            end if
        end do
    end subroutine

    function read_name(text, p) result(name)
        character(*), intent(in)  :: text
        integer, intent(inout)    :: p
        character(:), allocatable :: name
        !private
        integer :: q

        q = p
        do while (p <= len(text))
            if (index(' /=>' // achar(9) // achar(10) // achar(13), text(p:p)) > 0) exit
            p = p + 1
        end do
        name = text(q:p - 1)
    end function

    !> Moves p to the '>' or '/>' that ends a start tag.
    subroutine skip_attributes(text, p, m)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        character(:), allocatable, intent(inout) :: m
        !private
        integer :: e

        do while (p <= len(text))
            select case (text(p:p))
            case ('>')
                return
            case ('/')
                if (starts(text, p, '/>')) return
                p = p + 1
            case ('"', "'")
                e = index(text(p + 1:), text(p:p))
                if (e == 0) exit
                p = p + e + 1
            case default
                p = p + 1
            end select
        end do
        m = 'unterminated start tag'
    end subroutine

    !> Skips white space, the XML declaration, comments and a DOCTYPE.
    subroutine skip_misc(text, p, m)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        character(:), allocatable, intent(inout) :: m
        !private
        integer :: e

        do
            call skip_ws(text, p)
            if (starts(text, p, '<?')) then
                e = index(text(p:), '?>')
            else if (starts(text, p, '<!--')) then
                e = index(text(p:), '-->')
                if (e > 0) e = e + 1
            else if (starts(text, p, '<!')) then
                e = index(text(p:), '>')
                if (e > 0) e = e - 1
            else
                return
            end if
            if (e == 0) then
                m = 'unterminated markup at ' // where(text, p)
                return
            end if
            p = p + e + 1
        end do
    end subroutine

    !> Text with its entity and character references replaced.
    function unescaped(s, m) result(u)
        character(*), intent(in)                 :: s
        character(:), allocatable, intent(inout) :: m
        character(:), allocatable                :: u
        !private
        integer :: i, e, code, ios

        u = ''
        i = 1
        do while (i <= len(s))
            if (s(i:i) /= '&') then
                u = u // s(i:i)
                i = i + 1
                cycle
            end if
            e = index(s(i:), ';')
            if (e == 0) then
                m = 'unterminated entity reference'
                return
            end if
            select case (s(i + 1:i + e - 2))
            case ('lt'); u = u // '<'
            case ('gt'); u = u // '>'
            case ('amp'); u = u // '&'
            case ('quot'); u = u // '"'
            case ('apos'); u = u // "'"
            case default
                ios = 1
                if (starts(s, i + 1, '#x')) then
                    read(s(i + 3:i + e - 2), '(z8)', iostat=ios) code
                else if (starts(s, i + 1, '#')) then
                    read(s(i + 2:i + e - 2), *, iostat=ios) code
                end if
                if (ios /= 0) then
                    m = 'unknown entity &' // s(i + 1:i + e - 1)
                    return
                end if
                if (code < 128) then
                    u = u // achar(code)
                else if (code < 2048) then
                    u = u // achar(192 + code / 64) // achar(128 + mod(code, 64))
                else
                    u = u // achar(224 + code / 4096) // achar(128 + mod(code / 64, 64)) // &
                            achar(128 + mod(code, 64))
                end if
            end select
            i = i + e
        end do
    end function

    subroutine skip_ws(text, p)
        character(*), intent(in) :: text
        integer, intent(inout)   :: p

        do while (p <= len(text))
            if (index(' ' // achar(9) // achar(10) // achar(13), text(p:p)) == 0) exit
            p = p + 1
        end do
    end subroutine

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

        stat = XML_OK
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

            stat = XML_MISMATCH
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

        stat = XML_OK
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

            stat = XML_MISMATCH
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
