!> XML serialization of any reflected derived type.
!>
!>    text = to_xml(obj)                  ! <type_name> with one element per component
!>    call from_xml(text, obj, stat, msg)  ! sets the components the text names
!>
!> A component is an element named after it; the elements of an array are
!> <item> elements. An unallocated component is left out, and left as it is
!> when read. Attributes, comments, the XML declaration and CDATA are read;
!> attributes are ignored.
module xml_serializer
    use metafor, only: is_registered, type_name
    use serial_doc
    use serial_reflect
    implicit none
    private
    public :: to_xml, from_xml
    public :: SERIAL_OK, SERIAL_SYNTAX, SERIAL_MISMATCH, SERIAL_UNSUPPORTED

    character(*), parameter :: NL = new_line('a')

contains

    !> The XML text of obj, its root element named tag (default: its type name);
    !! '' when obj is not reflected.
    function to_xml(obj, tag) result(text)
        class(*), intent(in), target       :: obj
        character(*), intent(in), optional :: tag
        character(:), allocatable          :: text
        !private
        type(document) :: doc
        integer :: root

        text = ''
        if (.not. is_registered(obj)) return
        if (present(tag)) then
            root = to_doc(doc, obj, tag, 0)
        else
            root = to_doc(doc, obj, type_name(obj), 0)
        end if
        text = '<?xml version="1.0" encoding="UTF-8"?>' // NL
        call emit(doc, root, 0, text)
    end function

    !> Sets the components of obj from an XML document.
    !! stat: SERIAL_OK or an error code, with a message in msg.
    subroutine from_xml(text, obj, stat, msg)
        character(*), intent(in)                         :: text
        class(*), intent(inout), target                  :: obj
        integer, intent(out)                             :: stat
        character(:), allocatable, intent(out), optional :: msg
        !private
        type(document) :: doc
        character(:), allocatable :: m
        integer :: p, root

        m = ''
        p = 1
        call skip_misc(text, p, m)
        root = 0
        if (len(m) == 0) then
            if (starts(text, p, '<')) then
                root = parse_element(text, p, doc, 0, m)
            else
                m = 'expected an element at ' // where(text, p)
            end if
        end if
        if (len(m) == 0) then
            call skip_misc(text, p, m)
            if (len(m) == 0 .and. p <= len(text)) m = 'text after the root element at ' // where(text, p)
        end if
        if (len(m) > 0) then
            stat = SERIAL_SYNTAX
        else
            call from_doc(doc, root, obj, stat, m)
        end if
        if (present(msg)) msg = m
    end subroutine

    ! ---- writing --------------------------------------------------------------

    recursive subroutine emit(doc, id, ind, out)
        type(document), intent(in)               :: doc
        integer, intent(in)                      :: id, ind
        character(:), allocatable, intent(inout) :: out
        !private
        integer :: c

        associate(name => doc%n(id)%name)
            select case (doc%n(id)%kind)
            case (D_NULL)
                return
            case (D_BOOL, D_NUMBER, D_STRING)
                out = out // repeat(' ', ind) // '<' // name // '>' // escaped(doc%n(id)%text) // &
                        '</' // name // '>' // NL
            case (D_ARRAY, D_OBJECT)
                if (doc%n(id)%nkids == 0) then
                    out = out // repeat(' ', ind) // '<' // name // '/>' // NL
                    return
                end if
                out = out // repeat(' ', ind) // '<' // name // '>' // NL
                c = doc%n(id)%first
                do while (c /= 0)
                    call emit(doc, c, ind + 2, out)
                    c = doc%n(c)%next
                end do
                out = out // repeat(' ', ind) // '</' // name // '>' // NL
            end select
        end associate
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

    ! ---- reading --------------------------------------------------------------

    !> Parses the element at text(p:) (p on its '<') into doc under parent.
    !! An element with child elements is an object; one without, a string
    !! of its text. m: '' or an error.
    recursive integer function parse_element(text, p, doc, parent, m) result(id)
        character(*), intent(in)                 :: text
        integer, intent(inout)                   :: p
        type(document), intent(inout)            :: doc
        integer, intent(in)                      :: parent
        character(:), allocatable, intent(inout) :: m
        !private
        character(:), allocatable :: name, content, closing
        integer :: c, e

        id = 0
        p = p + 1
        name = read_name(text, p)
        if (len(name) == 0) then
            m = 'expected an element name at ' // where(text, p)
            return
        end if
        id = doc%add(D_OBJECT, name, '', parent)
        call skip_attributes(text, p, m)
        if (len(m) > 0) return
        if (starts(text, p, '/>')) then
            p = p + 2
            doc%n(id)%kind = D_STRING
            return
        end if
        p = p + 1                                          ! past '>'
        content = ''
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
                exit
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
                content = content // text(p + 9:p + e - 2)
                p = p + e + 2
            else if (starts(text, p, '<')) then
                c = parse_element(text, p, doc, id, m)
                if (len(m) > 0) return
            else
                e = index(text(p:), '<')
                if (e == 0) e = len(text) - p + 2
                content = content // unescaped(text(p:p + e - 2), m)
                if (len(m) > 0) return
                p = p + e - 1
            end if
        end do
        if (doc%n(id)%nkids == 0) then
            doc%n(id)%kind = D_STRING
            doc%n(id)%text = content
        end if
    end function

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

end module
