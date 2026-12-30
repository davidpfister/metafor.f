!> JSON serialization of any reflected derived type.
!>
!>    text = to_json(obj)                 ! an object, members in component order
!>    call from_json(text, obj, stat, msg) ! sets the components the text names
!>
!> An unallocated component is written as null and left as it is when read.
module json_serializer
    use metafor, only: is_registered
    use serial_doc
    use serial_reflect
    implicit none
    private
    public :: to_json, from_json
    public :: SERIAL_OK, SERIAL_SYNTAX, SERIAL_MISMATCH, SERIAL_UNSUPPORTED

    character(*), parameter :: NL = new_line('a')

contains

    !> The JSON text of obj, indented by two spaces; '' when obj is not reflected.
    function to_json(obj) result(text)
        class(*), intent(in), target :: obj
        character(:), allocatable    :: text
        !private
        type(document) :: doc
        integer :: root

        text = ''
        if (.not. is_registered(obj)) return
        root = to_doc(doc, obj, '', 0)
        call emit(doc, root, 0, text)
        text = text // NL
    end function

    !> Sets the components of obj from a JSON object.
    !! stat: SERIAL_OK or an error code, with a message in msg.
    subroutine from_json(text, obj, stat, msg)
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
        root = parse_value(text, p, doc, '', 0, m)
        if (len(m) == 0) then
            call skip_ws(text, p)
            if (p <= len(text)) m = 'text after the value at ' // where(text, p)
        end if
        if (len(m) == 0 .and. doc%n(root)%kind /= D_OBJECT) m = 'not a JSON object'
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
        logical :: inline

        select case (doc%n(id)%kind)
        case (D_NULL)
            out = out // 'null'
        case (D_BOOL, D_NUMBER)
            out = out // doc%n(id)%text
        case (D_STRING)
            out = out // quoted(doc%n(id)%text)
        case (D_ARRAY)
            ! An array of scalars on one line; of objects, one per line.
            inline = .true.
            c = doc%n(id)%first
            do while (c /= 0)
                if (doc%n(c)%kind == D_OBJECT .or. doc%n(c)%kind == D_ARRAY) inline = .false.
                c = doc%n(c)%next
            end do
            out = out // '['
            c = doc%n(id)%first
            do while (c /= 0)
                if (.not. inline) out = out // NL // repeat(' ', ind + 2)
                call emit(doc, c, ind + 2, out)
                c = doc%n(c)%next
                if (c /= 0) then
                    out = out // ','
                    if (inline) out = out // ' '
                end if
            end do
            if (.not. inline .and. doc%n(id)%nkids > 0) out = out // NL // repeat(' ', ind)
            out = out // ']'
        case (D_OBJECT)
            out = out // '{'
            c = doc%n(id)%first
            do while (c /= 0)
                out = out // NL // repeat(' ', ind + 2) // quoted(doc%n(c)%name) // ': '
                call emit(doc, c, ind + 2, out)
                c = doc%n(c)%next
                if (c /= 0) out = out // ','
            end do
            if (doc%n(id)%nkids > 0) out = out // NL // repeat(' ', ind)
            out = out // '}'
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

    ! ---- reading --------------------------------------------------------------

    !> Parses the value at text(p:) into doc under parent; m: '' or an error.
    recursive integer function parse_value(text, p, doc, name, parent, m) result(id)
        character(*), intent(in)                 :: text, name
        integer, intent(inout)                   :: p
        type(document), intent(inout)            :: doc
        integer, intent(in)                      :: parent
        character(:), allocatable, intent(inout) :: m
        !private
        character(:), allocatable :: key, s
        integer :: c, q

        id = 0
        call skip_ws(text, p)
        if (p > len(text)) then
            m = 'unexpected end of text'
            return
        end if
        select case (text(p:p))
        case ('{')
            id = doc%add(D_OBJECT, name, '', parent)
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
                c = parse_value(text, p, doc, key, id, m)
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
            id = doc%add(D_ARRAY, name, '', parent)
            p = p + 1
            call skip_ws(text, p)
            if (at(text, p, ']')) then
                p = p + 1
                return
            end if
            do
                c = parse_value(text, p, doc, 'item', id, m)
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
            s = parse_string(text, p, m)
            if (len(m) > 0) return
            id = doc%add(D_STRING, name, s, parent)
        case ('t', 'f', 'n')
            if (starts(text, p, 'true')) then
                id = doc%add(D_BOOL, name, 'true', parent)
                p = p + 4
            else if (starts(text, p, 'false')) then
                id = doc%add(D_BOOL, name, 'false', parent)
                p = p + 5
            else if (starts(text, p, 'null')) then
                id = doc%add(D_NULL, name, '', parent)
                p = p + 4
            else
                m = 'unexpected word at ' // where(text, p)
            end if
        case ('-', '0':'9')
            q = p
            do while (p <= len(text))
                if (index('+-0123456789.eE', text(p:p)) == 0) exit
                p = p + 1
            end do
            id = doc%add(D_NUMBER, name, text(q:p - 1), parent)
        case default
            m = 'unexpected "' // text(p:p) // '" at ' // where(text, p)
        end select
    end function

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
        if (p <= len(text)) at = text(p:p) == c
    end function

    logical function starts(text, p, word)
        character(*), intent(in) :: text, word
        integer, intent(in)      :: p

        starts = .false.
        if (p + len(word) - 1 <= len(text)) starts = text(p:p + len(word) - 1) == word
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

end module
