!> Maps a reflected object to a document tree and back, with the metafor
!> runtime API only: fields() lists the components, get() reads one, set()
!> writes one. Nothing here knows the user's types.
!>
!> Supported components: integer (any kind), real (real32, real64), logical
!> and character scalars and rank-1 arrays, and components of a reflected
!> derived type (scalars and rank-1 arrays, recursively). Pointer,
!> polymorphic and procedure components and arrays of rank 2 or more are
!> skipped. Reading leaves a component the document does not mention as it
!> is; an unallocated derived-type component is made with create() (and an
!> allocatable array of them resized), then filled from the document.
module serial_reflect
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    use metafor, only: field_info, value_ref, fields, get, set, create, is_registered, type_name, &
            META_OK, META_NOT_DEFINED, META_TYPE_MISMATCH, &
            FIELD_ALLOCATABLE, FIELD_POINTER, FIELD_POLYMORPHIC, FIELD_PROCEDURE, FIELD_SETTABLE
    use serial_doc
    implicit none
    private
    public :: to_doc, from_doc, SERIAL_OK, SERIAL_SYNTAX, SERIAL_MISMATCH, SERIAL_UNSUPPORTED

    integer, parameter :: SERIAL_OK = 0         !< Success.
    integer, parameter :: SERIAL_SYNTAX = 1     !< The text is not well-formed JSON or XML.
    integer, parameter :: SERIAL_MISMATCH = 2   !< A value does not fit its component.
    integer, parameter :: SERIAL_UNSUPPORTED = 3 !< The object or a component cannot be read.

    integer, parameter :: SKIPPED = FIELD_POINTER + FIELD_POLYMORPHIC + FIELD_PROCEDURE

contains

    !> Adds obj to doc as an object node named name, under parent (0: root).
    recursive integer function to_doc(doc, obj, name, parent) result(id)
        type(document), intent(inout) :: doc
        class(*), intent(in), target  :: obj
        character(*), intent(in)      :: name
        integer, intent(in)           :: parent
        !private
        type(field_info), allocatable :: f(:)
        type(value_ref) :: v
        integer :: i, k, arr, st, c
        logical :: fixed

        f = fields(obj)
        id = doc%add(D_OBJECT, name, '', parent)
        do i = 1, size(f)
            if (iand(f(i)%flags, SKIPPED) /= 0) cycle
            v = get(obj, i, st)
            if (st == META_NOT_DEFINED) then
                c = doc%add(D_NULL, f(i)%name, '', id)     ! an unallocated component
                cycle
            end if
            if (st /= META_OK) cycle
            ! A fixed-length character is written without its trailing blanks.
            fixed = iand(f(i)%flags, FIELD_ALLOCATABLE) == 0
            select case (v%rank)
            case (0)
                c = value_node(doc, v%scalar, f(i)%name, id, fixed)
            case (1)
                arr = doc%add(D_ARRAY, f(i)%name, '', id)
                do k = 1, size(v%r1)
                    c = value_node(doc, v%at(k), 'item', arr, fixed)
                end do
            end select
        end do
    end function

    !> Adds the scalar x to doc; a reflected derived type becomes an object.
    recursive integer function value_node(doc, x, name, parent, fixed) result(id)
        type(document), intent(inout) :: doc
        class(*), intent(in), target  :: x
        character(*), intent(in)      :: name
        integer, intent(in)           :: parent
        logical, intent(in)           :: fixed

        select type (x)
        type is (integer(int8))
            id = doc%add(D_NUMBER, name, int_text(int(x, int64)), parent)
        type is (integer(int16))
            id = doc%add(D_NUMBER, name, int_text(int(x, int64)), parent)
        type is (integer(int32))
            id = doc%add(D_NUMBER, name, int_text(int(x, int64)), parent)
        type is (integer(int64))
            id = doc%add(D_NUMBER, name, int_text(x), parent)
        type is (real(real32))
            id = doc%add(D_NUMBER, name, real_text(real(x, real64), .true.), parent)
        type is (real(real64))
            id = doc%add(D_NUMBER, name, real_text(x, .false.), parent)
        type is (logical)
            id = doc%add(D_BOOL, name, merge('true ', 'false', x), parent)
            doc%n(id)%text = trim(doc%n(id)%text)
        type is (character(*))
            if (fixed) then
                id = doc%add(D_STRING, name, trim(x), parent)
            else
                id = doc%add(D_STRING, name, x, parent)
            end if
        class default
            if (is_registered(x)) then
                id = to_doc(doc, x, name, parent)
            else
                id = doc%add(D_NULL, name, '', parent)
            end if
        end select
    end function

    !> Sets the components of obj from the object node id of doc.
    recursive subroutine from_doc(doc, id, obj, stat, msg)
        type(document), intent(in)               :: doc
        integer, intent(in)                      :: id
        class(*), intent(inout), target          :: obj
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        type(field_info), allocatable :: f(:)
        integer :: i, k

        stat = SERIAL_OK
        if (.not. is_registered(obj)) then
            stat = SERIAL_UNSUPPORTED
            msg = 'type not reflected'
            return
        end if
        f = fields(obj)
        do i = 1, size(f)
            if (iand(f(i)%flags, SKIPPED) /= 0) cycle
            if (iand(f(i)%flags, FIELD_SETTABLE) == 0) cycle
            k = doc%kid_named(id, f(i)%name)
            if (k == 0) cycle
            if (doc%n(k)%kind == D_NULL) cycle
            select case (f(i)%rank)
            case (0)
                call read_scalar(doc, k, obj, f(i), stat, msg)
            case (1)
                call read_array(doc, k, obj, f(i), stat, msg)
            end select
            if (stat /= SERIAL_OK) then
                msg = type_name(obj) // '%' // f(i)%name // ': ' // msg
                return
            end if
        end do
    end subroutine

    !> Sets the scalar component f of obj from node k.
    recursive subroutine read_scalar(doc, k, obj, f, stat, msg)
        type(document), intent(in)               :: doc
        integer, intent(in)                      :: k
        class(*), intent(inout), target          :: obj
        type(field_info), intent(in)             :: f
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        class(*), allocatable :: tmp
        type(value_ref) :: v
        integer(int64) :: iv
        real(real64) :: rv
        integer :: ios, st

        stat = SERIAL_OK
        st = META_OK
        associate(text => doc%n(k)%text)
            select case (f%type_name)
            case ('integer')
                read(text, *, iostat=ios) iv
                if (ios /= 0) then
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
                if (ios /= 0) then
                    call fail('not a number: "' // text // '"')
                    return
                end if
                call set(obj, f%name, rv, st)
                if (st == META_TYPE_MISMATCH) call set(obj, f%name, real(rv, real32), st)
            case ('logical')
                call set(obj, f%name, is_true(text), st)
            case ('character')
                call set(obj, f%name, text, st)
            case default
                ! A derived type: read into a copy of the current value, or
                ! into a new object when the component is not allocated, then
                ! set it.
                v = get(obj, f%name, st)
                if (st == META_OK) then
                    allocate(tmp, source=v%scalar)
                else
                    call create(qualified(f), tmp, stat=st)
                    if (st /= META_OK) then
                        call fail('cannot create a ' // f%type_name, SERIAL_UNSUPPORTED)
                        return
                    end if
                end if
                call from_doc(doc, k, tmp, stat, msg)
                if (stat /= SERIAL_OK) return
                call set(obj, f%name, tmp, st)
            end select
        end associate
        if (st /= META_OK) call fail('value of another type, kind or shape')
    contains
        subroutine fail(text, code)
            character(*), intent(in)      :: text
            integer, intent(in), optional :: code

            stat = SERIAL_MISMATCH
            if (present(code)) stat = code
            msg = text
        end subroutine
    end subroutine

    !> Sets the rank-1 component f of obj from the children of node k.
    recursive subroutine read_array(doc, k, obj, f, stat, msg)
        type(document), intent(in)               :: doc
        integer, intent(in)                      :: k
        class(*), intent(inout), target          :: obj
        type(field_info), intent(in)             :: f
        integer, intent(out)                     :: stat
        character(:), allocatable, intent(inout) :: msg
        !private
        class(*), allocatable :: tmp(:), proto
        type(value_ref) :: v
        integer(int64), allocatable :: iv(:)
        real(real64), allocatable :: rv(:)
        logical, allocatable :: lv(:)
        character(:), allocatable :: cv(:)
        integer :: n, j, c, ios, st, w

        stat = SERIAL_OK
        st = META_OK
        n = doc%n(k)%nkids
        select case (f%type_name)
        case ('integer')
            allocate(iv(n))
            do j = 1, n
                read(doc%n(doc%kid(k, j))%text, *, iostat=ios) iv(j)
                if (ios /= 0) then
                    call fail('not an integer: "' // doc%n(doc%kid(k, j))%text // '"')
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
                read(doc%n(doc%kid(k, j))%text, *, iostat=ios) rv(j)
                if (ios /= 0) then
                    call fail('not a number: "' // doc%n(doc%kid(k, j))%text // '"')
                    return
                end if
            end do
            call set(obj, f%name, rv, st)
            if (st == META_TYPE_MISMATCH) call set(obj, f%name, real(rv, real32), st)
        case ('logical')
            allocate(lv(n))
            do j = 1, n
                lv(j) = is_true(doc%n(doc%kid(k, j))%text)
            end do
            call set(obj, f%name, lv, st)
        case ('character')
            w = 0
            do j = 1, n
                w = max(w, len(doc%n(doc%kid(k, j))%text))
            end do
            allocate(character(w) :: cv(n))
            do j = 1, n
                cv(j) = doc%n(doc%kid(k, j))%text
            end do
            call set(obj, f%name, cv, st)
        case default
            ! An array of a derived type: as for a scalar, through a copy of
            ! the current elements when they are as many as the document
            ! gives; else, for an allocatable array, through n new objects.
            v = get(obj, f%name, st)
            if (st == META_OK) then
                if (size(v%r1) == n) allocate(tmp, source=v%r1)
            end if
            if (.not. allocated(tmp)) then
                if (iand(f%flags, FIELD_ALLOCATABLE) == 0) then
                    call fail('expected ' // int_text(int(size(v%r1), int64)) // ' elements, got ' // &
                            int_text(int(n, int64)))
                    return
                end if
                call create(qualified(f), proto, stat=st)
                if (st /= META_OK) then
                    call fail('cannot create a ' // f%type_name, SERIAL_UNSUPPORTED)
                    return
                end if
                allocate(tmp(n), source=proto)
            end if
            c = doc%n(k)%first
            do j = 1, n
                call from_doc(doc, c, tmp(j), stat, msg)
                if (stat /= SERIAL_OK) return
                c = doc%n(c)%next
            end do
            call set(obj, f%name, tmp, st)
        end select
        if (st /= META_OK) call fail('value of another type, kind or shape')
    contains
        subroutine fail(text, code)
            character(*), intent(in)      :: text
            integer, intent(in), optional :: code

            stat = SERIAL_MISMATCH
            if (present(code)) stat = code
            msg = text
        end subroutine
    end subroutine

    !> The type of field f as module::type, for create(); its plain name when
    !> the module is not known.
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
        case ('true', '.true.', 'T', 't', '1')
            is_true = .true.
        case default
            is_true = .false.
        end select
    end function

    function int_text(i) result(s)
        integer(int64), intent(in) :: i
        character(:), allocatable  :: s
        !private
        character(24) :: buf

        write(buf, '(i0)') i
        s = trim(buf)
    end function

    !> A real as a JSON number: the fewest significant digits that read back
    !> to the same value (59.99, not 59.990000000000002), without trailing
    !> zeros.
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
