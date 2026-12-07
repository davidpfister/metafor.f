! Generic interfaces, operators, assignment, defined I/O, IMPORT forms.
module interfaces
    implicit none
    private
    public :: vector_t, swap, operator(+), operator(.dot.), assignment(=), write(formatted), norm2d

    type :: vector_t
        real :: x = 0, y = 0
    end type vector_t

    interface swap
        module procedure swap_int, swap_real
    end interface swap

    interface operator(+)
        module procedure add_vectors
    end interface

    interface operator(.dot.)
        procedure :: dot_vectors
    end interface operator(.dot.)

    interface assignment(=)
        module procedure assign_real
    end interface

    interface write(formatted)
        module procedure write_vector
    end interface

    interface
        subroutine apply(f, x)
            import, none
            interface
                pure real function f(t)
                    real, intent(in) :: t
                end function f
            end interface
            real, intent(inout) :: x
        end subroutine apply

        function make(n) result(v)
            import :: vector_t
            integer, intent(in) :: n
            type(vector_t) :: v(n)
        end function make
    end interface

    generic :: norm2d => norm_vector, norm_xy
    generic, public :: length => norm_vector

contains

    elemental subroutine swap_int(a, b)
        integer, intent(inout) :: a, b
        integer :: t
        t = a; a = b; b = t
    end subroutine swap_int

    elemental subroutine swap_real(a, b)
        real, intent(inout) :: a, b
        real :: t
        t = a; a = b; b = t
    end subroutine swap_real

    pure type(vector_t) function add_vectors(a, b)
        type(vector_t), intent(in) :: a, b
        add_vectors = vector_t(a%x + b%x, a%y + b%y)
    end function add_vectors

    pure real function dot_vectors(a, b)
        type(vector_t), intent(in) :: a, b
        dot_vectors = a%x*b%x + a%y*b%y
    end function dot_vectors

    subroutine assign_real(v, r)
        type(vector_t), intent(out) :: v
        real, intent(in) :: r
        v = vector_t(r, r)
    end subroutine assign_real

    subroutine write_vector(dtv, unit, iotype, v_list, iostat, iomsg)
        class(vector_t), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write (unit, *, iostat=iostat, iomsg=iomsg) dtv%x, dtv%y
    end subroutine write_vector

    real function norm_vector(v)
        type(vector_t), intent(in) :: v
        norm_vector = sqrt(v%x**2 + v%y**2)
    end function norm_vector

    real function norm_xy(x, y)
        real, intent(in) :: x, y
        norm_xy = sqrt(x**2 + y**2)
    end function norm_xy

end module interfaces
