! C interoperability (Fortran 2003/2018).
module interop
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_char, c_ptr, c_null_ptr, c_funptr
    implicit none

    enum, bind(c)
        enumerator :: red = 1, green, blue = 10
        enumerator yellow
    end enum

    type, bind(c) :: vec3_t
        real(c_double) :: x, y, z
    end type vec3_t

    type, bind(c) :: handle_t
        type(c_ptr) :: ptr = c_null_ptr
        type(c_funptr) :: callback
        integer(c_int) :: flags
    end type handle_t

    integer(c_int), bind(c, name="g_counter") :: counter
    real(c_double), bind(c) :: scale_factor
    integer(c_int) :: shared_a, shared_b
    common /shared/ shared_a, shared_b
    bind(c, name="c_shared") :: /shared/

    interface
        function c_strlen(s) result(n) bind(c, name="strlen")
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: s(*)
            integer(c_int) :: n
        end function c_strlen

        subroutine c_free(p) bind(c, name='free')
            import, only: c_ptr
            type(c_ptr), value :: p
        end subroutine c_free

        subroutine c_sort(base, n) bind(c)
            import :: c_ptr, c_int
            type(*), dimension(..), intent(inout) :: base
            integer(c_int), value :: n
        end subroutine c_sort
    end interface

contains

    function norm(v) bind(c, name="vec3_norm") result(r)
        type(vec3_t), intent(in) :: v
        real(c_double) :: r
        r = sqrt(v%x**2 + v%y**2 + v%z**2)
    end function norm

    subroutine notify() bind(c)
        counter = counter + 1
    end subroutine notify

end module interop
