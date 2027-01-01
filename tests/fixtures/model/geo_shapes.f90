! Cross-file model test, 3/3: extensions across modules, a USE rename that
! hides a name, and a submodule using its host's types.
module geo_shapes
    use geo_api
    use iso_c_binding, only: c_ptr
    implicit none

    integer, parameter :: wp = kind(1.0d0)

    type, extends(base_shape) :: circle_t
        real(wp) :: radius = 1
        type(point_t) :: focus
        class(base_shape), pointer :: link => null()
        type(c_ptr) :: handle
    contains
        procedure :: area_of => circle_area
        procedure :: describe => circle_describe
    end type circle_t

    type, extends(circle_t) :: ring_t
        real(wp) :: inner = 0.5
    contains
        procedure :: area_of => ring_area
        final :: ring_final
    end type ring_t

    interface
        module subroutine scale(c, f)
            class(circle_t), intent(inout) :: c
            real(wp), intent(in) :: f
        end subroutine scale
    end interface

contains

    pure function circle_area(self) result(a)
        class(circle_t), intent(in) :: self
        real(wp) :: a
        a = 3.14159_wp*self%radius**2
    end function circle_area

    subroutine circle_describe(self)
        class(circle_t), intent(in) :: self
        print *, self%radius
    end subroutine circle_describe

    pure function ring_area(self) result(a)
        class(ring_t), intent(in) :: self
        real(wp) :: a
        a = 3.14159_wp*(self%radius**2 - self%inner**2)
    end function ring_area

    subroutine ring_final(self)
        type(ring_t), intent(inout) :: self
        self%inner = 0
    end subroutine ring_final

    ! point_t is renamed here, so pt is a point_t but "point_t" is unknown.
    subroutine renamed(p)
        use geo_base, only: pt => point_t
        type(pt), intent(in) :: p
        print *, p%x
    end subroutine renamed

    ! The result is a point_t under its local name.
    function renamed_result() result(r)
        use geo_base, only: pt => point_t
        type(pt) :: r
        r%x = 1
    end function renamed_result

end module geo_shapes

submodule (geo_shapes) geo_shapes_impl
    implicit none
    type :: scale_log_t
        type(ring_t) :: last
    end type scale_log_t
contains
    module procedure scale
        c%radius = c%radius*f
    end procedure scale
end submodule geo_shapes_impl
