! User code for the runtime tests: inheritance over two levels from an
! abstract type, overridden and inherited bindings, a private component, and
! bindings with arguments of several kinds: scalars, outputs, an optional
! character, a polymorphic derived type, an array, a generic binding whose
! specifics are private, assumed-rank, POINTER and ALLOCATABLE dummies, and
! array, pointer and character function results; a custom constructor
! (a generic interface named after the type) with three specifics.
module shapes
    use, intrinsic :: iso_fortran_env, only: &
            dp => real64
    implicit none
    private
    public :: shape_t, circle_t, ring_t, dp

    type, abstract :: shape_t
        character(len=:), allocatable :: label
        real(dp) :: center(2) = 0
    contains
        procedure(area_iface), deferred :: area
        procedure :: describe
        procedure :: move
        procedure :: get_center
        procedure :: set_label
        procedure :: distance
        procedure :: contains_point
        procedure :: count_items
        procedure :: offset
        procedure :: zero_view
        procedure :: total
        procedure :: get_corners
        procedure :: center_copy
        procedure :: center_view
        procedure :: title
    end type

    abstract interface
        pure function area_iface(self) result(a)
            import :: shape_t, dp
            implicit none
            class(shape_t), intent(in) :: self
            real(dp) :: a
        end function
    end interface

    type, extends(shape_t) :: circle_t
        real(dp) :: radius = 1
        integer, private :: secret = 7
    contains
        procedure :: area => circle_area
        procedure :: grow
        procedure, private :: scale_real, scale_int
        generic :: scale => scale_real, scale_int
    end type

    !> The custom constructor of circle_t, chosen by the arguments.
    interface circle_t
        module procedure new_circle, new_circle_int, new_circle_at
    end interface

    type, extends(circle_t) :: ring_t
        real(dp) :: inner = 0.5_dp
    contains
        procedure :: area => ring_area
    end type

contains

    subroutine describe(self)
        class(shape_t), intent(inout) :: self
        self%label = 'described'
    end subroutine

    subroutine move(self, dx, dy)
        class(shape_t), intent(inout) :: self
        real(dp), intent(in) :: dx, dy
        self%center = self%center + [dx, dy]
    end subroutine

    subroutine get_center(self, x, y)
        class(shape_t), intent(in) :: self
        real(dp), intent(out) :: x, y
        x = self%center(1)
        y = self%center(2)
    end subroutine

    subroutine set_label(self, text, suffix)
        class(shape_t), intent(inout) :: self
        character(*), intent(in) :: text
        character(*), intent(in), optional :: suffix
        self%label = text
        if (present(suffix)) self%label = text // suffix
    end subroutine

    function distance(self, other) result(d)
        class(shape_t), intent(in) :: self, other
        real(dp) :: d
        d = norm2(self%center - other%center)
    end function

    function contains_point(self, p) result(yes)
        class(shape_t), intent(in) :: self
        real(dp), intent(in) :: p(:)
        logical :: yes
        yes = norm2(p - self%center) <= sqrt(self%area() / 3)
    end function

    !> CLASS(*), assumed rank.
    function count_items(self, items) result(n)
        class(shape_t), intent(in) :: self
        class(*), intent(in) :: items(..)
        integer :: n
        n = size(items)
    end function

    !> Assumed rank, an output: adds center(1) to every element.
    subroutine offset(self, v)
        class(shape_t), intent(in) :: self
        real(dp), intent(inout) :: v(..)
        ! LFortran 0.71 cannot add to v itself in a RANK block
        select rank (v)
        rank(0)
            call add(v)
        rank(1)
            call add(v)
        rank(2)
            call add_columns(v)
        end select
    contains
        elemental subroutine add(e)
            real(dp), intent(inout) :: e

            e = e + self%center(1)
        end subroutine

        subroutine add_columns(e)
            real(dp), intent(inout) :: e(:, :)

            e = e + self%center(1)
        end subroutine
    end subroutine

    !> A POINTER, INTENT(IN) dummy: its target is the argument itself.
    subroutine zero_view(self, p)
        class(shape_t), intent(in) :: self
        real(dp), pointer, intent(in) :: p(:)
        !private
        real(dp), pointer :: view(:)
        view => p  ! LFortran 0.71 takes p = 0 for a change of p itself
        if (associated(view)) view = 0
    end subroutine

    !> An ALLOCATABLE, INTENT(IN) dummy.
    function total(self, v) result(t)
        class(shape_t), intent(in) :: self
        real(dp), allocatable, intent(in) :: v(:)
        real(dp) :: t
        t = 0
        if (allocated(v)) t = sum(v)
    end function

    !> An ALLOCATABLE dummy it changes: not callable by name.
    subroutine get_corners(self, pts)
        class(shape_t), intent(in) :: self
        real(dp), allocatable, intent(out) :: pts(:, :)
        allocate(pts(2, 1))
        pts(:, 1) = self%center
    end subroutine

    !> An array result.
    function center_copy(self) result(c)
        class(shape_t), intent(in) :: self
        real(dp) :: c(2)
        c = self%center
    end function

    !> A POINTER result.
    function center_view(self) result(p)
        class(shape_t), intent(in), target :: self
        real(dp), pointer :: p(:)
        p => self%center
    end function

    !> A deferred-length character result.
    function title(self) result(t)
        class(shape_t), intent(in) :: self
        character(:), allocatable :: t
        t = 'shape'
        if (allocated(self%label)) t = self%label
    end function

    function new_circle(radius) result(c)
        real(dp), intent(in) :: radius
        type(circle_t) :: c
        c%radius = radius
        c%label = 'made'
    end function

    function new_circle_int(radius) result(c)
        integer, intent(in) :: radius
        type(circle_t) :: c
        c%radius = radius
        c%label = 'made from an integer'
    end function

    function new_circle_at(radius, center) result(c)
        real(dp), intent(in) :: radius
        real(dp), intent(in) :: center(2)
        type(circle_t) :: c
        c%radius = radius
        c%center = center
        c%label = 'made at a point'
    end function

    subroutine scale_real(self, factor)
        class(circle_t), intent(inout) :: self
        real(dp), intent(in) :: factor
        self%radius = factor * self%radius
    end subroutine

    subroutine scale_int(self, factor)
        class(circle_t), intent(inout) :: self
        integer, intent(in) :: factor
        self%radius = factor * self%radius
    end subroutine

    pure function circle_area(self) result(a)
        class(circle_t), intent(in) :: self
        real(dp) :: a
        a = 3 * self%radius**2
    end function

    subroutine grow(self)
        class(circle_t), intent(inout) :: self
        self%radius = 2 * self%radius
    end subroutine

    pure function ring_area(self) result(a)
        class(ring_t), intent(in) :: self
        real(dp) :: a
        a = 3 * (self%radius**2 - self%inner**2)
    end function

end module
