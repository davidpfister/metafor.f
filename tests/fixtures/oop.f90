! Object-oriented features (Fortran 2003/2008).
module oop
    implicit none
    private
    public :: shape_t, circle_t, node_t, counter_t, operator(.area.)

    type, abstract :: shape_t
        character(len=:), allocatable :: label
    contains
        procedure(area_iface), deferred, pass(self) :: area
        procedure, non_overridable :: describe => shape_describe
        generic :: operator(.area.) => area
    end type shape_t

    abstract interface
        pure function area_iface(self) result(a)
            import :: shape_t
            class(shape_t), intent(in) :: self
            real :: a
        end function area_iface
    end interface

    type, extends(shape_t) :: circle_t
        real :: radius = 1.0
    contains
        procedure :: area => circle_area
        procedure, private :: scale
        final :: circle_final
    end type circle_t

    type :: node_t
        class(*), allocatable :: value
        type(node_t), pointer :: next => null()
        procedure(visit_iface), pointer, nopass :: visit => null()
        procedure(node_method), pointer, pass(self) :: method => null()
    end type node_t

    type :: counter_t
        private
        integer :: count = 0
        integer, public :: limit = 10
    contains
        private
        procedure, public :: increment
        procedure :: reset
        generic, public :: assignment(=) => assign_int
        procedure :: assign_int
        generic :: write(formatted) => write_counter
        procedure :: write_counter
    end type counter_t

    abstract interface
        subroutine visit_iface(x)
            class(*), intent(in) :: x
        end subroutine visit_iface

        subroutine node_method(self)
            import
            class(node_t), intent(inout) :: self
        end subroutine node_method
    end interface

    interface operator(.area.)
        module procedure circle_area
    end interface

contains

    subroutine shape_describe(self)
        class(shape_t), intent(in) :: self
        print *, self%label
    end subroutine shape_describe

    pure function circle_area(self) result(a)
        class(circle_t), intent(in) :: self
        real :: a
        a = 3.14159*self%radius**2
    end function circle_area

    subroutine scale(self, f)
        class(circle_t), intent(inout) :: self
        real, intent(in) :: f
        self%radius = self%radius*f
    end subroutine scale

    subroutine circle_final(self)
        type(circle_t), intent(inout) :: self
        self%radius = 0
    end subroutine circle_final

    subroutine increment(self)
        class(counter_t), intent(inout) :: self
        self%count = self%count + 1
    end subroutine increment

    subroutine reset(self)
        class(counter_t), intent(inout) :: self
        self%count = 0
    end subroutine reset

    subroutine assign_int(self, n)
        class(counter_t), intent(inout) :: self
        integer, intent(in) :: n
        self%count = n
    end subroutine assign_int

    subroutine write_counter(dtv, unit, iotype, v_list, iostat, iomsg)
        class(counter_t), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write (unit, '(i0)', iostat=iostat, iomsg=iomsg) dtv%count
    end subroutine write_counter

    function make_shape() result(s)
        class(shape_t), allocatable :: s
        allocate (circle_t :: s)
    end function make_shape

end module oop
