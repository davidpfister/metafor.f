module test_polymorphism

    type :: parent
    contains
        procedure :: do_work
    end type

    type, extends(parent) :: child
    contains
        procedure :: do_work
    end type

contains

    subroutine do_work(this)
        class(parent), intent(inout) :: this
    end subroutine

end module
