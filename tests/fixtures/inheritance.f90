module test_inheritance

    type :: base
        integer :: id
    contains
        procedure :: get_id
    end type

    type, extends(base) :: child
        real :: value
    contains
        procedure :: get_value
    end type

    type, extends(child) :: grandchild
        logical :: flag
    end type

contains

    subroutine get_id(this)
        class(base), intent(inout) :: this
    end subroutine

    subroutine get_value(this)
        class(child), intent(inout) :: this
    end subroutine

end module
