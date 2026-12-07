! Example type with various procedures
module example_math
    implicit none

    type :: calculator
        real :: value = 0.0
    contains
        procedure :: add => calc_add
        procedure :: multiply => calc_multiply
        procedure :: get_value => calc_get_value
        procedure :: set_value => calc_set_value
        procedure :: compute => calc_compute
    end type

contains

    subroutine calc_add(this, x)
        class(calculator), intent(inout) :: this
        real, intent(in) :: x
        this%value = this%value + x
    end subroutine

    subroutine calc_multiply(this, x)
        class(calculator), intent(inout) :: this
        real, intent(in) :: x
        this%value = this%value * x
    end subroutine

    function calc_get_value(this) result(val)
        class(calculator), intent(in) :: this
        real :: val
        val = this%value
    end function

    subroutine calc_set_value(this, val)
        class(calculator), intent(inout) :: this
        real, intent(in) :: val
        this%value = val
    end subroutine

    function calc_compute(this, x, y, operation) result(res)
        class(calculator), intent(inout) :: this
        real, intent(in) :: x, y
        character(len=*), intent(in) :: operation
        real :: res

        select case (trim(operation))
        case ('add')
            res = x + y
        case ('multiply')
            res = x * y
        case ('divide')
            if (y /= 0.0) then
                res = x / y
            else
                res = 0.0
            end if
        case default
            res = 0.0
        end select

        this%value = res
    end function

end module
