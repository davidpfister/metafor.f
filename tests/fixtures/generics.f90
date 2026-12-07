module test_generics

    type, abstract :: abstract_type
    contains
        procedure(do_something), deferred :: action
    end type

    abstract interface
        subroutine do_something(this)
            import :: abstract_type
            class(abstract_type), intent(inout) :: this
        end subroutine
    end interface

end module
