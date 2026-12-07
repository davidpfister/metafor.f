! User code for the runtime tests: a type name of the maximum length (63),
! for which generated identifiers are shortened with a hash.
module long_names
    implicit none
    private
    public :: a_derived_type_whose_name_takes_all_sixty_three_characters_okay
    type :: a_derived_type_whose_name_takes_all_sixty_three_characters_okay
        integer :: n = 63
    end type
end module
