!> Runtime API tests: the metafor module (from the dependency) with the code
!> the generator writes for the user modules of src/user (src/generated).
module test_runtime_helpers
    use metafor, only: binding_info, value_ref, get, META_OK
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private
    public :: as_real, as_reals, as_logical, i_of, find_binding_index
    public :: real_of, sum_of, text_of, has_value, listed, text_in, use_stack

contains

    !> A real or integer scalar as real(real64); huge() for anything else.
    real(real64) function as_real(x)
        class(*), intent(in) :: x

        select type (x)
        type is (real)
            as_real = x
        type is (real(real64))
            as_real = x
        type is (integer)
            as_real = x
        class default
            as_real = huge(1.0_real64)
        end select
    end function

    !> The sum of a real(real64) array, huge otherwise.
    real(real64) function as_reals(v) result(t)
        class(*), intent(in) :: v(:)

        select type (v)
        type is (real(real64))
            t = sum(v)
        class default
            t = huge(1.0_real64)
        end select
    end function

    !> A logical scalar; .false. for anything else (or nothing).
    logical function as_logical(v) result(l)
        class(*), intent(in) :: v

        l = .false.
        select type (v)
        type is (logical)
            l = v
        end select
    end function

    !> Component name of obj as real(real64) (see as_real).
    real(real64) function real_of(obj, name)
        class(*), intent(in), target :: obj
        character(*), intent(in)     :: name
        !private
        type(value_ref) :: v

        v = get(obj, name)
        real_of = as_real(v%scalar)
    end function

    !> The sum of the rank-1 real(real64) component name of obj.
    real(real64) function sum_of(obj, name)
        class(*), intent(in), target :: obj
        character(*), intent(in)     :: name
        !private
        type(value_ref) :: v

        v = get(obj, name)
        sum_of = as_reals(v%r1)
    end function

    !> The character component name of obj; '?' for anything else.
    function text_of(obj, name) result(t)
        class(*), intent(in), target :: obj
        character(*), intent(in)     :: name
        character(:), allocatable    :: t
        !private
        type(value_ref) :: v
        integer :: st

        t = '?'
        v = get(obj, name, st)
        if (st /= META_OK) return
        select type (x => v%scalar)
        type is (character(*))
            t = x
        end select
    end function

    !> Whether component name of obj is defined (allocated, associated).
    logical function has_value(obj, name)
        class(*), intent(in), target :: obj
        character(*), intent(in)     :: name
        !private
        type(value_ref) :: v
        integer :: st

        v = get(obj, name, st)
        has_value = st == META_OK
    end function

    integer function i_of(k)
        integer, intent(in) :: k

        i_of = k
    end function

    integer function find_binding_index(b, name) result(k)
        type(binding_info), intent(in) :: b(:)
        character(*), intent(in)       :: name

        do k = 1, size(b)
            if (b(k)%name == name) return
        end do
        k = 1
    end function

    !> The text of a character scalar, '?' for anything else.
    function text_in(x) result(t)
        class(*), intent(in)      :: x
        character(:), allocatable :: t

        t = '?'
        select type (x)
        type is (character(*))
            t = x
        end select
    end function

    !> Writes over the stack that previous calls have used.
    recursive subroutine use_stack(depth)
        integer, intent(in) :: depth
        !private
        integer :: junk(400), k

        do k = 1, size(junk)
            junk(k) = -7 * k
        end do
        if (depth > 0) call use_stack(depth - 1)
        if (junk(depth + 1) > 0) print *, junk
    end subroutine

    !> The elements of a character array value, each between brackets, taken
    !> with at.
    function listed(v) result(t)
        type(value_ref), intent(in) :: v
        character(:), allocatable :: t
        !private
        integer :: i, j

        t = ''
        select case (v%rank)
        case (1)
            do i = lbound(v%r1, 1), ubound(v%r1, 1)
                call append(v%at(i))
            end do
        case (2)
            do j = 1, size(v%r2, 2)
                do i = 1, size(v%r2, 1)
                    call append(v%at([i, j]))
                end do
            end do
        end select
    contains
        subroutine append(x)
            class(*), intent(in) :: x

            select type (x)
            type is (character(*))
                t = t // '[' // x // ']'
            class default
                t = t // '[?]'
            end select
        end subroutine
    end function

end module

#include <assertion.inc>
TESTPROGRAM(test_runtime)
    block
        use metafor
        use test_basic_types
        use shapes
        use long_names
        use strings, only: strings_t
        use test_runtime_helpers

        logical :: ok

        ! The first milestone: list the components of simple_type7.
        TEST('milestone')
            type(simple_type7), target :: x
            type(field_info), allocatable :: f(:)
            integer :: i
            x%sp%a = 1
            x%sp%b = 2
            x%a = 'hello'
            f = fields(x)
            print '(a)', 'components of ' // qualified_type_name(x) // ':'
            do i = 1, size(f)
                print '(4x,a,t48,a)', f(i)%declaration, value_text(get(x, f(i)%name))
            end do
            EXPECT_EQ(size(f), 2)                                   ! simple_type7 has two components
            ! sp is a rank-2 array of simple_type
            EXPECT_STREQ(f(1)%name, 'sp')
            EXPECT_EQ(f(1)%rank, 2)
            EXPECT_STREQ(f(1)%type_name, 'simple_type')
            ! values of the components
            EXPECT_STREQ(value_text(get(x, 'sp')), 'simple_type(2,5)')
            EXPECT_STREQ(value_text(get(x, 'a')), 'hello')
        END_TEST

        TEST('types')
            type(simple_type) :: s
            type(simple_type2) :: s2
            type(visibility_type) :: vis
            type(circle_t) :: c
            class(*), allocatable :: u
            ! name of a reflected type
            EXPECT_STREQ(type_name(s), 'simple_type')
            EXPECT_STREQ(qualified_type_name(s), 'test_basic_types::simple_type')
            ! names of intrinsic types
            EXPECT_STREQ(type_name(1), 'integer')
            EXPECT_STREQ(type_name(1.0_real64), 'real')
            EXPECT_STREQ(type_name('x'), 'character')
            ! the dynamic type of a CLASS(*) object
            allocate(u, source=c)
            EXPECT_STREQ(type_name(u), 'circle_t')
            ! find_type by qualified or plain name, any case
            EXPECT_TRUE(associated(find_type('shapes::shape_t')))
            EXPECT_TRUE(associated(find_type('SIMPLE_TYPE4')))
            EXPECT_EQ(size(registered_types()), 14)                 ! 14 types registered
            ! private components are not reflected
            EXPECT_EQ(field_count(s2), 0)
            EXPECT_EQ(field_count(vis), 0)
        END_TEST

        TEST('get')
            type(simple_type), target :: s
            type(simple_type5), target :: m
            type(simple_type8), target :: p
            type(value_ref) :: v
            integer, target :: n
            integer :: stat
            s = simple_type(3, 4.5)
            ! a real component
            v = get(s, 'b')
            EXPECT_TRUE(v%defined)
            EXPECT_EQ(v%rank, 0)
            EXPECT_EQ(as_real(v%scalar), 4.5_real64)
            ! the value points into the object
            select type (b => v%scalar)
            type is (real)
                b = 9
            end select
            EXPECT_EQ(s%b, 9)
            ! by index
            v = get(s, 1)
            EXPECT_STREQ(value_text(v), '3')
            ! an unallocated component is not defined
            v = get(m, 'a', stat)
            EXPECT_FALSE(v%defined)
            EXPECT_EQ(stat, META_NOT_DEFINED)
            ! an allocatable array, and its text
            allocate(m%a(3, 4))
            m%a = 1
            v = get(m, 'a')
            EXPECT_TRUE(v%defined)
            EXPECT_EQ(v%rank, 2)
            EXPECT_TRUE(all(shape(v%r2) == [3, 4]))
            EXPECT_STREQ(value_text(v), 'real(3,4)')
            ! a disassociated pointer is not defined (simple_type8's pointers have
            ! no default initialization: their status is undefined until nullified)
            nullify(p%d)
            v = get(p, 'd', stat)
            EXPECT_EQ(stat, META_NOT_DEFINED)
            ! pointer components give their target
            n = 42
            p%d => n
            p%b => n
            EXPECT_STREQ(value_text(get(p, 'd')), '42')
            EXPECT_STREQ(value_text(get(p, 'b')), '42')
        END_TEST

        TEST('set')
            type(simple_type), target :: s
            type(simple_type6), target :: a
            type(simple_type7), target :: x
            type(simple_type8), target :: p
            integer :: stat, k
            ! integer and real components
            call set(s, 'a', 5)
            call set(s, 'b', 1.5)
            EXPECT_EQ(s%a, 5)
            EXPECT_EQ(s%b, 1.5)
            ! an allocatable array is allocated by assignment
            call set(a, 'a', [1.0_real64, 2.0_real64, 3.0_real64])
            EXPECT_TRUE(allocated(a%a))
            EXPECT_EQ(size(a%a), 3)
            ! a deferred-length character component
            call set(x, 'a', 'text')
            EXPECT_STREQ(x%a, 'text')
            ! an array of a derived type
            call set(x, 'sp', reshape([(simple_type(i_of(k), 0.0), k = 1, 10)], [2, 5]))
            EXPECT_EQ(x%sp(2, 5)%a, 10)
            ! a value of another type is refused
            call set(s, 'a', 1.0, stat)
            EXPECT_EQ(stat, META_TYPE_MISMATCH)
            EXPECT_EQ(s%a, 5)
            ! a value of another rank is refused
            call set(a, 'a', 1.0_real64, stat)
            EXPECT_EQ(stat, META_TYPE_MISMATCH)
            ! a pointer component cannot be set
            call set(p, 'b', 1, stat)
            EXPECT_EQ(stat, META_NOT_SETTABLE)
        END_TEST

        TEST('inheritance')
            type(ring_t), target :: r
            type(circle_t) :: c
            character(:), allocatable :: names(:)
            class(type_descriptor), pointer :: d
            ! ring_t has 4 public components (one is private), inherited ones first
            names = field_names(r)
            EXPECT_EQ(size(names), 4)
            if (size(names) == 4) then
                EXPECT_STREQ(names(1), 'label')
                EXPECT_STREQ(names(3), 'radius')
                EXPECT_STREQ(names(4), 'inner')
            end if
            ! extends_type
            EXPECT_TRUE(extends_type(r, 'shape_t'))
            EXPECT_TRUE(extends_type(r, 'shapes::circle_t'))
            EXPECT_TRUE(extends_type(r, 'ring_t'))
            EXPECT_FALSE(extends_type(c, 'ring_t'))
            ! set an inherited component
            call set(r, 'radius', 3.0_dp)
            EXPECT_EQ(r%radius, 3)
            ! the abstract parent is described
            ! (through a pointer: a component of a function result is not standard)
            d => find_type('shape_t')
            EXPECT_TRUE(d%abstract)
        END_TEST

        TEST('bindings')
            type(circle_t), target :: c
            type(ring_t), target :: r
            class(shape_t), allocatable, target :: s
            integer :: stat
            class(*), allocatable :: a
            ! invoke an inherited subroutine binding
            call invoke(c, 'describe')
            EXPECT_STREQ(c%label, 'described')
            ! invoke a subroutine binding
            call invoke(c, 'grow')
            EXPECT_EQ(c%radius, 2)
            ! evaluate a function binding
            call evaluate(c, 'area', a)
            EXPECT_EQ(as_real(a), 12)
            ! the override of the dynamic type
            r%radius = 2
            r%inner = 1
            call evaluate(r, 'area', a)
            EXPECT_EQ(as_real(a), 9)
            ! through a CLASS(shape_t) object
            allocate(s, source=r)
            call invoke(s, 'grow')
            call evaluate(s, 'area', a)
            EXPECT_EQ(as_real(a), 45)
            ! invoke does not call a function
            call invoke(c, 'area', stat=stat)
            EXPECT_EQ(stat, META_NOT_CALLABLE)
            ! binding names of circle_t (private specifics left out)
            EXPECT_EQ(size(binding_names(c)), 17)
        END_TEST

        ! Bindings called with arguments: resolved by type, kind and rank in
        ! the generated code.
        TEST('binding arguments')
            type(circle_t), target :: c
            type(ring_t), target :: r
            class(shape_t), allocatable, target :: s
            type(binding_info), allocatable :: b(:)
            real(dp) :: x, y
            integer :: stat, k
            class(*), allocatable :: a
            ! two scalars (an inherited binding)
            call invoke(c, 'move', 1.0_dp, 2.0_dp)
            EXPECT_TRUE(all(c%center == [1, 2]))
            ! outputs (intent(out) dummies)
            x = 0
            y = 0
            call invoke(c, 'get_center', x, y)
            EXPECT_EQ(x, 1)
            EXPECT_EQ(y, 2)
            ! an optional argument left out, then given
            call invoke(c, 'set_label', 'disk')
            EXPECT_STREQ(c%label, 'disk')
            call invoke(c, 'set_label', 'disk', ' #1')
            EXPECT_STREQ(c%label, 'disk #1')
            ! generic binding, real then integer specific (private)
            call invoke(c, 'scale', 2.0_dp)
            EXPECT_EQ(c%radius, 2)
            call invoke(c, 'scale', 3)
            EXPECT_EQ(c%radius, 6)
            ! a CLASS(shape_t) argument
            r%center = [4, 6]
            r%inner = 1
            call evaluate(c, 'distance', a, r)
            EXPECT_EQ(as_real(a), 5)
            ! through a CLASS(shape_t) object
            allocate(s, source=r)
            call invoke(s, 'scale', 2)
            call evaluate(s, 'area', a)
            EXPECT_EQ(as_real(a), 9)
            ! an array
            call evaluate(c, 'contains_point', a, [3.0_dp, 2.0_dp])
            EXPECT_TRUE(as_logical(a))
            call evaluate(c, 'contains_point', a, [8.0_dp, 2.0_dp])
            EXPECT_FALSE(as_logical(a))

            ! another kind is refused
            call invoke(c, 'move', 1.0, 2.0, stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)
            EXPECT_TRUE(all(c%center == [1, 2]))
            ! too few, too many
            call invoke(c, 'move', 1.0_dp, stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)
            call invoke(c, 'grow', 1, stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)
            ! a gap in the arguments
            call invoke(c, 'move', a1=1.0_dp, a3=2.0_dp, stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)
            ! no specific matches
            call invoke(c, 'scale', 'twice', stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)
            EXPECT_EQ(c%radius, 6)
            ! another rank is refused
            call evaluate(c, 'contains_point', a, 1.0_dp, stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)
            EXPECT_FALSE(allocated(a))

            ! binding_info counts (optional), and of a generic binding
            b = bindings(c)
            k = find_binding_index(b, 'set_label')
            EXPECT_EQ(b(k)%min_args, 1)
            EXPECT_EQ(b(k)%max_args, 2)
            k = find_binding_index(b, 'scale')
            EXPECT_TRUE(b(k)%generic)
            EXPECT_TRUE(b(k)%callable)
        END_TEST

        ! Assumed-rank, POINTER and ALLOCATABLE dummies; array, pointer and
        ! character results.
        TEST('dummy attributes and results')
            type(circle_t), target :: c
            class(*), allocatable :: a, arr(:)
            real(dp) :: x, v1(3), v2(2, 2)
            real(dp), allocatable :: va(:)
            integer :: stat
            c%center = [10, 20]

            ! assumed rank, CLASS(*): a scalar, a rank-2 array
            call evaluate(c, 'count_items', a, 7)
            EXPECT_EQ(as_real(a), 1)
            call evaluate(c, 'count_items', a, v2)
            EXPECT_EQ(as_real(a), 4)
            ! assumed rank, typed, outputs of ranks 0, 1 and 2
            x = 1
            v1 = [1, 2, 3]
            v2 = 0
            call invoke(c, 'offset', x)
            call invoke(c, 'offset', v1)
            call invoke(c, 'offset', v2)
            EXPECT_EQ(x, 11)
            EXPECT_TRUE(all(v1 == [11, 12, 13]))
            EXPECT_TRUE(all(v2 == 10))
            ! assumed rank, an array section
            call invoke(c, 'offset', v1(1:3:2))
            EXPECT_TRUE(all(v1 == [21, 12, 23]))

            ! POINTER, INTENT(IN): the target is the argument
            call invoke(c, 'zero_view', v1)
            EXPECT_TRUE(all(v1 == 0))
            ! ALLOCATABLE, INTENT(IN): a copy, of any array
            va = [1, 2, 3]
            call evaluate(c, 'total', a, va)
            EXPECT_EQ(as_real(a), 6)
            call evaluate(c, 'total', a, [4.0_dp, 5.0_dp])
            EXPECT_EQ(as_real(a), 9)
            ! ALLOCATABLE, INTENT(OUT): not callable
            call invoke(c, 'get_corners', v2, stat=stat)
            EXPECT_EQ(stat, META_NOT_CALLABLE)

            ! an array result; a POINTER result (copied)
            call evaluate(c, 'center_copy', arr)
            EXPECT_EQ(as_reals(arr), 30)
            call evaluate(c, 'center_view', arr)
            EXPECT_EQ(as_reals(arr), 30)
            ! a scalar variable for an array result
            call evaluate(c, 'center_copy', a, stat=stat)
            EXPECT_EQ(stat, META_BAD_RESULT)
            EXPECT_FALSE(allocated(a))
            ! an array variable for a scalar result
            call evaluate(c, 'area', arr, stat=stat)
            EXPECT_EQ(stat, META_BAD_RESULT)
            ! a deferred-length character
            c%label = 'disk'
            call evaluate(c, 'title', a)
            ok = .false.
            select type (a)
            type is (character(*))
                ok = a == 'disk'
            end select
            EXPECT_TRUE(ok)
        END_TEST

        TEST('long names')
            type(a_derived_type_whose_name_takes_all_sixty_three_characters_okay), target :: x
            ! a 63-character type name, and its component
            EXPECT_STREQ(type_name(x), 'a_derived_type_whose_name_takes_all_sixty_three_characters_okay')
            EXPECT_STREQ(value_text(get(x, 'n')), '63')
        END_TEST

        TEST('create')
            class(*), allocatable :: obj
            class(type_descriptor), pointer :: d
            type(simple_type7) :: s7
            type(field_info), allocatable :: f(:)
            integer :: stat
            ! a field names the module of its derived type, for create
            f = fields(s7)
            EXPECT_STREQ(f(1)%type_name, 'simple_type')
            EXPECT_STREQ(f(1)%type_module, 'test_basic_types')
            EXPECT_STREQ(f(2)%type_module, '')                    ! character
            call create(f(1)%type_module // '::' // f(1)%type_name, obj)
            EXPECT_STREQ(qualified_type_name(obj), 'test_basic_types::simple_type')
            ! default-initialized, by name and by qualified name
            call create('ring_t', obj)
            EXPECT_STREQ(type_name(obj), 'ring_t')
            EXPECT_EQ(real_of(obj, 'inner'), 0.5)
            call create('SHAPES::Circle_T', obj)
            EXPECT_STREQ(type_name(obj), 'circle_t')
            EXPECT_EQ(real_of(obj, 'radius'), 1)
            EXPECT_FALSE(has_value(obj, 'label'))               ! not allocated
            ! the custom constructor, its specific chosen by type and number
            call create('circle_t', obj, 2.0_dp)
            EXPECT_EQ(real_of(obj, 'radius'), 2)
            EXPECT_TRUE(text_of(obj, 'label') == 'made')
            call create('circle_t', obj, 3)
            EXPECT_EQ(real_of(obj, 'radius'), 3)
            EXPECT_TRUE(text_of(obj, 'label') == 'made from an integer')
            call create('circle_t', obj, 4.0_dp, [1.0_dp, 2.0_dp])
            EXPECT_EQ(real_of(obj, 'radius'), 4)
            EXPECT_EQ(sum_of(obj, 'center'), 3)
            ! the object works as one: a binding called on it
            call invoke(obj, 'grow')
            EXPECT_EQ(real_of(obj, 'radius'), 8)
            ! what the descriptor says
            d => find_type('circle_t')
            EXPECT_TRUE(d%creatable)
            EXPECT_TRUE(allocated(d%constructor))
            if (allocated(d%constructor)) then
                EXPECT_EQ(d%constructor%min_args, 1)
                EXPECT_EQ(d%constructor%max_args, 2)
            end if
            d => find_type('ring_t')
            EXPECT_FALSE(allocated(d%constructor))               ! no constructor of its own
            ! errors
            call create('shape_t', obj, stat=stat)
            EXPECT_EQ(stat, META_NOT_CREATABLE)                   ! abstract
            call create('nope_t', obj, stat=stat)
            EXPECT_EQ(stat, META_UNKNOWN_TYPE)
            call create('circle_t', obj, 'big', stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)                   ! no specific takes a character
            call create('ring_t', obj, 2.0_dp, stat=stat)
            EXPECT_EQ(stat, META_BAD_ARGUMENTS)                   ! ring_t has no constructor
        END_TEST

        ! gfortran loses the length of the elements of character arrays in
        ! several uses of CLASS(*): see value_ref and emit_character_setter.
        TEST('character arrays')
            type(strings_t), target :: s, c
            type(value_ref) :: v
            class(*), allocatable :: res(:)
            character(4), target :: names(3) = [character(4) :: 'p1', 'p22', 'p333']
            character(6), target :: q(2) = [character(6) :: 'q1', 'q22']
            character(:), allocatable :: d(:)
            integer :: stat
            allocate(character(6) :: d(3))
            d(1) = 'red'
            d(2) = 'green'
            d(3) = 'blue'
            ! set, and get element by element
            call set(s, 'fixed', d, stat)
            EXPECT_EQ(stat, META_OK)
            EXPECT_STREQ(listed(get(s, 'fixed')), '[red    ][green  ][blue   ]')
            call set(s, 'deferred', d, stat)
            EXPECT_EQ(stat, META_OK)
            EXPECT_EQ(len(s%deferred), 6)
            EXPECT_STREQ(s%deferred(3), 'blue')
            EXPECT_STREQ(listed(get(s, 'deferred')), '[red   ][green ][blue  ]')
            call set(s, 'static', d, stat)
            EXPECT_STREQ(listed(get(s, 'static')), '[red  ][green][blue ]')
            ! another length, another size, none
            call set(s, 'deferred', [character(9) :: 'a', 'bb'])
            EXPECT_STREQ(listed(get(s, 'deferred')), '[a        ][bb       ]')
            call set(s, 'deferred', character_elements(d, [integer ::]))
            EXPECT_EQ(size(s%deferred), 0)
            ! some elements (not a section: see the warning of set)
            call set(s, 'deferred', character_elements(d, [2, 3]))
            EXPECT_STREQ(listed(get(s, 'deferred')), '[green ][blue  ]')
            call set(s, 'deferred', character_elements(d, [3, 2, 1]))
            EXPECT_STREQ(listed(get(s, 'deferred')), '[blue  ][green ][red   ]')
            call set(s, 'deferred', character_elements(s%deferred, [3, 1]))
            EXPECT_STREQ(listed(get(s, 'deferred')), '[red   ][blue  ]')
            ! another shape is refused by a component of fixed size
            call set(s, 'static', character_elements(d, [1, 2]), stat)
            EXPECT_EQ(stat, META_TYPE_MISMATCH)
            ! rank 2
            call set(s, 'table', reshape([character(4) :: 'a', 'b', 'c', 'd', 'e', 'f'], [2, 3]))
            EXPECT_STREQ(listed(get(s, 'table')), '[a   ][b   ][c   ][d   ][e   ][f   ]')
            call set(s, 'grid', reshape([character(4) :: 'a', 'b', 'c', 'd', 'e', 'f'], [2, 3]))
            EXPECT_STREQ(listed(get(s, 'grid')), '[a   ][b   ][c   ][d   ][e   ][f   ]')
            ! a value given by get: from another object, and from the component itself
            v = get(s, 'fixed')
            call set(c, 'fixed', v%r1)
            call set(c, 'deferred', v%r1)
            call set(c, 'static', v%r1)
            EXPECT_STREQ(listed(get(c, 'fixed')), '[red    ][green  ][blue   ]')
            EXPECT_STREQ(listed(get(c, 'deferred')), '[red    ][green  ][blue   ]')
            EXPECT_STREQ(listed(get(c, 'static')), '[red  ][green][blue ]')
            v = get(c, 'deferred')
            call set(c, 'deferred', v%r1)
            EXPECT_STREQ(listed(get(c, 'deferred')), '[red    ][green  ][blue   ]')
            v = get(s, 'grid')
            call set(c, 'grid', v%r2)
            EXPECT_STREQ(listed(get(c, 'grid')), '[a   ][b   ][c   ][d   ][e   ][f   ]')
            ! arguments
            v = get(s, 'fixed')
            call invoke(s, 'join', d)
            EXPECT_STREQ(s%joined, '[red][green][blue]')
            call invoke(s, 'join', v%r1)
            EXPECT_STREQ(s%joined, '[red][green][blue]')
            call invoke(s, 'join_allocatable', d)
            EXPECT_STREQ(s%joined, '[red][green][blue]')
            call invoke(s, 'join_allocatable', v%r1)
            EXPECT_STREQ(s%joined, '[red][green][blue]')
            ! function results: an array, pointers
            call evaluate(c, 'twice', res, d, stat=stat)
            EXPECT_EQ(stat, META_OK)
            call invoke(s, 'join', res)
            EXPECT_STREQ(s%joined, '[red][green][blue][red][green][blue]')
            s%ptr => names
            EXPECT_STREQ(listed(get(s, 'ptr')), '[p1  ][p22 ][p333]')
            call evaluate(s, 'pointed', res, stat=stat)
            call invoke(s, 'join', res)
            EXPECT_STREQ(s%joined, '[p1][p22][p333]')
            s%deferred_ptr => q
            EXPECT_STREQ(listed(get(s, 'deferred_ptr')), '[q1    ][q22   ]')
            call evaluate(s, 'pointed_deferred', res, stat=stat)
            call invoke(s, 'join', res)
            EXPECT_STREQ(s%joined, '[q1][q22]')
        END_TEST

        ! A function returning a disassociated pointer has no result.
        TEST('null pointer results')
            type(strings_t), target :: s
            class(*), allocatable :: res, list(:)
            character(4), target :: names(2) = [character(4) :: 'p1', 'p22']
            integer :: stat
            call evaluate(s, 'first', res, stat=stat)
            EXPECT_EQ(stat, META_NOT_DEFINED)
            EXPECT_FALSE(allocated(res))
            call evaluate(s, 'pointed', list, stat=stat)
            EXPECT_EQ(stat, META_NOT_DEFINED)
            EXPECT_FALSE(allocated(list))
            call evaluate(s, 'pointed_deferred', list, stat=stat)
            EXPECT_EQ(stat, META_NOT_DEFINED)
            ! associated, they have one
            s%ptr => names
            call evaluate(s, 'first', res, stat=stat)
            EXPECT_EQ(stat, META_OK)
            EXPECT_STREQ(value_text(res), 'p1  ')
            call evaluate(s, 'pointed', list, stat=stat)
            EXPECT_EQ(stat, META_OK)
            EXPECT_EQ(size(list), 2)
            ! a previous result does not stay
            nullify(s%ptr)
            call evaluate(s, 'pointed', list, stat=stat)
            EXPECT_EQ(stat, META_NOT_DEFINED)
            EXPECT_FALSE(allocated(list))
        END_TEST

        TEST('elements of a value')
            type(strings_t), target :: s
            type(simple_type5), target :: m
            type(value_ref) :: v
            class(*), pointer :: e
            ! the subscripts are those of the component
            allocate(m%a(3, 0:3))
            m%a = 0
            m%a(2, 0) = 7
            v = get(m, 'a')
            EXPECT_EQ(as_real(v%at([2, 0])), 7.0_real64)
            allocate(s%fixed(-1:1))
            s%fixed = [character(7) :: 'x', 'y', 'z']
            v = get(s, 'fixed')
            EXPECT_STREQ(listed(v), '[x      ][y      ][z      ]')
            ! an element points into the object
            e => v%at(0)
            select type (e)
            type is (character(*))
                e = 'changed'
            end select
            EXPECT_STREQ(s%fixed(0), 'changed')
            ! null when there is no such element
            EXPECT_FALSE(associated(v%at(2)))
            EXPECT_FALSE(associated(v%at([0, 0])))
            v = get(m, 'a')
            EXPECT_FALSE(associated(v%at(1)))
            EXPECT_FALSE(associated(v%at([4, 0])))
            v = get(s, 'deferred')
            EXPECT_FALSE(associated(v%at(1)))
        END_TEST

        ! A value stays usable as long as the object does: it must not point
        ! into the stack of get or at.
        TEST('values after other calls')
            type(strings_t), target :: s
            type(simple_type), target :: n
            type(value_ref) :: v, w, t
            class(*), pointer :: e, second, x
            s%static = ['one  ', 'two  ', 'three']
            allocate(s%fixed(2))
            s%fixed(1) = 'red'
            s%fixed(2) = 'green'
            allocate(character(6) :: s%deferred(2))
            s%deferred(1) = 'blue'
            s%deferred(2) = 'yellow'
            allocate(s%table(1, 2))
            s%table(1, 1) = 'a'
            s%table(1, 2) = 'b'
            s%joined = 'joined'
            n%a = 5
            v = get(s, 'static')
            w = get(s, 'joined')
            call use_stack(20)
            EXPECT_EQ(size(v%r1), 3)
            EXPECT_STREQ(listed(v), '[one  ][two  ][three]')
            EXPECT_STREQ(text_in(w%scalar), 'joined')
            e => v%at(3)
            second => v%at(2)
            call use_stack(20)
            EXPECT_STREQ(text_in(e), 'three')
            EXPECT_STREQ(text_in(second), 'two  ')
            v = get(s, 'fixed')
            w = get(s, 'deferred')
            t = get(s, 'table')
            e => v%at(2)
            second => w%at(1)
            x => t%at([1, 2])
            call use_stack(20)
            EXPECT_STREQ(text_in(e), 'green  ')
            EXPECT_STREQ(text_in(second), 'blue  ')
            EXPECT_STREQ(text_in(x), 'b   ')
            EXPECT_STREQ(listed(v), '[red    ][green  ]')
            EXPECT_STREQ(listed(w), '[blue  ][yellow]')
            EXPECT_STREQ(listed(t), '[a   ][b   ]')
            v = get(n, 'a')
            call use_stack(20)
            EXPECT_STREQ(value_text(v), '5')
        END_TEST

        TEST('errors')
            type(simple_type), target :: s
            type(value_ref) :: v
            integer :: stat
            real :: not_reflected
            ! unknown component
            v = get(s, 'nope', stat)
            EXPECT_EQ(stat, META_UNKNOWN_FIELD)
            ! object of a type that is not reflected
            call set(not_reflected, 'x', 1, stat)
            EXPECT_EQ(stat, META_UNKNOWN_TYPE)
            ! unknown binding
            call invoke(s, 'nope', stat=stat)
            EXPECT_EQ(stat, META_UNKNOWN_BINDING)
            ! has_field, any case
            EXPECT_FALSE(has_field(s, 'c'))
            EXPECT_TRUE(has_field(s, 'B'))
        END_TEST
    end block
END_TESTPROGRAM
