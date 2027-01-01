!> Semantic model tests.
!>  - Golden files: the model of each tests/fixtures/<name>.f90 (alone) is
!>    compared with <name>.model, and the model of the three files of
!>    tests/fixtures/model/ (names resolved across them) with geo.model.
!>    Run with --update to rewrite the golden files after a deliberate change:
!>        fpm test model -- --update
!>  - Resolution across files: EXTENDS through a re-exported rename,
!>    inherited components and bindings, accessibility, independence of the
!>    order in which files are added.
!>  - Queries (metafor_model_query).
!>  - Class diagrams (metafor_model_diagram), DOT and Mermaid.
module test_model_helpers
    use metafor_model
    use metafor_model_dump, only: dump_model
    implicit none
    private
    public :: model_text, comp, module_var, dummy, joined_vars, joined_types, joined_bindings

contains

    !> The dump of model m (as in the .model golden files).
    function model_text(m) result(text)
        type(model), intent(in)   :: m
        character(:), allocatable :: text

        text = ''
        call dump_model(m, text)
    end function

    !> The component name declared by type t; 0 if none.
    integer function comp(m, t, name) result(v)
        type(model), intent(in)  :: m
        integer, intent(in)      :: t
        character(*), intent(in) :: name

        do v = m%types(t)%first_comp, m%types(t)%first_comp + m%types(t)%n_comp - 1
            if (m%vars(v)%name == name) return
        end do
        v = 0
    end function

    integer function module_var(m, md, name) result(v)
        type(model), intent(in)  :: m
        integer, intent(in)      :: md
        character(*), intent(in) :: name

        do v = m%modules(md)%first_var, m%modules(md)%first_var + m%modules(md)%n_var - 1
            if (m%vars(v)%name == name) return
        end do
        v = 0
    end function

    integer function dummy(m, proc, name) result(v)
        type(model), intent(in)  :: m
        character(*), intent(in) :: proc, name
        !private
        integer :: p

        do p = 1, m%n_procs
            if (m%procs(p)%name /= proc) cycle
            do v = m%procs(p)%first_arg, m%procs(p)%first_arg + m%procs(p)%n_arg - 1
                if (m%vars(v)%name == name) return
            end do
        end do
        v = 0
    end function

    function joined_vars(m, ids) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: ids(:)
        character(:), allocatable :: s
        !private
        integer :: k

        s = ''
        do k = 1, size(ids)
            if (k > 1) s = s // ' '
            s = s // m%vars(ids(k))%name
        end do
    end function

    function joined_types(m, ids) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: ids(:)
        character(:), allocatable :: s
        !private
        integer :: k

        s = ''
        do k = 1, size(ids)
            if (k > 1) s = s // ' '
            s = s // m%types(ids(k))%name
        end do
    end function

    !> 'name=procedure ...' for bindings ('final=' for a FINAL statement).
    function joined_bindings(m, ids) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: ids(:)
        character(:), allocatable :: s
        !private
        integer :: k

        s = ''
        do k = 1, size(ids)
            if (k > 1) s = s // ' '
            associate(b => m%bindings(ids(k)))
                if (b%kind == BINDING_FINAL) then
                    s = s // 'final='
                else
                    s = s // b%name // '=' // b%procedure
                end if
            end associate
        end do
    end function

end module

#include <assertion.inc>
TESTPROGRAM(test_model)
    block
        use metafor_base, only: recover
        use metafor_parser, only: spec_only
        use metafor_model
        use metafor_model_builder, only: resolve_model
        use metafor_model_diagram, only: dot_diagram, &
                mermaid_diagram
        use metafor_model_query, only: find, &
                query_from_string, &
                reflect_query, &
                types_extending, &
                procedures_where_name, &
                modules_where_name
        use test_support, only: matches_golden, &
                load_model
        use test_model_helpers

        character(*), parameter :: fixtures(*) = [character(16) :: &
                'basic_types', 'generics', 'inheritance', 'math', 'modules', 'polymorphism', 'procedures', &
                'oop', 'pdt', 'submodules', 'interop', 'interfaces', 'coarrays', 'attributes', 'f2018', 'f2023', &
                'spec_only', 'units', 'legacy']
#ifdef _FPM
        character(*), parameter :: geo(*) = [character(40) :: &
                'tests/fixtures/model/geo_base.f90', 'tests/fixtures/model/geo_api.f90', &
                'tests/fixtures/model/geo_shapes.f90']
#else
        character(*), parameter :: geo(*) = [character(40) :: &
                '../fixtures/model/geo_base.f90', '../fixtures/model/geo_api.f90', &
                '../fixtures/model/geo_shapes.f90']
#endif
        logical :: update
        integer :: i
        character(256) :: arg
        type(model) :: m, fm, r
        integer :: shape, circle, ring, point, log, v, base, hidden, dp, origin
        integer, allocatable :: ids(:)
        character(:), allocatable :: text
        type(reflect_query) :: q

        update = .false.
        do i = 1, command_argument_count()
            call get_command_argument(i, arg)
            if (arg == '--update') update = .true.
        end do
        recover = .true.
        spec_only = .true.

        do i = 1, size(fixtures)
            TEST('golden: ' // trim(fixtures(i)))
#ifdef _FPM
                ASSERT_TRUE(load_model(fm, ['tests/fixtures/' // trim(fixtures(i)) // '.f90']))
                ASSERT_TRUE(matches_golden(model_text(fm), 'tests/fixtures/' // trim(fixtures(i)) // '.model', update))
#else
                ASSERT_TRUE(load_model(fm, ['../fixtures/' // trim(fixtures(i)) // '.f90']))
                ASSERT_TRUE(matches_golden(model_text(fm), '../fixtures/' // trim(fixtures(i)) // '.model', update))
#endif
            END_TEST
        end do

        TEST('golden: geo (3 files)')
            ASSERT_TRUE(load_model(m, geo))
#ifdef _FPM
            ASSERT_TRUE(matches_golden(model_text(m), 'tests/fixtures/model/geo.model', update))
#else
            ASSERT_TRUE(matches_golden(model_text(m), '../fixtures/model/geo.model', update))
#endif
        END_TEST

        shape = m%find_type('geo_base', 'shape_t')
        circle = m%find_type('geo_shapes', 'circle_t')
        ring = m%find_type('geo_shapes', 'ring_t')
        point = m%find_type('geo_base', 'point_t')
        log = m%find_type('geo_shapes_impl', 'scale_log_t')

        TEST('resolve')
            ! the fixture types are found
            ASSERT_GT(min(shape, circle, ring, point, log), 0)
            if (min(shape, circle, ring, point, log) > 0) then
                ! extends(base_shape) is geo_base::shape_t (rename re-exported by geo_api)
                ASSERT_EQ(m%types(circle)%parent, shape)
                ! extends(circle_t) in the same module
                ASSERT_EQ(m%types(ring)%parent, circle)
                ! type(point_t) through a re-export
                v = comp(m, circle, 'focus')
                ASSERT_EQ(m%vars(v)%ts%type_ref, point)
                ! class(base_shape) is a polymorphic geo_base::shape_t
                v = comp(m, circle, 'link')
                ASSERT_EQ(m%vars(v)%ts%type_ref, shape)
                ASSERT_EQ(m%vars(v)%ts%base, TS_CLASS)
                ! type(c_ptr) from an intrinsic module stays unresolved
                v = comp(m, circle, 'handle')
                ASSERT_EQ(m%vars(v)%ts%type_ref, 0)
                ! a submodule sees the types of its host
                v = comp(m, log, 'last')
                ASSERT_EQ(m%vars(v)%ts%type_ref, ring)
                ! type(pt) through a procedure's USE rename
                v = dummy(m, 'renamed', 'p')
                ASSERT_EQ(m%vars(v)%ts%type_ref, point)
                ! USE geo_base links the module
                ASSERT_EQ(m%uses(m%modules(m%find_module('geo_api'))%first_use)%module_ref, m%find_module('geo_base'))
            end if
        END_TEST

        TEST('inheritance')
            if (min(shape, circle, ring) > 0) then
                ! components of ring_t, ancestors first
                ids = m%all_components(ring)
                ASSERT_STREQ(joined_vars(m, ids), 'center name radius focus link handle inner')
                ! bindings of ring_t, overrides in place, own FINAL only
                ids = m%all_bindings(ring)
                ASSERT_STREQ(joined_bindings(m, ids), 'area_of=ring_area describe=circle_describe area= final=')
                ! circle_t overrides the deferred area_of
                ids = m%all_bindings(circle)
                ASSERT_STREQ(joined_bindings(m, ids), 'area_of=circle_area describe=circle_describe area=')
                ! is_extension follows parents only upwards
                ASSERT_TRUE(m%is_extension(ring, shape))
                ASSERT_FALSE(m%is_extension(shape, ring))
                ! ring_t extends shape_t at depth 2
                ASSERT_TRUE(m%extends_name(ring, 'shape_t'))
                ASSERT_EQ(m%depth(ring), 2)
            end if
        END_TEST

        TEST('access')
            base = m%find_module('geo_base')
            hidden = m%find_type('geo_base', 'hidden_t')
            if (min(base, hidden, log) > 0) then
                ! PRIVATE makes the default private
                ASSERT_EQ(m%modules(base)%default_access, ACCESS_PRIVATE)
                ! an unlisted type of a private module is private
                ASSERT_FALSE(m%is_public_type(hidden))
                ! PUBLIC :: shape_t
                ASSERT_TRUE(m%is_public_type(m%find_type('geo_base', 'shape_t')))
                ! a type in a submodule cannot be reached by USE
                ASSERT_FALSE(m%is_public_type(log))
                ! module variables follow the PUBLIC list
                dp = module_var(m, base, 'dp')
                origin = module_var(m, base, 'origin')
                ASSERT_EQ(m%vars(dp)%access, ACCESS_PRIVATE)
                ASSERT_EQ(m%vars(origin)%access, ACCESS_PUBLIC)
                ! the components of a private type are still public within it
                ASSERT_EQ(size(m%public_components(hidden)), 1)
            end if
        END_TEST

        TEST('text')
            if (circle > 0) then
                ! declaration of a polymorphic pointer component
                ASSERT_STREQ(decl_text(m%vars(comp(m, circle, 'link'))), 'class(base_shape), pointer :: link => null()')
                ! declaration with kind and initializer
                ASSERT_STREQ(decl_text(m%vars(comp(m, circle, 'radius'))), 'real(wp) :: radius = 1')
                ! qualified name
                ASSERT_STREQ(m%qualified_name(circle), 'geo_shapes::circle_t')
            end if
        END_TEST

        TEST('queries')
            ids = find(m, 'type[extends=shape_t]')
            ASSERT_STREQ(joined_types(m, ids), 'circle_t ring_t')
            ids = types_extending(m, 'circle_t')
            ASSERT_STREQ(joined_types(m, ids), 'ring_t')
            ! two filters, quoted value
            ids = find(m, "type[module='geo_base'][public=true]")
            ASSERT_STREQ(joined_types(m, ids), 'point_t shape_t')
            ids = find(m, 'type[abstract=true]')
            ASSERT_STREQ(joined_types(m, ids), 'shape_t')
            ids = find(m, 'type[public=.FALSE.][module=geo_base]')
            ASSERT_STREQ(joined_types(m, ids), 'hidden_t')
            ids = find(m, 'type[abstract=no][module=geo_base]')
            ASSERT_STREQ(joined_types(m, ids), 'point_t hidden_t')
            ! a misspelt boolean matches nothing, neither true nor false
            ids = find(m, 'type[public=ture]')
            ASSERT_EQ(size(ids), 0)
            ids = find(m, 'type[abstract=flase]')
            ASSERT_EQ(size(ids), 0)
            ids = find(m, 'type[public=]')
            ASSERT_EQ(size(ids), 0)
            ! parent names the resolved type, not the rename
            ids = find(m, 'type[parent=shape_t]')
            ASSERT_STREQ(joined_types(m, ids), 'circle_t')
            ids = find(m, 'procedure[result=real][module=geo_shapes]')
            ASSERT_EQ(size(ids), 2)
            ! result too names the resolved type, not the rename
            ids = find(m, 'procedure[result=point_t]')
            ASSERT_EQ(size(ids), 1)
            if (size(ids) == 1) then
                ASSERT_STREQ(m%procs(ids(1))%name, 'renamed_result')
            end if
            ids = find(m, 'procedure[result=pt]')
            ASSERT_EQ(size(ids), 0)
            ids = procedures_where_name(m, 'ring_final')
            ASSERT_EQ(size(ids), 1)
            ids = find(m, 'module[kind=submodule]')
            ASSERT_EQ(size(ids), 1)
            ! names compare in lower case
            ids = modules_where_name(m, 'GEO_API')
            ASSERT_EQ(size(ids), 1)
            ! a malformed query is rejected
            q = query_from_string('type[name=x')
            ASSERT_STREQ(q%entity, '')
            ! an unknown entity kind matches nothing
            ids = find(m, 'widget[name=x]')
            ASSERT_EQ(size(ids), 0)
        END_TEST

        TEST('queries: separate module procedures')
#ifdef _FPM
            ASSERT_TRUE(load_model(fm, ['tests/fixtures/submodules.f90']))
#else
            ASSERT_TRUE(load_model(fm, ['../fixtures/submodules.f90']))
#endif
            ! a MODULE PROCEDURE body has the kind of its interface
            ids = find(fm, 'procedure[name=translate][kind=subroutine]')
            ASSERT_EQ(size(ids), 2)
            ids = find(fm, 'procedure[name=translate][kind=function]')
            ASSERT_EQ(size(ids), 0)
            ! and its result, here two hosts up
            ids = find(fm, 'procedure[module=geometry_origin][kind=function][result=point_t]')
            ASSERT_EQ(size(ids), 1)
            ids = find(fm, 'procedure[module=geometry_origin][result=real]')
            ASSERT_EQ(size(ids), 0)
        END_TEST

        ! The files in reverse order (users before the used modules) give the
        ! same links.
        TEST('file order')
            ASSERT_TRUE(load_model(r, geo(size(geo):1:-1)))
            circle = r%find_type('geo_shapes', 'circle_t')
            ASSERT_GT(circle, 0)              ! types found when files are added in reverse
            if (circle > 0) then
                ! EXTENDS resolved whatever the order of the files
                ASSERT_EQ(r%types(circle)%parent, r%find_type('geo_base', 'shape_t'))
                ! resolving again changes nothing
                call resolve_model(r)
                ASSERT_EQ(r%types(circle)%parent, r%find_type('geo_base', 'shape_t'))
            end if
        END_TEST

        TEST('diagrams')
            text = ''
            call mermaid_diagram(m, text)
            ASSERT_TRUE(index(text, 'classDiagram') == 1)
            ! abstract type, deferred and generic bindings
            ASSERT_TRUE(index(text, '<<abstract>>') > 0)
            ASSERT_TRUE(index(text, '+area_of()*') > 0)
            ASSERT_TRUE(index(text, '+area() generic') > 0)
            ! the parentheses of a type become ~
            ASSERT_TRUE(index(text, '+radius : real~wp~') > 0)
            ! generalization, composition, aggregation (pointer)
            ASSERT_TRUE(index(text, 'shape_t <|-- circle_t') > 0)
            ASSERT_TRUE(index(text, 'circle_t *-- point_t : focus') > 0)
            ASSERT_TRUE(index(text, 'circle_t o-- shape_t : link') > 0)
            ASSERT_TRUE(index(text, '+final(ring_final)') > 0)
            text = ''
            call dot_diagram(m, text)
            ASSERT_TRUE(index(text, 'digraph classes {') == 1)
            ASSERT_TRUE(index(text, 'subgraph "cluster_geo_shapes"') > 0)
            ! record labels: <, > and | escaped, deferred binding = 0
            ASSERT_TRUE(index(text, '\<\<abstract\>\>') > 0)
            ASSERT_TRUE(index(text, '+area_of() = 0\l') > 0)
            ASSERT_TRUE(index(text, '"circle_t" -> "shape_t" [arrowhead=empty];') > 0)
            ASSERT_TRUE(index(text, '"circle_t" -> "shape_t" [dir=back, arrowtail=odiamond, label="link"];') > 0)
        END_TEST
    end block
END_TESTPROGRAM
