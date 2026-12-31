! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_ast Syntax tree
!! The syntax tree built by the parser: one array of nodes linked by index.
!!
!! Every node of every parsed file lives in the module array
!! @ref metafor_ast::nodes "nodes", and nodes refer to each other by their
!! index there. A node has a kind (`N_*`), a name, a few integer fields
!! whose meaning depends on the kind (`op`, `ival`, the links `a` to `f`)
!! and a list of children. Node 0 is a null node: 0 in a link field means
!! "none".
!!
!! Features:
!! - node kinds for program units, specification statements, executable
!!   statements and expressions (@ref group_ast_kinds);
!! - operator codes (@ref group_ast_ops) and attribute bits
!!   (@ref group_ast_attrs) decoded from the declarations;
!! - a node pool that grows by doubling and moves, rather than copies, the
!!   nodes when it does.
!!
!! @par Design decisions
!! Indices rather than pointers keep the tree simple to build, walk and
!! reset, and let a node be shared by reference without ownership rules.
!! Because @ref metafor_ast::new_node "new_node" may reallocate the array,
!! store its result in a local variable before writing it into another
!! node, and do not hold an `associate` on a node across a call that
!! creates nodes. The use of each field by node kind is listed in a comment
!! of the source, after the constants.
!!
!! @par Limitations
!! There is one tree per process: the pool is a module variable, it is not
!! thread-safe, and @ref metafor_ast::reset_nodes "reset_nodes" forgets
!! every node at once.
!!
!! @section ast_examples Examples
!!
!! 1. Build a node with two children:
!! @code{.f90}
!!    integer :: call, x, y
!!
!!    call = new_node(N_CALL, 1, 1)
!!    nodes(call)%name = 'max'
!!    x = new_node(N_NAME, 1, 5);  nodes(x)%name = 'x'
!!    y = new_node(N_NAME, 1, 8);  nodes(y)%name = 'y'
!!    call add_kid(call, x)
!!    call add_kid(call, y)
!!    print '(i0)', nkids(call)                  ! 2
!!    ...
!! @endcode
!!
!! 2. Walk the program units of a parsed file:
!! @code{.f90}
!!    root = parse_file('shapes.f90')
!!    do i = 1, nkids(root)
!!        u = kid(root, i)
!!        if (nodes(u)%kind == N_MODULE) print '(a)', nodes(u)%name
!!    end do
!!    ...
!! @endcode
!!
!! 3. Test an attribute bit of a declaration:
!! @code{.f90}
!!    if (iand(nodes(decl)%ival, int(DECL_ALLOCATABLE, i8)) /= 0) then
!!        ! an allocatable component or variable
!!    end if
!!    ...
!! @endcode
module metafor_ast
    use metafor_base, only: i8, &
            dp
    implicit none
    private
    public :: node, nodes, new_node, add_kid, nkids, kid, node_count, reset_nodes

    !> @defgroup group_ast_kinds Node kinds
    !! The kinds of syntax-tree nodes (`node%kind`).
    !! @ingroup group_ast

    !> @defgroup group_ast_ops Operators
    !! The operators of `N_UNARY` and `N_BINARY` nodes (`node%op`).
    !! @ingroup group_ast

    !> @defgroup group_ast_attrs Attribute codes
    !! Base types, attribute bits and other codes held in `node%op` and
    !! `node%ival`, by node kind.
    !! @ingroup group_ast

    ! Expression node kinds
    !> Node kind: an integer literal (also a BOZ constant); `name` is the literal as written.
    !! @ingroup group_ast_kinds
    integer, parameter, public :: N_INT = 1, N_REAL = 2, N_LOGIC = 3, N_STR = 4, N_NAME = 5, &
            N_UNARY = 6, N_BINARY = 7, N_CALL = 8, N_KWARG = 9, &
            N_RANGE = 10, N_ARRAY_CONS = 11, N_IMPLIED_DO = 12, N_SHAPE = 13, &
            N_SUBSTR = 14, N_COMPONENT = 15
    !> @var n_real
    !! Node kind: a real literal; `name` is the literal as written.
    !! @ingroup group_ast_kinds
    !> @var n_logic
    !! Node kind: a logical literal; `ival` is 1 for `.true.`.
    !! @ingroup group_ast_kinds
    !> @var n_str
    !! Node kind: a character literal; `name` is its value.
    !! @ingroup group_ast_kinds
    !> @var n_name
    !! Node kind: a name.
    !! @ingroup group_ast_kinds
    !> @var n_unary
    !! Node kind: a unary operation; `op` is the operator, `a` the operand.
    !! @ingroup group_ast_kinds
    !> @var n_binary
    !! Node kind: a binary operation; `op` is the operator, `a` and `b` the operands.
    !! @ingroup group_ast_kinds
    !> @var n_call
    !! Node kind: a function reference or array element; the children are the arguments.
    !! @ingroup group_ast_kinds
    !> @var n_kwarg
    !! Node kind: a keyword argument `name = a`.
    !! @ingroup group_ast_kinds
    !> @var n_range
    !! Node kind: a subscript triplet or bound `a:b:c`.
    !! @ingroup group_ast_kinds
    !> @var n_array_cons
    !! Node kind: an array constructor; the children are the items.
    !! @ingroup group_ast_kinds
    !> @var n_implied_do
    !! Node kind: an implied-DO loop.
    !! @ingroup group_ast_kinds
    !> @var n_shape
    !! Node kind: an array shape; the children are the bounds.
    !! @ingroup group_ast_kinds
    !> @var n_substr
    !! Node kind: a substring.
    !! @ingroup group_ast_kinds
    !> @var n_component
    !! Node kind: a component designator `a%name`.
    !! @ingroup group_ast_kinds

    ! Statement node kinds
    !> Node kind: a main program.
    !! @ingroup group_ast_kinds
    integer, parameter, public :: N_PROGRAM = 20, N_IMPLICIT_NONE = 21, N_DECL = 22, N_ENTITY = 23, &
            N_ASSIGN = 24, N_IF = 25, N_ARM = 26, N_DO = 27, N_DO_WHILE = 28, &
            N_DO_FOREVER = 29, N_EXIT = 30, N_CYCLE = 31, N_PRINT = 32, &
            N_STOP = 33, N_CONTINUE = 34, N_CALL_STMT = 35, N_ALLOCATE = 36, &
            N_DEALLOCATE = 37, N_RETURN = 38, N_USE = 39, N_ACCESS = 40, &
            N_SELECT = 41, N_CASE = 42, N_READ = 43, N_TYPEDEF = 44, N_WHERE = 45, N_IOCTL = 46, N_CPLX = 47, N_CONTAINS = 48, &
            N_BINDING = 49, N_ATTR = 50, N_DATA = 51, N_DATA_SET = 52, N_INTERFACE = 53, N_GOTO = 54, N_ARITH_IF = 55, &
            N_BLOCK = 56, N_ASSOCIATE = 57, N_PTR_ASSIGN = 58, N_NULLIFY = 59, &
            N_SELECT_TYPE = 60, N_TYPE_GUARD = 61, N_FORALL = 62, N_FORALL_SPEC = 63, &
            N_FORALL_PUSH = 64
    !> @var n_implicit_none
    !! Node kind: an IMPLICIT NONE statement.
    !! @ingroup group_ast_kinds
    !> @var n_decl
    !! Node kind: a type declaration statement or component definition.
    !! @ingroup group_ast_kinds
    !> @var n_entity
    !! Node kind: one entity of a declaration.
    !! @ingroup group_ast_kinds
    !> @var n_assign
    !! Node kind: an assignment statement.
    !! @ingroup group_ast_kinds
    !> @var n_if
    !! Node kind: an IF construct or statement.
    !! @ingroup group_ast_kinds
    !> @var n_arm
    !! Node kind: one branch of an IF or WHERE construct.
    !! @ingroup group_ast_kinds
    !> @var n_do
    !! Node kind: a counted DO loop.
    !! @ingroup group_ast_kinds
    !> @var n_do_while
    !! Node kind: a DO WHILE loop.
    !! @ingroup group_ast_kinds
    !> @var n_do_forever
    !! Node kind: a DO loop without control.
    !! @ingroup group_ast_kinds
    !> @var n_exit
    !! Node kind: an EXIT statement.
    !! @ingroup group_ast_kinds
    !> @var n_cycle
    !! Node kind: a CYCLE statement.
    !! @ingroup group_ast_kinds
    !> @var n_print
    !! Node kind: a PRINT or WRITE statement.
    !! @ingroup group_ast_kinds
    !> @var n_stop
    !! Node kind: a STOP or ERROR STOP statement.
    !! @ingroup group_ast_kinds
    !> @var n_continue
    !! Node kind: a CONTINUE statement.
    !! @ingroup group_ast_kinds
    !> @var n_call_stmt
    !! Node kind: a CALL statement.
    !! @ingroup group_ast_kinds
    !> @var n_allocate
    !! Node kind: an ALLOCATE statement.
    !! @ingroup group_ast_kinds
    !> @var n_deallocate
    !! Node kind: a DEALLOCATE statement.
    !! @ingroup group_ast_kinds
    !> @var n_return
    !! Node kind: a RETURN statement.
    !! @ingroup group_ast_kinds
    !> @var n_use
    !! Node kind: a USE statement.
    !! @ingroup group_ast_kinds
    !> @var n_access
    !! Node kind: a PUBLIC or PRIVATE statement.
    !! @ingroup group_ast_kinds
    !> @var n_select
    !! Node kind: a SELECT CASE construct.
    !! @ingroup group_ast_kinds
    !> @var n_case
    !! Node kind: one CASE of a SELECT CASE construct.
    !! @ingroup group_ast_kinds
    !> @var n_read
    !! Node kind: a READ statement.
    !! @ingroup group_ast_kinds
    !> @var n_typedef
    !! Node kind: a derived type definition.
    !! @ingroup group_ast_kinds
    !> @var n_where
    !! Node kind: a WHERE construct or statement.
    !! @ingroup group_ast_kinds
    !> @var n_ioctl
    !! Node kind: an OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH statement.
    !! @ingroup group_ast_kinds
    !> @var n_cplx
    !! Node kind: a complex literal `(a, b)`.
    !! @ingroup group_ast_kinds
    !> @var n_contains
    !! Node kind: the internal procedures of a program or procedure.
    !! @ingroup group_ast_kinds
    !> @var n_binding
    !! Node kind: a type-bound procedure, generic or final binding.
    !! @ingroup group_ast_kinds
    !> @var n_attr
    !! Node kind: an attribute statement (DIMENSION, SAVE, ...), merged into the declarations by the parser.
    !! @ingroup group_ast_kinds
    !> @var n_data
    !! Node kind: a DATA statement.
    !! @ingroup group_ast_kinds
    !> @var n_data_set
    !! Node kind: one object list and value list of a DATA statement.
    !! @ingroup group_ast_kinds
    !> @var n_interface
    !! Node kind: an interface block or GENERIC statement.
    !! @ingroup group_ast_kinds
    !> @var n_goto
    !! Node kind: a GO TO or computed GO TO statement.
    !! @ingroup group_ast_kinds
    !> @var n_arith_if
    !! Node kind: an arithmetic IF statement.
    !! @ingroup group_ast_kinds
    !> @var n_block
    !! Node kind: a BLOCK construct.
    !! @ingroup group_ast_kinds
    !> @var n_associate
    !! Node kind: an ASSOCIATE construct.
    !! @ingroup group_ast_kinds
    !> @var n_ptr_assign
    !! Node kind: a pointer assignment `a => b`.
    !! @ingroup group_ast_kinds
    !> @var n_nullify
    !! Node kind: a NULLIFY statement.
    !! @ingroup group_ast_kinds
    !> @var n_select_type
    !! Node kind: a SELECT TYPE construct.
    !! @ingroup group_ast_kinds
    !> @var n_type_guard
    !! Node kind: a TYPE IS, CLASS IS or CLASS DEFAULT block.
    !! @ingroup group_ast_kinds
    !> @var n_forall
    !! Node kind: a FORALL construct or statement.
    !! @ingroup group_ast_kinds
    !> @var n_forall_spec
    !! Node kind: the index specifications of a FORALL.
    !! @ingroup group_ast_kinds
    !> @var n_forall_push
    !! Node kind: a FORALL assignment done in two passes (not made by the parser).
    !! @ingroup group_ast_kinds

    ! Program units (70+; they once shared values with N_ATTR..N_INTERFACE)
    !> Node kind: the root of a file; the children are its program units.
    !! @ingroup group_ast_kinds
    integer, parameter, public :: N_FILE = 70, N_MODULE = 71, N_FUNCTION = 72, N_ARGLIST = 73, &
            N_SUBMODULE = 74, N_BLOCK_DATA = 75
    !> @var n_module
    !! Node kind: a module.
    !! @ingroup group_ast_kinds
    !> @var n_function
    !! Node kind: a function, subroutine or separate module procedure.
    !! @ingroup group_ast_kinds
    !> @var n_arglist
    !! Node kind: a list, such as dummy arguments or type parameters.
    !! @ingroup group_ast_kinds
    !> @var n_submodule
    !! Node kind: a submodule.
    !! @ingroup group_ast_kinds
    !> @var n_block_data
    !! Node kind: a block data unit.
    !! @ingroup group_ast_kinds

    ! Specification statements added for metafor (80+)
    !> Node kind: an IMPORT statement.
    !! @ingroup group_ast_kinds
    integer, parameter, public :: N_IMPORT = 80, N_IMPLICIT = 81, N_ENUM = 82, N_NAMELIST = 83, &
            N_COMMON = 84, N_EQUIVALENCE = 85, N_INCLUDE = 86, N_ENTRY = 87, &
            N_BIND = 88, N_SKIPPED = 89, N_SELECT_RANK = 90, N_RANK_CASE = 91, N_COND = 92, &
            N_MULTI = 93, N_DO_CONCURRENT = 94, N_LOCALITY = 95, N_COINDEX = 96, N_SYNC = 97, &
            N_LOCK = 98, N_EVENT = 99
    !> @var n_implicit
    !! Node kind: an IMPLICIT type rule (not interpreted).
    !! @ingroup group_ast_kinds
    !> @var n_enum
    !! Node kind: a C enumeration (BIND(C)) or an enumeration type.
    !! @ingroup group_ast_kinds
    !> @var n_namelist
    !! Node kind: one group of a NAMELIST statement.
    !! @ingroup group_ast_kinds
    !> @var n_common
    !! Node kind: one block of a COMMON statement.
    !! @ingroup group_ast_kinds
    !> @var n_equivalence
    !! Node kind: an EQUIVALENCE statement (not interpreted).
    !! @ingroup group_ast_kinds
    !> @var n_include
    !! Node kind: an INCLUDE line; `name` is the file.
    !! @ingroup group_ast_kinds
    !> @var n_entry
    !! Node kind: an ENTRY statement.
    !! @ingroup group_ast_kinds
    !> @var n_bind
    !! Node kind: a `BIND(C [, NAME=a])` specification.
    !! @ingroup group_ast_kinds
    !> @var n_skipped
    !! Node kind: executable statements skipped in specification-only parsing.
    !! @ingroup group_ast_kinds
    !> @var n_select_rank
    !! Node kind: a SELECT RANK construct.
    !! @ingroup group_ast_kinds
    !> @var n_rank_case
    !! Node kind: a RANK block of a SELECT RANK construct.
    !! @ingroup group_ast_kinds
    !> @var n_cond
    !! Node kind: a conditional expression (F2023), `(c ? a : b)`.
    !! @ingroup group_ast_kinds
    !> @var n_multi
    !! Node kind: a multiple subscript (F2023), `@v`.
    !! @ingroup group_ast_kinds
    !> @var n_do_concurrent
    !! Node kind: a DO CONCURRENT construct.
    !! @ingroup group_ast_kinds
    !> @var n_locality
    !! Node kind: the locality specifiers of a DO CONCURRENT construct.
    !! @ingroup group_ast_kinds
    !> @var n_coindex
    !! Node kind: a coindexed object, `x[i]`.
    !! @ingroup group_ast_kinds
    !> @var n_sync
    !! Node kind: a SYNC ALL, SYNC IMAGES or SYNC MEMORY statement.
    !! @ingroup group_ast_kinds
    !> @var n_lock
    !! Node kind: a LOCK or UNLOCK statement.
    !! @ingroup group_ast_kinds
    !> @var n_event
    !! Node kind: an EVENT POST or EVENT WAIT statement.
    !! @ingroup group_ast_kinds

    !> Locality of a variable of DO CONCURRENT (the ival of the N_NAME kids of
    !! an N_LOCALITY).
    !! @ingroup group_ast_kinds
    integer, parameter, public :: LOC_LOCAL = 1, LOC_LOCAL_INIT = 2, LOC_SHARED = 3, LOC_REDUCE = 4
    !> REDUCE operations that are intrinsic functions (the op of a REDUCE
    !! variable); the operators are `OP_ADD`, `OP_MUL`, `OP_AND`, ...
    !! @ingroup group_ast_kinds
    integer, parameter, public :: RED_MAX = 101, RED_MIN = 102, RED_IAND = 103, RED_IOR = 104, RED_IEOR = 105

    ! The largest node kind, for tables indexed by kind.
    !> The largest node kind, for tables indexed by kind.
    !! @ingroup group_ast_kinds
    integer, parameter, public :: N_LAST = 99

    ! Operators (node%op for N_UNARY and N_BINARY)
    !> Operator `+`.
    !! @ingroup group_ast_ops
    integer, parameter, public :: OP_ADD = 1, OP_SUB = 2, OP_MUL = 3, OP_DIV = 4, OP_POW = 5, &
            OP_EQ = 6, OP_NE = 7, OP_LT = 8, OP_LE = 9, OP_GT = 10, OP_GE = 11, &
            OP_AND = 12, OP_OR = 13, OP_EQV = 14, OP_NEQV = 15, OP_NOT = 16, &
            OP_NEG = 17, OP_PLUS = 18, OP_CONCAT = 19, &
            OP_DEFINED = 20
    !> @var op_sub
    !! Operator `-` (binary).
    !! @ingroup group_ast_ops
    !> @var op_mul
    !! Operator `*`.
    !! @ingroup group_ast_ops
    !> @var op_div
    !! Operator `/`.
    !! @ingroup group_ast_ops
    !> @var op_pow
    !! Operator `**`.
    !! @ingroup group_ast_ops
    !> @var op_eq
    !! Operator `==` (`.eq.`).
    !! @ingroup group_ast_ops
    !> @var op_ne
    !! Operator `/=` (`.ne.`).
    !! @ingroup group_ast_ops
    !> @var op_lt
    !! Operator `<` (`.lt.`).
    !! @ingroup group_ast_ops
    !> @var op_le
    !! Operator `<=` (`.le.`).
    !! @ingroup group_ast_ops
    !> @var op_gt
    !! Operator `>` (`.gt.`).
    !! @ingroup group_ast_ops
    !> @var op_ge
    !! Operator `>=` (`.ge.`).
    !! @ingroup group_ast_ops
    !> @var op_and
    !! Operator `.and.`.
    !! @ingroup group_ast_ops
    !> @var op_or
    !! Operator `.or.`.
    !! @ingroup group_ast_ops
    !> @var op_eqv
    !! Operator `.eqv.`.
    !! @ingroup group_ast_ops
    !> @var op_neqv
    !! Operator `.neqv.`.
    !! @ingroup group_ast_ops
    !> @var op_not
    !! Operator `.not.`.
    !! @ingroup group_ast_ops
    !> @var op_neg
    !! Operator `-` (unary).
    !! @ingroup group_ast_ops
    !> @var op_plus
    !! Operator `+` (unary); with `ival` = 1, parentheses around the operand.
    !! @ingroup group_ast_ops
    !> @var op_concat
    !! Operator `//`.
    !! @ingroup group_ast_ops
    !> @var op_defined
    !! A defined operator; `name` holds it, such as `.dot.`.
    !! @ingroup group_ast_ops

    ! Declared base types (N_DECL op)
    !> Base type INTEGER.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: BASE_INTEGER = 1, BASE_REAL = 2, BASE_LOGICAL = 3, BASE_DOUBLE = 4, &
            BASE_CHARACTER = 5, BASE_DERIVED = 6, BASE_COMPLEX = 7, BASE_DCOMPLEX = 8, &
            BASE_IMPLICIT = 9, BASE_PROCEDURE = 10
    !> @var base_real
    !! Base type REAL.
    !! @ingroup group_ast_attrs
    !> @var base_logical
    !! Base type LOGICAL.
    !! @ingroup group_ast_attrs
    !> @var base_double
    !! Base type DOUBLE PRECISION.
    !! @ingroup group_ast_attrs
    !> @var base_character
    !! Base type CHARACTER.
    !! @ingroup group_ast_attrs
    !> @var base_derived
    !! Base type TYPE(t) or CLASS(t); `name` is the type, `*` for TYPE(*) and CLASS(*).
    !! @ingroup group_ast_attrs
    !> @var base_complex
    !! Base type COMPLEX.
    !! @ingroup group_ast_attrs
    !> @var base_dcomplex
    !! Base type DOUBLE COMPLEX.
    !! @ingroup group_ast_attrs
    !> @var base_implicit
    !! No type was declared (an attribute statement alone).
    !! @ingroup group_ast_attrs
    !> @var base_procedure
    !! PROCEDURE(iface); `name` is the interface.
    !! @ingroup group_ast_attrs

    ! Declaration attribute bits (N_DECL ival)
    !> Declaration attribute PARAMETER.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: DECL_PARAMETER = 1, DECL_ALLOCATABLE = 2, DECL_INTENT_IN = 4, &
            DECL_INTENT_OUT = 8, DECL_INTENT_INOUT = 16, DECL_PRIVATE = 32, &
            DECL_PUBLIC = 64, DECL_OPTIONAL = 128, DECL_LEN_STAR = 256, &
            DECL_LEN_COLON = 512, DECL_PROTECTED = 1024, DECL_SAVE = 2048, &
            DECL_CLASS = 4096, DECL_EXTERNAL = 8192, DECL_POINTER = 16384, &
            DECL_TARGET = 32768, DECL_NOPASS = 65536, DECL_PASS = 131072, &
            DECL_VALUE = 262144, DECL_VOLATILE = 524288, DECL_ASYNCHRONOUS = 1048576, &
            DECL_CONTIGUOUS = 2097152, DECL_BIND_C = 4194304, DECL_KIND = 8388608, &
            DECL_LEN = 16777216, DECL_INTRINSIC = 33554432
    !> @var decl_allocatable
    !! Declaration attribute ALLOCATABLE.
    !! @ingroup group_ast_attrs
    !> @var decl_intent_in
    !! Declaration attribute INTENT(IN).
    !! @ingroup group_ast_attrs
    !> @var decl_intent_out
    !! Declaration attribute INTENT(OUT).
    !! @ingroup group_ast_attrs
    !> @var decl_intent_inout
    !! Declaration attribute INTENT(INOUT).
    !! @ingroup group_ast_attrs
    !> @var decl_private
    !! Declaration attribute PRIVATE.
    !! @ingroup group_ast_attrs
    !> @var decl_public
    !! Declaration attribute PUBLIC.
    !! @ingroup group_ast_attrs
    !> @var decl_optional
    !! Declaration attribute OPTIONAL.
    !! @ingroup group_ast_attrs
    !> @var decl_len_star
    !! CHARACTER length `*` (assumed).
    !! @ingroup group_ast_attrs
    !> @var decl_len_colon
    !! CHARACTER length `:` (deferred).
    !! @ingroup group_ast_attrs
    !> @var decl_protected
    !! Declaration attribute PROTECTED.
    !! @ingroup group_ast_attrs
    !> @var decl_save
    !! Declaration attribute SAVE.
    !! @ingroup group_ast_attrs
    !> @var decl_class
    !! Declared with CLASS rather than TYPE.
    !! @ingroup group_ast_attrs
    !> @var decl_external
    !! Declaration attribute EXTERNAL.
    !! @ingroup group_ast_attrs
    !> @var decl_pointer
    !! Declaration attribute POINTER.
    !! @ingroup group_ast_attrs
    !> @var decl_target
    !! Declaration attribute TARGET.
    !! @ingroup group_ast_attrs
    !> @var decl_nopass
    !! Declaration attribute NOPASS.
    !! @ingroup group_ast_attrs
    !> @var decl_pass
    !! Declaration attribute PASS.
    !! @ingroup group_ast_attrs
    !> @var decl_value
    !! Declaration attribute VALUE.
    !! @ingroup group_ast_attrs
    !> @var decl_volatile
    !! Declaration attribute VOLATILE.
    !! @ingroup group_ast_attrs
    !> @var decl_asynchronous
    !! Declaration attribute ASYNCHRONOUS.
    !! @ingroup group_ast_attrs
    !> @var decl_contiguous
    !! Declaration attribute CONTIGUOUS.
    !! @ingroup group_ast_attrs
    !> @var decl_bind_c
    !! Declaration attribute BIND(C).
    !! @ingroup group_ast_attrs
    !> @var decl_kind
    !! A KIND type parameter of a parameterized derived type.
    !! @ingroup group_ast_attrs
    !> @var decl_len
    !! A LEN type parameter of a parameterized derived type.
    !! @ingroup group_ast_attrs
    !> @var decl_intrinsic
    !! Declaration attribute INTRINSIC.
    !! @ingroup group_ast_attrs

    ! Function prefix bits (N_FUNCTION ival)
    !> Procedure prefix PURE.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: FN_PURE = 1, FN_ELEMENTAL = 2, FN_RECURSIVE = 4, FN_IMPURE = 8, &
            FN_MODULE = 16, FN_SIMPLE = 32, FN_NON_RECURSIVE = 64
    !> @var fn_elemental
    !! Procedure prefix ELEMENTAL.
    !! @ingroup group_ast_attrs
    !> @var fn_recursive
    !! Procedure prefix RECURSIVE.
    !! @ingroup group_ast_attrs
    !> @var fn_impure
    !! Procedure prefix IMPURE.
    !! @ingroup group_ast_attrs
    !> @var fn_module
    !! Procedure prefix MODULE.
    !! @ingroup group_ast_attrs
    !> @var fn_simple
    !! Procedure prefix SIMPLE.
    !! @ingroup group_ast_attrs
    !> @var fn_non_recursive
    !! Procedure prefix NON_RECURSIVE.
    !! @ingroup group_ast_attrs

    ! N_FUNCTION op
    !> An `N_FUNCTION` that is a function.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: PROC_FUNCTION = 0, PROC_SUBROUTINE = 1, PROC_MODULE_PROCEDURE = 2
    !> @var proc_subroutine
    !! An `N_FUNCTION` that is a subroutine.
    !! @ingroup group_ast_attrs
    !> @var proc_module_procedure
    !! An `N_FUNCTION` that is a separate module procedure (MODULE PROCEDURE name).
    !! @ingroup group_ast_attrs

    ! Derived type attribute bits (N_TYPEDEF op)
    !> Derived type attribute ABSTRACT.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: TYPE_ABSTRACT = 1, TYPE_BIND_C = 2, TYPE_SEQUENCE = 4
    !> @var type_bind_c
    !! Derived type attribute BIND(C).
    !! @ingroup group_ast_attrs
    !> @var type_sequence
    !! Derived type with a SEQUENCE statement.
    !! @ingroup group_ast_attrs

    ! Type-bound procedure bits (N_BINDING ival)
    !> Binding attribute NOPASS.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: BIND_NOPASS = 1, BIND_DEFERRED = 2, BIND_GENERIC = 4, BIND_FINAL = 8, &
            BIND_NON_OVERRIDABLE = 16, BIND_PRIVATE = 32, BIND_PUBLIC = 64, BIND_PASS = 128
    !> @var bind_deferred
    !! Binding attribute DEFERRED.
    !! @ingroup group_ast_attrs
    !> @var bind_generic
    !! A GENERIC binding.
    !! @ingroup group_ast_attrs
    !> @var bind_final
    !! A FINAL binding.
    !! @ingroup group_ast_attrs
    !> @var bind_non_overridable
    !! Binding attribute NON_OVERRIDABLE.
    !! @ingroup group_ast_attrs
    !> @var bind_private
    !! Binding attribute PRIVATE.
    !! @ingroup group_ast_attrs
    !> @var bind_public
    !! Binding attribute PUBLIC.
    !! @ingroup group_ast_attrs
    !> @var bind_pass
    !! Binding attribute PASS.
    !! @ingroup group_ast_attrs

    ! N_INTERFACE op
    !> An interface block.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: IFACE_PLAIN = 0, IFACE_ABSTRACT = 1, IFACE_GENERIC_STMT = 2
    !> @var iface_abstract
    !! An ABSTRACT INTERFACE block.
    !! @ingroup group_ast_attrs
    !> @var iface_generic_stmt
    !! A GENERIC statement.
    !! @ingroup group_ast_attrs

    ! N_IMPORT ival
    !> IMPORT, with or without a list of names.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: IMPORT_LIST = 0, IMPORT_NONE = 1, IMPORT_ALL = 2, IMPORT_ONLY = 3
    !> @var import_none
    !! IMPORT, NONE.
    !! @ingroup group_ast_attrs
    !> @var import_all
    !! IMPORT, ALL.
    !! @ingroup group_ast_attrs
    !> @var import_only
    !! IMPORT, ONLY: names.
    !! @ingroup group_ast_attrs

    ! N_IMPLICIT_NONE ival bits: IMPLICIT NONE (TYPE, EXTERNAL)
    !> IMPLICIT NONE (TYPE), also a plain IMPLICIT NONE.
    !! @ingroup group_ast_attrs
    integer, parameter, public :: IMPLICIT_TYPE = 1, IMPLICIT_EXTERNAL = 2
    !> @var implicit_external
    !! IMPLICIT NONE (EXTERNAL).
    !! @ingroup group_ast_attrs

    ! Node 0 exists and is a null node (kind 0, name ''): 0 in a link field
    ! means "none", and a parse that failed may leave it in a few places.
    !
    ! Field use by kind (metafor additions first):
    !   N_FILE: kids = program units in source order: N_MODULE, N_SUBMODULE,
    !           N_BLOCK_DATA, N_FUNCTION (external procedures) and N_PROGRAM.
    !   N_SUBMODULE: name, a = N_NAME of the ancestor module, b = N_NAME of the
    !           parent submodule or 0; kids as for N_MODULE.
    !   N_BLOCK_DATA: name ('' when unnamed), kids = specification statements.
    !   N_FUNCTION op = PROC_MODULE_PROCEDURE: MODULE PROCEDURE name ... END
    !           PROCEDURE, the body of a separate module procedure (a = an empty
    !           N_ARGLIST). ival may also hold FN_MODULE, FN_SIMPLE and
    !           FN_NON_RECURSIVE. e = N_BIND for BIND(C) or 0. In a type node d,
    !           op = 1 marks CLASS(t).
    !   N_BIND: BIND(C [, NAME=x]): a = the NAME= expression or 0.
    !   N_DECL: ival bits DECL_*; d = N_SHAPE of the CODIMENSION or 0;
    !           e = N_BIND when BIND(C) has NAME=, else 0; f = N_NAME of the
    !           PASS(arg) of a procedure pointer component, or 0. For
    !           BASE_DERIVED, a = N_ARGLIST of type parameters (PDT) or 0; name
    !           is '*' for TYPE(*) and CLASS(*). For BASE_PROCEDURE, name is the
    !           interface ('' for none). N_ENTITY: c = N_SHAPE of the coarray
    !           cobounds or 0, d = a CHARACTER length for this entity (name*n) or 0.
    !   N_SHAPE: an N_RANGE kid with ival = 2 is an assumed rank (..).
    !   N_TYPEDEF: op bits TYPE_*; b = N_ARGLIST of N_NAME type parameters or 0;
    !           d = 1 when PRIVATE after CONTAINS makes the bindings PRIVATE.
    !   N_BINDING: ival bits BIND_*.
    !   N_INTERFACE: op = IFACE_*; ival = DECL_PUBLIC/DECL_PRIVATE for a GENERIC
    !           statement (op = IFACE_GENERIC_STMT, kids = N_NAME specifics).
    !           A name may be 'read(formatted)', 'write(unformatted)', ...
    !   N_IMPORT: ival = IMPORT_*, kids = N_NAME.
    !   N_IMPLICIT_NONE: ival bits IMPLICIT_*.  N_IMPLICIT: an IMPLICIT type rule
    !           (not interpreted).
    !   N_ENUM: a C enumeration (op = 0) or an enumeration type (op = 1, name, ival =
    !           DECL_PUBLIC/DECL_PRIVATE); kids = N_ENTITY (name, a = value or 0).
    !   N_NAMELIST / N_COMMON: name = group or block ('' for blank COMMON),
    !           kids = N_NAME objects; one node per group.
    !   N_EQUIVALENCE: not interpreted.  N_INCLUDE: name = the file.
    !   N_ENTRY: name, a = N_ARGLIST of dummies, b = N_NAME result or 0.
    !   N_SELECT_RANK: SELECT RANK ([name =>] selector): name = construct name,
    !           a = selector, c = N_NAME of the associate name or 0; kids =
    !           N_RANK_CASE (op = 1 RANK (a), 2 RANK (*), 3 RANK DEFAULT;
    !           kids = statements).
    !   N_SKIPPED: in specification-only parsing, the executable statements of
    !           a unit (not parsed); line and col of the first one.
    !   N_STR: a = N_NAME (kind_"text") or N_INT (1_"text") of a kind, or 0.
    !   N_COND: a conditional expression (F2023), (c1 ? e1 : c2 ? e2 : e):
    !           kids = c1, e1, c2, e2, ..., e (an odd number). As an actual
    !           argument a consequent may be N_NAME "$nil" (.NIL.: absent).
    !   N_MULTI: a multiple subscript (F2023), @v or @lo:hi:st: a = v or an N_RANGE.
    !   N_DO_CONCURRENT: name = construct name, a = N_FORALL_SPEC header (as for
    !           N_FORALL), b = mask or 0, c = N_LOCALITY or 0, kids = statements.
    !   N_FORALL, N_DO_CONCURRENT: the header N_FORALL_SPEC has ival = 1 when it
    !           gives a type, (integer(8) :: i = 1:n), and b = the kind or 0.
    !   N_LOCALITY: ival = 1 for DEFAULT(NONE); kids = N_NAME variables with
    !           ival = LOC_*, and for REDUCE op = OP_ADD, OP_MUL, OP_AND, OP_OR,
    !           OP_EQV, OP_NEQV or RED_*.
    !   N_COINDEX: a coindexed object x[i, j]: a = the designator (x, a(2)),
    !           kids = cosubscripts (an N_RANGE with ival = 1 for "*") and
    !           N_KWARG (STAT=, TEAM=, ...).
    !   N_SYNC: SYNC ALL (op 1), SYNC IMAGES (op 2; a = the image set, or 0
    !           with ival = 1 for "*"), SYNC MEMORY (op 3); kids = N_KWARG
    !           STAT= and ERRMSG=. N_LOCK: LOCK (op 1) or UNLOCK (op 2) of a;
    !           N_EVENT: EVENT POST (op 1) or EVENT WAIT (op 2) of a; kids =
    !           their N_KWARG specifiers. CRITICAL is an N_BLOCK with ival = 2
    !           (a = N_ARGLIST of its STAT= and ERRMSG=, or 0).
    !   N_CALL: d = N_ARGLIST of the type parameters of a structure constructor
    !           of a parameterized type, t(k)(values), or 0.
    !   N_READ, N_PRINT: modes = N_ARGLIST of N_KWARG mode specifiers (DECIMAL=,
    !           ROUND=, SIGN=, BLANK=, PAD=, DELIM=, LEADING_ZERO=, POS=) or 0;
    !           for NML=group, a = N_NAME of the group with ival = 1.
    !   N_STOP: ival = 2 for PAUSE.
    !   N_LOGIC: a = N_INT (.true._1) or N_NAME (.true._lk) of a kind, or 0.
    !   N_ENTITY: a = the initializer; for an old-style initialization
    !           (integer n /1/, m(2) /2*0/), the value alone or an N_ARRAY_CONS
    !           of the values, a repeated one as an N_KWARG as in DATA.
    !   N_INT: also BOZ constants, name = the literal as written (ival = 1).
    !
    ! Field use by kind (from sfort):
    !   N_SELECT_TYPE: name = construct name, a = selector, c = N_NAME of the
    !           associate name or 0; kids = N_TYPE_GUARD (op = 1 TYPE IS, 2 CLASS
    !           IS, 3 CLASS DEFAULT; name = the type; kids = statements).
    !   N_ALLOCATE name = the type of ALLOCATE (t :: x), or ''; for an intrinsic
    !           type-spec, '$' and its keyword ('$character'), with op = base
    !           type, a = kind, b = CHARACTER length, ival = length flags.
    !   N_INTERFACE op = 1 for an ABSTRACT INTERFACE.
    !   N_PTR_ASSIGN: a => b (a = the pointer, b = the target or null()).
    !   N_NULLIFY: kids = pointers.
    !   An N_ENTITY's initializer "=> null()" is in a, with ival = 1.
    !   N_BLOCK: name = construct name, kids = specification statements, then
    !           executable ones.
    !   N_ASSOCIATE: name = construct name, a = N_ARGLIST of N_KWARG (name =
    !           associate name, a = selector), kids = statements.
    !   N_GOTO: GO TO ival; or computed GO TO (op = 1): kids = N_INT labels
    !           (ival = label), a = the INTEGER expression choosing one.
    !   N_ARITH_IF: IF (a) l1, l2, l3: kids = three N_INT labels.
    !   A label on END DO, END IF, END SELECT or END becomes a labeled
    !   N_CONTINUE at the end of the DO body, after the construct, or at the
    !   end of the unit.
    !   N_INTERFACE: an interface block; name = the generic name ('' for none,
    !           'operator(+)', 'operator(.dot.)', 'assignment(=)' for those);
    !           kids = N_FUNCTION interface bodies and N_NAME specific procedures.
    !   N_BINARY or N_UNARY with op = OP_DEFINED: a defined operator, name = '.dot.'.
    !   N_FILE kids may also be N_FUNCTION: external procedures.
    !   N_DATA: kids = N_DATA_SET (a = N_ARGLIST of objects, b = N_ARGLIST of
    !           values, each an expression or an N_KWARG with a = repeat count and
    !           b = value).
    !   N_ATTR: an attribute statement (name = DIMENSION, PARAMETER, SAVE, ...;
    !           ival = DECL_ bits for INTENT), kids = N_ENTITY. The parser merges
    !           them into the declarations (see normalize_spec), so the compiler
    !           never sees one. BASE_IMPLICIT in an N_DECL: no type was declared.
    !   N_BINDING: a type-bound procedure: name = binding, a = N_NAME of the
    !           procedure (0 for the binding's name), b = N_NAME of the PASS
    !           argument or 0, ival = 1 for NOPASS.
    !   N_TYPEDEF kids: N_DECL components, then N_BINDING bindings; a = N_NAME
    !           of the parent type (EXTENDS) or 0; op = 1 for ABSTRACT.
    !   N_BINDING ival = 2 for DEFERRED, c = N_NAME of its interface; ival = 4
    !           for GENERIC (name = the generic, kids = N_NAME bindings); ival = 8
    !           for FINAL (kids = N_NAME subroutines).
    !   N_CALL_STMT: a = N_COMPONENT designator for CALL obj%binding(...), else 0.
    !   N_CONTAINS: the internal procedures (N_FUNCTION kids) of a program or
    !           procedure; it is the last kid of its host.
    !   N_CPLX: a COMPLEX literal (a, b): a = real part, b = imaginary part.
    !   N_INT/N_REAL: name = literal text.  N_LOGIC: ival = 0/1.  N_STR: name = value.
    !   N_NAME: name.  N_UNARY: op, a.  N_BINARY: op, a, b.  N_CALL: name, kids = arguments.
    !   N_KWARG: name = keyword, a = value.
    !   N_RANGE: subscript triplet or bound spec lo:hi:stride; a, b, c = 0 when absent;
    !            ival = 1 for an implied bound "*" in place of hi.
    !   N_ARRAY_CONS: op = type-spec base type (0 = none), a = kind expression,
    !           b = CHARACTER length expression or 0, kids = items.
    !   N_IMPLIED_DO: a = N_NAME variable, b = start, c = end, d = step (0 = 1), kids = items.
    !   N_SHAPE: kids = bound specs (an expression for hi, or N_RANGE).
    !   N_SUBSTR: a = designator (an array element), b = N_RANGE of the substring.
    !   N_COMPONENT: a%name(kids): a = the parent designator, name = component,
    !           kids = subscripts of the component (none for a whole component),
    !           c = the equivalent reference to a flattened variable (set by the compiler).
    !   N_TYPEDEF: name, ival = 1 PRIVATE / 2 PUBLIC / 0, kids = N_DECL components;
    !   c = 1 when a PRIVATE statement makes the components PRIVATE by default.
    !   N_ALLOCATE / N_DEALLOCATE: kids = objects and N_KWARG options such as STAT=.
    !   N_ACCESS: PRIVATE (ival = 1) or PUBLIC (ival = 0) statement; kids = N_NAME
    !           entities, none for the module's default.
    !   N_SELECT: name = construct name, a = selector expression, kids = N_CASE.
    !   N_CASE: ival = 1 for CASE DEFAULT, a = N_ARGLIST of case values (expressions
    !           or N_RANGE), kids = statements.
    !   N_READ: kids = items, a = format (as for N_PRINT), b = unit or 0 for standard
    !           input, c = IOSTAT= variable or 0, d = ADVANCE= expression or 0,
    !           ival = SIZE= variable or 0, op = IOMSG= variable or 0.
    !   N_IOCTL: OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH
    !           (name = the statement's keyword); kids = N_KWARG specifiers, the
    !           unit given by position becoming UNIT=.
    !   N_WHERE: kids = N_ARM (a = mask, 0 for a plain ELSEWHERE; kids = statements).
    !   N_FILE: kids = N_MODULE units, then the N_PROGRAM.
    !   N_MODULE: name, kids = specification statements, then N_FUNCTION units.
    !   N_FUNCTION: a function, or a subroutine when op = 1. name, ival = FN_ bits,
    !           a = N_ARGLIST (kids = N_NAME dummies),
    !           b = N_NAME result or 0, c = prefix base type or 0, d = prefix kind
    !           expression or 0 (for TYPE(t) and CHARACTER, an N_NAME with name =
    !           t, a = kind, b = length, ival = length flags), kids = statements.
    !   N_USE: name = module, ival = 1 for ONLY, op = 1 for INTRINSIC, kids = N_NAME
    !           (name = local name, a = N_NAME of the module's name for a rename, or 0).
    !   N_PROGRAM: name, kids = statements.
    !   N_DECL: op = base type (name = the type's name for BASE_DERIVED),
    !           a = kind expression (0 = default), b = DIMENSION shape or 0,
    !           c = CHARACTER length expression (0 = 1, or see DECL_LEN_STAR and DECL_LEN_COLON),
    !           ival = DECL_PARAMETER and DECL_ALLOCATABLE bits,
    !           kids = N_ENTITY (name, a = initializer or 0, b = N_SHAPE or 0).
    !   N_ASSIGN: a = target (N_NAME, or N_CALL for a subscripted array), b = value.
    !   N_IF: kids = N_ARM (a = condition, 0 for ELSE; kids = statements).
    !   N_UNARY: op, a = operand; ival = 1 for a variable in parentheses, (x),
    !     which is its value.
    !   N_DO: name = construct name, a = N_NAME variable, b = start, c = end, d = step (0 = 1).
    !   N_FORALL: name = construct name, a = N_FORALL_SPEC whose kids are the
    !     index specifications (N_FORALL_SPEC: name, a = start, b = end, c =
    !     stride or 0), b = mask or 0, kids = the statements.
    !   N_FORALL_PUSH (made by the compiler): a = target element, b = value;
    !     both are saved for a FORALL assignment done in two passes.
    !   N_DO_WHILE: name = construct name, a = condition.  N_DO_FOREVER: name = construct name.
    !   Loop bodies are kids.  N_EXIT/N_CYCLE: name = construct name or ''.
    !   N_CALL_STMT: name = subroutine, kids = arguments (N_KWARG for keywords).
    !   N_PRINT: kids = items, a = format expression (N_STR for a literal) or 0 for
    !           list-directed output, b = unit expression or 0 for standard output,
    !           c = IOSTAT= variable or 0, d = ADVANCE= expression or 0,
    !           op = IOMSG= variable or 0; name = 'unformatted' for an unformatted
    !           WRITE or READ.  N_STOP: a = code (0 = none), b = QUIET=
    !           expression (0 = none), ival = 1 for ERROR STOP.
    !> A node of the syntax tree.
    !!
    !! Its fields are:
    !! - `kind`: the node kind (`N_*`);
    !! - `name`: a name, literal or keyword, `''` when the kind has none;
    !! - `op`, `ival`: codes and attribute bits, by kind;
    !! - `a` to `f`: links to other nodes, 0 for none;
    !! - `kids(1:nk)`: the children, in source order;
    !! - `line`, `col`: where the node starts in the source;
    !! - `label`: the statement label, 0 for none; `branches`: for READ and
    !!   WRITE, an `N_ARGLIST` of `END=`, `ERR=` and `EOR=` specifiers;
    !!   `modes`: for READ and WRITE, an `N_ARGLIST` of mode specifiers
    !!   (`DECIMAL=`, `SIGN=`, ...);
    !! - `rval`: a real value, for the stages that need one.
    !!
    !! @section node_examples Examples
    !! @code{.f90}
    !!    ! The type of the first component of a derived type definition
    !!    decl = kid(typedef, 1)
    !!    if (nodes(decl)%op == BASE_DERIVED) print '(a)', nodes(decl)%name
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_ast
    type :: node
        integer :: kind = 0, op = 0, line = 0, col = 0
        integer :: a = 0, b = 0, c = 0, d = 0, e = 0, f = 0
        integer(i8) :: ival = 0
        real(dp) :: rval = 0
        character(:), allocatable :: name
        integer, allocatable :: kids(:)
        integer :: nk = 0
        ! The statement label (0 for none); for READ and WRITE, an N_ARGLIST of
        ! N_KWARG branch specifiers (END=, ERR=, EOR=, ival = label) or 0.
        integer :: label = 0, branches = 0
        ! For READ and WRITE, an N_ARGLIST of N_KWARG mode specifiers (DECIMAL=,
        ! SIGN=, ...) or 0.
        integer :: modes = 0
    end type

    !> The node pool: node `id` is `nodes(id)`; node 0 is the null node.
    !!
    !! Only ids from 1 to @ref metafor_ast::node_count "node_count()" are in
    !! use. The array is reallocated as it grows.
    !!
    !! @ingroup group_ast
    type(node), allocatable :: nodes(:)
    integer :: count = 0

contains

    !> Creates a node and returns its id.
    !!
    !! The node gets the kind and position given, an empty name and zero
    !! fields. The pool doubles when full, so ids already in local variables
    !! stay valid, but references into @ref metafor_ast::nodes "nodes" do
    !! not.
    !!
    !! @param[in] kind
    !!   The node kind (`N_*`).
    !! @param[in] line
    !!   The source line.
    !! @param[in] col
    !!   The source column.
    !! @return The id of the new node.
    !!
    !! @ingroup group_ast
    integer function new_node(kind, line, col) result(id)
        integer, intent(in) :: kind, line, col
        !private
        type(node), allocatable :: tmp(:)
        integer :: i, k, ln, cl

        ! Copy the arguments first: callers often pass components of nodes
        ! (nodes(s)%line), which the growth below would leave dangling.
        k = kind
        ln = line
        cl = col
        if (.not. allocated(nodes)) then
            allocate(nodes(0:1023))
            nodes(0)%name = ''
        end if
        if (count == ubound(nodes, 1)) then
            ! Grow the pool, moving (not copying) the allocatable components
            ! node by node: a whole-array assignment deep-copies them through
            ! a temporary, which overflows the stack on large sources.
            allocate(tmp(0:2 * size(nodes) - 1))
            do i = 0, count
                call move_node(nodes(i), tmp(i))
            end do
            call move_alloc(tmp, nodes)
        end if
        count = count + 1
        id = count
        nodes(id)%kind = k
        nodes(id)%line = ln
        nodes(id)%col = cl
        nodes(id)%name = ''
    end function

    ! Move node src into dst, leaving the allocatable components of src
    ! deallocated.
    subroutine move_node(src, dst)
        type(node), intent(inout) :: src, dst

        dst%kind = src%kind
        dst%op = src%op
        dst%line = src%line
        dst%col = src%col
        dst%a = src%a
        dst%b = src%b
        dst%c = src%c
        dst%d = src%d
        dst%e = src%e
        dst%f = src%f
        dst%ival = src%ival
        dst%rval = src%rval
        dst%nk = src%nk
        dst%label = src%label
        dst%branches = src%branches
        dst%modes = src%modes
        if (allocated(src%name)) call move_alloc(src%name, dst%name)
        if (allocated(src%kids)) call move_alloc(src%kids, dst%kids)
    end subroutine

    !> Appends a child to a node.
    !!
    !! @param[in] parent
    !!   The id of the parent.
    !! @param[in] child
    !!   The id of the child.
    !!
    !! @ingroup group_ast
    subroutine add_kid(parent, child)
        integer, intent(in) :: parent, child
        !private
        integer, allocatable :: tmp(:)

        associate(p => nodes(parent))
            if (.not. allocated(p%kids)) allocate(p%kids(4))
            if (p%nk == size(p%kids)) then
                allocate(tmp(2 * size(p%kids)))
                tmp(1:p%nk) = p%kids(1:p%nk)
                call move_alloc(tmp, p%kids)
            end if
            p%nk = p%nk + 1
            p%kids(p%nk) = child
        end associate
    end subroutine

    !> Returns the number of children of a node.
    !!
    !! @param[in] id
    !!   The id of the node.
    !! @return The number of children.
    !!
    !! @ingroup group_ast
    pure integer function nkids(id)
        integer, intent(in) :: id

        nkids = nodes(id)%nk
    end function

    !> Returns a child of a node.
    !!
    !! @param[in] id
    !!   The id of the node.
    !! @param[in] i
    !!   The position of the child, from 1 to @ref metafor_ast::nkids
    !!   "nkids(id)".
    !! @return The id of the child.
    !!
    !! @ingroup group_ast
    pure integer function kid(id, i)
        integer, intent(in) :: id, i

        kid = nodes(id)%kids(i)
    end function

    !> Returns the number of nodes created.
    !!
    !! @return The largest node id in use; ids run from 1 to this value.
    !!
    !! @ingroup group_ast
    pure integer function node_count()
        node_count = count
    end function

    !> Forgets every node.
    !!
    !! The pool is freed and the next node created gets id 1. Ids kept from
    !! before become invalid.
    !!
    !! @ingroup group_ast
    subroutine reset_nodes()
        if (allocated(nodes)) deallocate(nodes)
        count = 0
    end subroutine

end module
