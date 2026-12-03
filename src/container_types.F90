!> Core module defining Fortran_Container derived types (`hashable_t`, `any_t`,
!> `list_t`, `tuple_t`, `dict_t`, `set_t`, `deque_t`, `stack_t`, `queue_t`),
!> error status codes, and submodule procedure interfaces.
!>
!> Implementations are split across Fortran 2008 submodules under
!> `src/submodules/` for clean modularity and fast incremental builds.
module container_types
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, &
                             r4 => real32, r8 => real64
#ifdef FORTRAN_CONTAINER_HAS_REAL128
  use iso_fortran_env, only: r16 => real128
#endif
  use string_type, only: string_t
  implicit none
  private

  public :: string_t
  public :: hashable_t, any_t, list_t, tuple_t, dict_t, set_t, deque_t, stack_t, queue_t
  public :: any, none_val, list, list_of, tuple, tuple_of, dict, set, set_of, deque, deque_of
  public :: CONTAINER_OK, CONTAINER_ERR_INDEX, CONTAINER_ERR_KEY, &
            CONTAINER_ERR_TYPE, CONTAINER_ERR_EMPTY, CONTAINER_ERR_UNHASHABLE, &
            CONTAINER_ERR_UNPACK, CONTAINER_ERR_VALUE

  !--- Status codes ---
  integer, parameter :: CONTAINER_OK             = 0
  integer, parameter :: CONTAINER_ERR_INDEX      = 1
  integer, parameter :: CONTAINER_ERR_KEY        = 2
  integer, parameter :: CONTAINER_ERR_TYPE       = 3
  integer, parameter :: CONTAINER_ERR_EMPTY      = 4
  integer, parameter :: CONTAINER_ERR_UNHASHABLE = 5
  integer, parameter :: CONTAINER_ERR_UNPACK     = 6
  integer, parameter :: CONTAINER_ERR_VALUE      = 7

  !--- Abstract extensibility interface for custom hashable user types ---
  type, abstract :: hashable_t
  contains
    procedure(hashable_equals_iface), deferred, pass(self) :: equals
    procedure(hashable_hash_iface),   deferred, pass(self) :: hash
    procedure(hashable_repr_iface),   deferred, pass(self) :: repr
  end type hashable_t

  abstract interface
    function hashable_equals_iface(self, other) result(eq)
      import :: hashable_t
      class(hashable_t), intent(in) :: self
      class(*), intent(in)          :: other
      logical                       :: eq
    end function hashable_equals_iface

    function hashable_hash_iface(self) result(h)
      import :: hashable_t, i8
      class(hashable_t), intent(in) :: self
      integer(i8)                   :: h
    end function hashable_hash_iface

    function hashable_repr_iface(self) result(s)
      import :: hashable_t, string_t
      class(hashable_t), intent(in) :: self
      type(string_t)                :: s
    end function hashable_repr_iface
  end interface

  !--- Unlimited-polymorphic dynamic value box (`any_t`) ---
  type :: any_t
    private
    class(*), allocatable :: val_
  contains
    private

    !--- Value assignment (explicit deep copy for cross-compiler safety) ---
    generic, public               :: assignment(=) => any_assign_any, &
                                                      any_assign_i1, any_assign_i2, &
                                                      any_assign_i4, any_assign_i8, &
                                                      any_assign_r4, any_assign_r8, &
#ifdef FORTRAN_CONTAINER_HAS_REAL128
                                                      any_assign_r16, any_assign_c16, &
#endif
                                                      any_assign_c4, any_assign_c8, &
                                                      any_assign_logical, any_assign_char, &
                                                      any_assign_string, any_assign_list, &
                                                      any_assign_tuple, any_assign_dict, &
                                                      any_assign_set, any_assign_deque, &
                                                      any_assign_stack, any_assign_queue
    procedure, private, pass(lhs) :: any_assign_any
    procedure, private, pass(lhs) :: any_assign_i1, any_assign_i2, any_assign_i4, any_assign_i8
    procedure, private, pass(lhs) :: any_assign_r4, any_assign_r8, any_assign_c4, any_assign_c8
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    procedure, private, pass(lhs) :: any_assign_r16, any_assign_c16
#endif
    procedure, private, pass(lhs) :: any_assign_logical, any_assign_char, any_assign_string
    procedure, private, pass(lhs) :: any_assign_list, any_assign_tuple
    procedure, private, pass(lhs) :: any_assign_dict, any_assign_set
    procedure, private, pass(lhs) :: any_assign_deque, any_assign_stack, any_assign_queue

    !--- Relational operators ---
    generic, public               :: operator(==) => any_eq
    procedure, private, pass(lhs) :: any_eq
    generic, public               :: operator(/=) => any_ne
    procedure, private, pass(lhs) :: any_ne
    generic, public               :: operator(<)  => any_lt
    procedure, private, pass(lhs) :: any_lt
    generic, public               :: operator(<=) => any_le
    procedure, private, pass(lhs) :: any_le
    generic, public               :: operator(>)  => any_gt
    procedure, private, pass(lhs) :: any_gt
    generic, public               :: operator(>=) => any_ge
    procedure, private, pass(lhs) :: any_ge

    !--- Type predicates & metadata ---
    procedure, public, pass(self) :: is_none     => any_is_none
    procedure, public, pass(self) :: is_int      => any_is_int
    procedure, public, pass(self) :: is_real     => any_is_real
    procedure, public, pass(self) :: is_complex  => any_is_complex
    procedure, public, pass(self) :: is_logical  => any_is_logical
    procedure, public, pass(self) :: is_string   => any_is_string
    procedure, public, pass(self) :: is_list     => any_is_list
    procedure, public, pass(self) :: is_tuple    => any_is_tuple
    procedure, public, pass(self) :: is_dict     => any_is_dict
    procedure, public, pass(self) :: is_set      => any_is_set
    procedure, public, pass(self) :: is_deque    => any_is_deque
    procedure, public, pass(self) :: is_stack    => any_is_stack
    procedure, public, pass(self) :: is_queue    => any_is_queue
    procedure, public, pass(self) :: is_hashable => any_is_hashable
    procedure, public, pass(self) :: type_name   => any_type_name

    !--- Typed extraction ---
    generic, public               :: get => any_get_i1, any_get_i2, any_get_i4, any_get_i8, &
                                            any_get_r4, any_get_r8, &
#ifdef FORTRAN_CONTAINER_HAS_REAL128
                                            any_get_r16, any_get_c16, &
#endif
                                            any_get_c4, any_get_c8, &
                                            any_get_logical, any_get_char, any_get_string, &
                                            any_get_list, any_get_tuple, any_get_dict, any_get_set, &
                                            any_get_deque, any_get_stack, any_get_queue
    procedure, private, pass(self) :: any_get_i1, any_get_i2, any_get_i4, any_get_i8
    procedure, private, pass(self) :: any_get_r4, any_get_r8, any_get_c4, any_get_c8
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    procedure, private, pass(self) :: any_get_r16, any_get_c16
#endif
    procedure, private, pass(self) :: any_get_logical, any_get_char, any_get_string
    procedure, private, pass(self) :: any_get_list, any_get_tuple
    procedure, private, pass(self) :: any_get_dict, any_get_set
    procedure, private, pass(self) :: any_get_deque, any_get_stack, any_get_queue

    procedure, public, pass(self) :: get_raw    => any_get_raw
    procedure, public, pass(self) :: ref        => any_ref

    !--- Convenience extraction functions ---
    procedure, public, pass(self) :: as_int       => any_as_int
    procedure, public, pass(self) :: as_int64     => any_as_int64
    procedure, public, pass(self) :: as_real      => any_as_real
    procedure, public, pass(self) :: as_real64    => any_as_real64
    procedure, public, pass(self) :: as_complex   => any_as_complex
    procedure, public, pass(self) :: as_complex64 => any_as_complex64
    procedure, public, pass(self) :: as_logical   => any_as_logical
    procedure, public, pass(self) :: as_string    => any_as_string
    procedure, public, pass(self) :: as_list      => any_as_list
    procedure, public, pass(self) :: as_tuple     => any_as_tuple
    procedure, public, pass(self) :: as_dict      => any_as_dict
    procedure, public, pass(self) :: as_set       => any_as_set
    procedure, public, pass(self) :: as_deque     => any_as_deque
    procedure, public, pass(self) :: as_stack     => any_as_stack
    procedure, public, pass(self) :: as_queue     => any_as_queue

    !--- Hashing, formatting & clearing ---
    procedure, public, pass(self) :: hash  => any_hash
    procedure, public, pass(self) :: repr  => any_repr
    procedure, public, pass(self) :: str   => any_str
    procedure, public, pass(self) :: clear => any_clear

    !--- DTIO ---
    generic, public               :: write(formatted) => any_write_formatted
    procedure, private, pass(dtv) :: any_write_formatted
  end type any_t

  !--- Mutable Python-like dynamic list (`list_t`) ---
  type :: list_t
    private
    integer                   :: size_ = 0
    type(any_t), allocatable  :: data_(:)
  contains
    private

    !--- Inspection & indexing ---
    procedure, public, pass(self) :: len      => list_len
    procedure, public, pass(self) :: capacity => list_capacity
    procedure, public, pass(self) :: is_empty => list_is_empty
    procedure, public, pass(self) :: at       => list_at
    procedure, public, pass(self) :: front    => list_front
    procedure, public, pass(self) :: back     => list_back
    procedure, public, pass(self) :: ref      => list_ref
    procedure, public, pass(self) :: get_raw  => list_get_raw

    generic, public               :: get => list_get_i1, list_get_i2, list_get_i4, list_get_i8, &
                                            list_get_r4, list_get_r8, &
#ifdef FORTRAN_CONTAINER_HAS_REAL128
                                            list_get_r16, list_get_c16, &
#endif
                                            list_get_c4, list_get_c8, &
                                            list_get_logical, list_get_char, list_get_string, &
                                            list_get_any, list_get_list, list_get_tuple
    procedure, private, pass(self) :: list_get_i1, list_get_i2, list_get_i4, list_get_i8
    procedure, private, pass(self) :: list_get_r4, list_get_r8, list_get_c4, list_get_c8
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    procedure, private, pass(self) :: list_get_r16, list_get_c16
#endif
    procedure, private, pass(self) :: list_get_logical, list_get_char, list_get_string
    procedure, private, pass(self) :: list_get_any, list_get_list, list_get_tuple
    procedure, public, pass(self)  :: get_int     => list_get_int
    procedure, public, pass(self)  :: get_int64   => list_get_int64
    procedure, public, pass(self)  :: get_real    => list_get_real
    procedure, public, pass(self)  :: get_real64  => list_get_real64
    procedure, public, pass(self)  :: get_logical => list_get_logical_fn
    procedure, public, pass(self)  :: get_str     => list_get_str

    !--- Search & queries ---
    procedure, public, pass(self) :: contains => list_contains
    procedure, public, pass(self) :: index    => list_index
    procedure, public, pass(self) :: count    => list_count

    !--- Mutators ---
    procedure, public, pass(self) :: append => list_append
    generic, public               :: extend => list_extend_list, list_extend_tuple, list_extend_any_arr
    procedure, private, pass(self) :: list_extend_list, list_extend_tuple, list_extend_any_arr
    procedure, public, pass(self) :: insert        => list_insert
    procedure, public, pass(self) :: set           => list_set
    procedure, public, pass(self) :: pop           => list_pop
    procedure, public, pass(self) :: remove        => list_remove
    procedure, public, pass(self) :: erase         => list_erase
    procedure, public, pass(self) :: clear         => list_clear
    procedure, public, pass(self) :: reverse       => list_reverse
    procedure, public, pass(self) :: sort          => list_sort
    procedure, public, pass(self) :: reserve       => list_reserve
    procedure, public, pass(self) :: shrink_to_fit => list_shrink_to_fit

    !--- Copy, slice, conversion & formatting ---
    procedure, public, pass(self) :: copy     => list_copy
    procedure, public, pass(self) :: slice    => list_slice
    procedure, public, pass(self) :: to_tuple => list_to_tuple
    procedure, public, pass(self) :: repr     => list_repr

    !--- Operators ---
    generic, public               :: assignment(=) => list_assign_list
    procedure, private, pass(lhs) :: list_assign_list
    generic, public               :: operator(//) => list_concat
    procedure, private, pass(lhs) :: list_concat
    generic, public               :: operator(*)  => list_mul_int, int_mul_list
    procedure, private, pass(lhs) :: list_mul_int
    procedure, private, pass(rhs) :: int_mul_list
    generic, public               :: operator(==) => list_eq
    procedure, private, pass(lhs) :: list_eq
    generic, public               :: operator(/=) => list_ne
    procedure, private, pass(lhs) :: list_ne
    generic, public               :: operator(<)  => list_lt
    procedure, private, pass(lhs) :: list_lt
    generic, public               :: operator(<=) => list_le
    procedure, private, pass(lhs) :: list_le
    generic, public               :: operator(>)  => list_gt
    procedure, private, pass(lhs) :: list_gt
    generic, public               :: operator(>=) => list_ge
    procedure, private, pass(lhs) :: list_ge

    !--- DTIO ---
    generic, public               :: write(formatted) => list_write_formatted
    procedure, private, pass(dtv) :: list_write_formatted
  end type list_t

  !--- Immutable Python-like sequence (`tuple_t`) ---
  type :: tuple_t
    private
    type(any_t), allocatable :: data_(:)
  contains
    private

    !--- Inspection & indexing ---
    procedure, public, pass(self) :: len      => tuple_len
    procedure, public, pass(self) :: is_empty => tuple_is_empty
    procedure, public, pass(self) :: at       => tuple_at
    procedure, public, pass(self) :: front    => tuple_front
    procedure, public, pass(self) :: back     => tuple_back
    procedure, public, pass(self) :: ref      => tuple_ref
    procedure, public, pass(self) :: get_raw  => tuple_get_raw

    generic, public               :: get => tuple_get_i1, tuple_get_i2, tuple_get_i4, tuple_get_i8, &
                                            tuple_get_r4, tuple_get_r8, &
#ifdef FORTRAN_CONTAINER_HAS_REAL128
                                            tuple_get_r16, tuple_get_c16, &
#endif
                                            tuple_get_c4, tuple_get_c8, &
                                            tuple_get_logical, tuple_get_char, tuple_get_string, &
                                            tuple_get_any, tuple_get_list, tuple_get_tuple
    procedure, private, pass(self) :: tuple_get_i1, tuple_get_i2, tuple_get_i4, tuple_get_i8
    procedure, private, pass(self) :: tuple_get_r4, tuple_get_r8, tuple_get_c4, tuple_get_c8
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    procedure, private, pass(self) :: tuple_get_r16, tuple_get_c16
#endif
    procedure, private, pass(self) :: tuple_get_logical, tuple_get_char, tuple_get_string
    procedure, private, pass(self) :: tuple_get_any, tuple_get_list, tuple_get_tuple
    procedure, public, pass(self)  :: get_int     => tuple_get_int
    procedure, public, pass(self)  :: get_int64   => tuple_get_int64
    procedure, public, pass(self)  :: get_real    => tuple_get_real
    procedure, public, pass(self)  :: get_real64  => tuple_get_real64
    procedure, public, pass(self)  :: get_logical => tuple_get_logical_fn
    procedure, public, pass(self)  :: get_str     => tuple_get_str

    !--- Search, slicing, unpacking & conversion ---
    procedure, public, pass(self) :: contains    => tuple_contains
    procedure, public, pass(self) :: index       => tuple_index
    procedure, public, pass(self) :: count       => tuple_count
    procedure, public, pass(self) :: slice       => tuple_slice
    procedure, public, pass(self) :: unpack      => tuple_unpack
    procedure, public, pass(self) :: to_list     => tuple_to_list
    procedure, public, pass(self) :: is_hashable => tuple_is_hashable
    procedure, public, pass(self) :: hash        => tuple_hash
    procedure, public, pass(self) :: repr        => tuple_repr

    !--- Operators ---
    generic, public               :: assignment(=) => tuple_assign_tuple
    procedure, private, pass(lhs) :: tuple_assign_tuple
    generic, public               :: operator(//) => tuple_concat
    procedure, private, pass(lhs) :: tuple_concat
    generic, public               :: operator(*)  => tuple_mul_int, int_mul_tuple
    procedure, private, pass(lhs) :: tuple_mul_int
    procedure, private, pass(rhs) :: int_mul_tuple
    generic, public               :: operator(==) => tuple_eq
    procedure, private, pass(lhs) :: tuple_eq
    generic, public               :: operator(/=) => tuple_ne
    procedure, private, pass(lhs) :: tuple_ne
    generic, public               :: operator(<)  => tuple_lt
    procedure, private, pass(lhs) :: tuple_lt
    generic, public               :: operator(<=) => tuple_le
    procedure, private, pass(lhs) :: tuple_le
    generic, public               :: operator(>)  => tuple_gt
    procedure, private, pass(lhs) :: tuple_gt
    generic, public               :: operator(>=) => tuple_ge
    procedure, private, pass(lhs) :: tuple_ge

    !--- DTIO ---
    generic, public               :: write(formatted) => tuple_write_formatted
    procedure, private, pass(dtv) :: tuple_write_formatted
  end type tuple_t

  !--- Internal entry types for compact hash tables ---
  type :: dict_entry_t
    type(any_t) :: key
    type(any_t) :: val
    integer(i8) :: hash  = 0_i8
    logical     :: alive = .false.
  end type dict_entry_t

  type :: set_entry_t
    type(any_t) :: val
    integer(i8) :: hash  = 0_i8
    logical     :: alive = .false.
  end type set_entry_t

  !--- Python 3.7+ insertion-ordered hash dictionary (`dict_t`) ---
  type :: dict_t
    private
    integer                         :: count_    = 0
    integer                         :: nentries_ = 0
    integer                         :: used_     = 0
    integer, allocatable            :: indices_(:)
    type(dict_entry_t), allocatable :: entries_(:)
  contains
    private

    !--- Inspection & lookup ---
    procedure, public, pass(self) :: len      => dict_len
    procedure, public, pass(self) :: is_empty => dict_is_empty
    procedure, public, pass(self) :: contains => dict_contains
    procedure, public, pass(self) :: has_key  => dict_contains
    procedure, public, pass(self) :: at       => dict_at
    procedure, public, pass(self) :: ref      => dict_ref
    procedure, public, pass(self) :: get_raw  => dict_get_raw

    generic, public               :: get => dict_get_i1, dict_get_i2, dict_get_i4, dict_get_i8, &
                                            dict_get_r4, dict_get_r8, &
#ifdef FORTRAN_CONTAINER_HAS_REAL128
                                            dict_get_r16, dict_get_c16, &
#endif
                                            dict_get_c4, dict_get_c8, &
                                            dict_get_logical, dict_get_char, dict_get_string, &
                                            dict_get_any, dict_get_list, dict_get_tuple, &
                                            dict_get_dict, dict_get_set, &
                                            dict_get_deque, dict_get_stack, dict_get_queue
    procedure, private, pass(self) :: dict_get_i1, dict_get_i2, dict_get_i4, dict_get_i8
    procedure, private, pass(self) :: dict_get_r4, dict_get_r8, dict_get_c4, dict_get_c8
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    procedure, private, pass(self) :: dict_get_r16, dict_get_c16
#endif
    procedure, private, pass(self) :: dict_get_logical, dict_get_char, dict_get_string
    procedure, private, pass(self) :: dict_get_any, dict_get_list, dict_get_tuple
    procedure, private, pass(self) :: dict_get_dict, dict_get_set
    procedure, private, pass(self) :: dict_get_deque, dict_get_stack, dict_get_queue

    procedure, public, pass(self)  :: get_int     => dict_get_int
    procedure, public, pass(self)  :: get_int64   => dict_get_int64
    procedure, public, pass(self)  :: get_real    => dict_get_real
    procedure, public, pass(self)  :: get_real64  => dict_get_real64
    procedure, public, pass(self)  :: get_logical => dict_get_logical_fn
    procedure, public, pass(self)  :: get_str     => dict_get_str

    !--- Mutators ---
    procedure, public, pass(self) :: set        => dict_set
    procedure, public, pass(self) :: setdefault => dict_setdefault
    procedure, public, pass(self) :: pop        => dict_pop
    procedure, public, pass(self) :: popitem    => dict_popitem
    procedure, public, pass(self) :: erase      => dict_erase
    procedure, public, pass(self) :: clear      => dict_clear
    procedure, public, pass(self) :: update     => dict_update

    !--- Views, copy & formatting ---
    procedure, public, pass(self) :: keys   => dict_keys
    procedure, public, pass(self) :: values => dict_values
    procedure, public, pass(self) :: items  => dict_items
    procedure, public, pass(self) :: copy   => dict_copy
    procedure, public, pass(self) :: repr   => dict_repr

    !--- Operators ---
    generic, public               :: assignment(=) => dict_assign_dict
    procedure, private, pass(lhs) :: dict_assign_dict
    generic, public               :: operator(//) => dict_merge
    procedure, private, pass(lhs) :: dict_merge
    generic, public               :: operator(==) => dict_eq
    procedure, private, pass(lhs) :: dict_eq
    generic, public               :: operator(/=) => dict_ne
    procedure, private, pass(lhs) :: dict_ne

    !--- DTIO ---
    generic, public               :: write(formatted) => dict_write_formatted
    procedure, private, pass(dtv) :: dict_write_formatted
  end type dict_t

  !--- Python-like insertion-ordered hash set (`set_t`) ---
  type :: set_t
    private
    integer                        :: count_    = 0
    integer                        :: nentries_ = 0
    integer                        :: used_     = 0
    integer, allocatable           :: indices_(:)
    type(set_entry_t), allocatable :: entries_(:)
  contains
    private

    !--- Inspection ---
    procedure, public, pass(self) :: len      => set_len
    procedure, public, pass(self) :: is_empty => set_is_empty
    procedure, public, pass(self) :: contains => set_contains

    !--- Mutators ---
    procedure, public, pass(self) :: add     => set_add
    procedure, public, pass(self) :: remove  => set_remove
    procedure, public, pass(self) :: discard => set_discard
    procedure, public, pass(self) :: pop     => set_pop
    procedure, public, pass(self) :: clear   => set_clear
    procedure, public, pass(self) :: update  => set_update

    !--- Set algebra ---
    procedure, public, pass(lhs) :: union                => set_union
    procedure, public, pass(lhs) :: intersection         => set_intersection
    procedure, public, pass(lhs) :: difference           => set_difference
    procedure, public, pass(lhs) :: symmetric_difference => set_symmetric_difference
    procedure, public, pass(lhs) :: is_subset            => set_is_subset
    procedure, public, pass(lhs) :: is_superset          => set_is_superset
    procedure, public, pass(lhs) :: is_disjoint          => set_is_disjoint

    !--- Conversions, copy & formatting ---
    procedure, public, pass(self) :: copy     => set_copy
    procedure, public, pass(self) :: to_list  => set_to_list
    procedure, public, pass(self) :: to_tuple => set_to_tuple
    procedure, public, pass(self) :: repr     => set_repr

    !--- Operators ---
    generic, public               :: assignment(=) => set_assign_set
    procedure, private, pass(lhs) :: set_assign_set
    generic, public               :: operator(==) => set_eq
    procedure, private, pass(lhs) :: set_eq
    generic, public               :: operator(/=) => set_ne
    procedure, private, pass(lhs) :: set_ne
    generic, public               :: operator(<=) => is_subset
    generic, public               :: operator(<)  => set_is_proper_subset
    procedure, private, pass(lhs) :: set_is_proper_subset
    generic, public               :: operator(>=) => is_superset
    generic, public               :: operator(>)  => set_is_proper_superset
    procedure, private, pass(lhs) :: set_is_proper_superset
    generic, public               :: operator(+)  => union
    generic, public               :: operator(*)  => intersection
    generic, public               :: operator(-)  => difference

    !--- DTIO ---
    generic, public               :: write(formatted) => set_write_formatted
    procedure, private, pass(dtv) :: set_write_formatted
  end type set_t

  !--- Python collections.deque-style O(1) double-ended queue (`deque_t`) ---
  type :: deque_t
    private
    integer                  :: head_   = 1
    integer                  :: size_   = 0
    integer                  :: maxlen_ = -1
    type(any_t), allocatable :: data_(:)
  contains
    private

    !--- Initialization & inspection ---
    procedure, public, pass(self) :: init     => deque_init
    procedure, public, pass(self) :: len      => deque_len
    procedure, public, pass(self) :: maxlen   => deque_maxlen
    procedure, public, pass(self) :: is_empty => deque_is_empty
    procedure, public, pass(self) :: is_full  => deque_is_full
    procedure, public, pass(self) :: at       => deque_at
    procedure, public, pass(self) :: front    => deque_front
    procedure, public, pass(self) :: back     => deque_back
    procedure, public, pass(self) :: ref      => deque_ref

    generic, public               :: get => deque_get_any, deque_get_i4, deque_get_i8, &
                                            deque_get_r4, deque_get_r8, &
                                            deque_get_logical, deque_get_string
    procedure, private, pass(self) :: deque_get_any, deque_get_i4, deque_get_i8
    procedure, private, pass(self) :: deque_get_r4, deque_get_r8
    procedure, private, pass(self) :: deque_get_logical, deque_get_string

    procedure, public, pass(self) :: get_int    => deque_get_int
    procedure, public, pass(self) :: get_int64  => deque_get_int64
    procedure, public, pass(self) :: get_real64 => deque_get_real64
    procedure, public, pass(self) :: get_str    => deque_get_str

    !--- Mutators ---
    procedure, public, pass(self) :: set         => deque_set
    procedure, public, pass(self) :: append      => deque_append
    procedure, public, pass(self) :: append_left => deque_append_left
    generic, public               :: extend      => deque_extend_list, deque_extend_deque
    procedure, private, pass(self) :: deque_extend_list, deque_extend_deque
    procedure, public, pass(self) :: extend_left => deque_extend_left_list
    procedure, public, pass(self) :: pop         => deque_pop
    procedure, public, pass(self) :: pop_left    => deque_pop_left
    procedure, public, pass(self) :: rotate      => deque_rotate
    procedure, public, pass(self) :: reverse     => deque_reverse
    procedure, public, pass(self) :: remove      => deque_remove
    procedure, public, pass(self) :: clear       => deque_clear

    !--- Search, copy & conversions ---
    procedure, public, pass(self) :: contains => deque_contains
    procedure, public, pass(self) :: count    => deque_count
    procedure, public, pass(self) :: copy     => deque_copy
    procedure, public, pass(self) :: to_list  => deque_to_list
    procedure, public, pass(self) :: to_tuple => deque_to_tuple
    procedure, public, pass(self) :: repr     => deque_repr

    !--- Operators ---
    generic, public               :: assignment(=) => deque_assign_deque
    procedure, private, pass(lhs) :: deque_assign_deque
    generic, public               :: operator(==) => deque_eq
    procedure, private, pass(lhs) :: deque_eq
    generic, public               :: operator(/=) => deque_ne
    procedure, private, pass(lhs) :: deque_ne

    !--- DTIO ---
    generic, public               :: write(formatted) => deque_write_formatted
    procedure, private, pass(dtv) :: deque_write_formatted
  end type deque_t

  !--- LIFO Stack (`stack_t`) ---
  type :: stack_t
    private
    type(deque_t) :: dq_
  contains
    private

    procedure, public, pass(self) :: len      => stack_len
    procedure, public, pass(self) :: is_empty => stack_is_empty
    procedure, public, pass(self) :: push     => stack_push
    procedure, public, pass(self) :: pop      => stack_pop
    procedure, public, pass(self) :: top      => stack_top
    procedure, public, pass(self) :: peek     => stack_top
    procedure, public, pass(self) :: clear    => stack_clear
    procedure, public, pass(self) :: copy     => stack_copy
    procedure, public, pass(self) :: to_list  => stack_to_list
    procedure, public, pass(self) :: repr     => stack_repr

    generic, public               :: assignment(=) => stack_assign_stack
    procedure, private, pass(lhs) :: stack_assign_stack
    generic, public               :: operator(==) => stack_eq
    procedure, private, pass(lhs) :: stack_eq
    generic, public               :: operator(/=) => stack_ne
    procedure, private, pass(lhs) :: stack_ne

    generic, public               :: write(formatted) => stack_write_formatted
    procedure, private, pass(dtv) :: stack_write_formatted
  end type stack_t

  !--- FIFO Queue (`queue_t`) ---
  type :: queue_t
    private
    type(deque_t) :: dq_
  contains
    private

    procedure, public, pass(self) :: len      => queue_len
    procedure, public, pass(self) :: is_empty => queue_is_empty
    procedure, public, pass(self) :: push     => queue_push
    procedure, public, pass(self) :: enqueue  => queue_push
    procedure, public, pass(self) :: pop      => queue_pop
    procedure, public, pass(self) :: dequeue  => queue_pop
    procedure, public, pass(self) :: front    => queue_front
    procedure, public, pass(self) :: peek     => queue_front
    procedure, public, pass(self) :: back     => queue_back
    procedure, public, pass(self) :: clear    => queue_clear
    procedure, public, pass(self) :: copy     => queue_copy
    procedure, public, pass(self) :: to_list  => queue_to_list
    procedure, public, pass(self) :: repr     => queue_repr

    generic, public               :: assignment(=) => queue_assign_queue
    procedure, private, pass(lhs) :: queue_assign_queue
    generic, public               :: operator(==) => queue_eq
    procedure, private, pass(lhs) :: queue_eq
    generic, public               :: operator(/=) => queue_ne
    procedure, private, pass(lhs) :: queue_ne

    generic, public               :: write(formatted) => queue_write_formatted
    procedure, private, pass(dtv) :: queue_write_formatted
  end type queue_t

  !--- Generic constructors ---
  interface list
    module procedure list_empty
    module procedure list_from_any_arr
    module procedure list_from_tuple
    module procedure list_from_i4_arr
    module procedure list_from_i8_arr
    module procedure list_from_r4_arr
    module procedure list_from_r8_arr
    module procedure list_from_str_arr
  end interface list

  interface tuple
    module procedure tuple_empty
    module procedure tuple_from_any_arr
    module procedure tuple_from_list
    module procedure tuple_from_i4_arr
    module procedure tuple_from_i8_arr
    module procedure tuple_from_r4_arr
    module procedure tuple_from_r8_arr
    module procedure tuple_from_str_arr
  end interface tuple

  interface dict
    module procedure dict_empty
    module procedure dict_from_items
  end interface dict

  interface set
    module procedure set_empty
    module procedure set_from_any_arr
    module procedure set_from_list
    module procedure set_from_tuple
    module procedure set_from_i4_arr
    module procedure set_from_i8_arr
    module procedure set_from_str_arr
  end interface set

  interface deque
    module procedure deque_empty
    module procedure deque_from_any_arr
    module procedure deque_from_list
    module procedure deque_from_tuple
  end interface deque

  !===========================================================================
  ! Separate module procedure interfaces (implemented in src/submodules/)
  !===========================================================================

  !--- Submodule: container_helpers (private internal utilities) ---
  interface
    module pure function normalize_index(idx, n) result(norm)
      integer, intent(in) :: idx, n
      integer             :: norm
    end function normalize_index

    module pure subroutine compute_slice_bounds(n, start, end, step, s, e, st, count)
      integer, intent(in)           :: n
      integer, intent(in), optional :: start, end, step
      integer, intent(out)          :: s, e, st, count
    end subroutine compute_slice_bounds

    module pure function hash_mix_i8(x) result(h)
      integer(i8), intent(in) :: x
      integer(i8)             :: h
    end function hash_mix_i8

    module pure function hash_combine_i8(seed, val) result(h)
      integer(i8), intent(in) :: seed, val
      integer(i8)             :: h
    end function hash_combine_i8

    module pure function hash_bytes_char(s) result(h)
      character(len=*), intent(in) :: s
      integer(i8)                  :: h
    end function hash_bytes_char

    module pure function next_capacity(current, required) result(cap)
      integer, intent(in) :: current, required
      integer             :: cap
    end function next_capacity

    module pure function quote_repr_string(s) result(out)
      character(len=*), intent(in) :: s
      type(string_t)               :: out
    end function quote_repr_string
  end interface

  !--- Submodule: container_any ---
  interface
    module function any(val) result(res)
      class(*), intent(in) :: val
      type(any_t)          :: res
    end function any

    module function none_val() result(res)
      type(any_t) :: res
    end function none_val

    module recursive subroutine any_assign_any(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      class(any_t), intent(in)    :: rhs
    end subroutine any_assign_any

    module subroutine any_assign_i1(lhs, rhs)
      class(any_t), intent(out) :: lhs
      integer(i1), intent(in)   :: rhs
    end subroutine any_assign_i1

    module subroutine any_assign_i2(lhs, rhs)
      class(any_t), intent(out) :: lhs
      integer(i2), intent(in)   :: rhs
    end subroutine any_assign_i2

    module subroutine any_assign_i4(lhs, rhs)
      class(any_t), intent(out) :: lhs
      integer(i4), intent(in)   :: rhs
    end subroutine any_assign_i4

    module subroutine any_assign_i8(lhs, rhs)
      class(any_t), intent(out) :: lhs
      integer(i8), intent(in)   :: rhs
    end subroutine any_assign_i8

    module subroutine any_assign_r4(lhs, rhs)
      class(any_t), intent(out) :: lhs
      real(r4), intent(in)      :: rhs
    end subroutine any_assign_r4

    module subroutine any_assign_r8(lhs, rhs)
      class(any_t), intent(out) :: lhs
      real(r8), intent(in)      :: rhs
    end subroutine any_assign_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
    module subroutine any_assign_r16(lhs, rhs)
      class(any_t), intent(out) :: lhs
      real(r16), intent(in)     :: rhs
    end subroutine any_assign_r16

    module subroutine any_assign_c16(lhs, rhs)
      class(any_t), intent(out) :: lhs
      complex(r16), intent(in)  :: rhs
    end subroutine any_assign_c16
#endif

    module subroutine any_assign_c4(lhs, rhs)
      class(any_t), intent(out) :: lhs
      complex(r4), intent(in)   :: rhs
    end subroutine any_assign_c4

    module subroutine any_assign_c8(lhs, rhs)
      class(any_t), intent(out) :: lhs
      complex(r8), intent(in)   :: rhs
    end subroutine any_assign_c8

    module subroutine any_assign_logical(lhs, rhs)
      class(any_t), intent(out) :: lhs
      logical, intent(in)       :: rhs
    end subroutine any_assign_logical

    module subroutine any_assign_char(lhs, rhs)
      class(any_t), intent(out)    :: lhs
      character(len=*), intent(in) :: rhs
    end subroutine any_assign_char

    module subroutine any_assign_string(lhs, rhs)
      class(any_t), intent(out)  :: lhs
      type(string_t), intent(in) :: rhs
    end subroutine any_assign_string

    module recursive subroutine any_assign_list(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      type(list_t), intent(in)    :: rhs
    end subroutine any_assign_list

    module recursive subroutine any_assign_tuple(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      type(tuple_t), intent(in)   :: rhs
    end subroutine any_assign_tuple

    module recursive subroutine any_assign_dict(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      type(dict_t), intent(in)    :: rhs
    end subroutine any_assign_dict

    module recursive subroutine any_assign_set(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      type(set_t), intent(in)     :: rhs
    end subroutine any_assign_set

    module recursive subroutine any_assign_deque(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      type(deque_t), intent(in)   :: rhs
    end subroutine any_assign_deque

    module recursive subroutine any_assign_stack(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      type(stack_t), intent(in)   :: rhs
    end subroutine any_assign_stack

    module recursive subroutine any_assign_queue(lhs, rhs)
      class(any_t), intent(inout) :: lhs
      type(queue_t), intent(in)   :: rhs
    end subroutine any_assign_queue

    module recursive subroutine any_compare(lhs, rhs, cmp, stat)
      class(any_t), intent(in) :: lhs, rhs
      integer, intent(out)     :: cmp, stat
    end subroutine any_compare

    module recursive function any_eq(lhs, rhs) result(eq)
      class(any_t), intent(in) :: lhs, rhs
      logical                  :: eq
    end function any_eq

    module recursive function any_ne(lhs, rhs) result(ne)
      class(any_t), intent(in) :: lhs, rhs
      logical                  :: ne
    end function any_ne

    module recursive function any_lt(lhs, rhs) result(lt)
      class(any_t), intent(in) :: lhs, rhs
      logical                  :: lt
    end function any_lt

    module recursive function any_le(lhs, rhs) result(le)
      class(any_t), intent(in) :: lhs, rhs
      logical                  :: le
    end function any_le

    module recursive function any_gt(lhs, rhs) result(gt)
      class(any_t), intent(in) :: lhs, rhs
      logical                  :: gt
    end function any_gt

    module recursive function any_ge(lhs, rhs) result(ge)
      class(any_t), intent(in) :: lhs, rhs
      logical                  :: ge
    end function any_ge

    module pure function any_is_none(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_none

    module pure function any_is_int(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_int

    module pure function any_is_real(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_real

    module pure function any_is_complex(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_complex

    module pure function any_is_logical(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_logical

    module pure function any_is_string(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_string

    module pure function any_is_list(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_list

    module pure function any_is_tuple(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_tuple

    module pure function any_is_dict(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_dict

    module pure function any_is_set(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_set

    module pure function any_is_deque(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_deque

    module pure function any_is_stack(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_stack

    module pure function any_is_queue(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_queue

    module recursive function any_is_hashable(self) result(res)
      class(any_t), intent(in) :: self
      logical                  :: res
    end function any_is_hashable

    module function any_type_name(self) result(name)
      class(any_t), intent(in) :: self
      type(string_t)           :: name
    end function any_type_name

    module subroutine any_get_i1(self, val, stat)
      class(any_t), intent(in)       :: self
      integer(i1), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_i1

    module subroutine any_get_i2(self, val, stat)
      class(any_t), intent(in)       :: self
      integer(i2), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_i2

    module subroutine any_get_i4(self, val, stat)
      class(any_t), intent(in)       :: self
      integer(i4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_i4

    module subroutine any_get_i8(self, val, stat)
      class(any_t), intent(in)       :: self
      integer(i8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_i8

    module subroutine any_get_r4(self, val, stat)
      class(any_t), intent(in)       :: self
      real(r4), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_r4

    module subroutine any_get_r8(self, val, stat)
      class(any_t), intent(in)       :: self
      real(r8), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
    module subroutine any_get_r16(self, val, stat)
      class(any_t), intent(in)       :: self
      real(r16), intent(out)         :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_r16

    module subroutine any_get_c16(self, val, stat)
      class(any_t), intent(in)       :: self
      complex(r16), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_c16
#endif

    module subroutine any_get_c4(self, val, stat)
      class(any_t), intent(in)       :: self
      complex(r4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_c4

    module subroutine any_get_c8(self, val, stat)
      class(any_t), intent(in)       :: self
      complex(r8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_c8

    module subroutine any_get_logical(self, val, stat)
      class(any_t), intent(in)       :: self
      logical, intent(out)           :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_logical

    module subroutine any_get_char(self, val, stat)
      class(any_t), intent(in)                   :: self
      character(len=:), allocatable, intent(out) :: val
      integer, intent(out), optional             :: stat
    end subroutine any_get_char

    module subroutine any_get_string(self, val, stat)
      class(any_t), intent(in)       :: self
      type(string_t), intent(out)    :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_string

    module subroutine any_get_list(self, val, stat)
      class(any_t), intent(in)       :: self
      type(list_t), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_list

    module subroutine any_get_tuple(self, val, stat)
      class(any_t), intent(in)       :: self
      type(tuple_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_tuple

    module subroutine any_get_dict(self, val, stat)
      class(any_t), intent(in)       :: self
      type(dict_t), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_dict

    module subroutine any_get_set(self, val, stat)
      class(any_t), intent(in)       :: self
      type(set_t), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_set

    module subroutine any_get_deque(self, val, stat)
      class(any_t), intent(in)       :: self
      type(deque_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_deque

    module subroutine any_get_stack(self, val, stat)
      class(any_t), intent(in)       :: self
      type(stack_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_stack

    module subroutine any_get_queue(self, val, stat)
      class(any_t), intent(in)       :: self
      type(queue_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine any_get_queue

    module subroutine any_get_raw(self, val, stat)
      class(any_t), intent(in)           :: self
      class(*), allocatable, intent(out) :: val
      integer, intent(out), optional     :: stat
    end subroutine any_get_raw

    module function any_ref(self) result(ptr)
      class(any_t), intent(in), target :: self
      class(*), pointer                :: ptr
    end function any_ref

    module function any_as_int(self, default) result(val)
      class(any_t), intent(in)         :: self
      integer(i4), intent(in), optional :: default
      integer(i4)                      :: val
    end function any_as_int

    module function any_as_int64(self, default) result(val)
      class(any_t), intent(in)         :: self
      integer(i8), intent(in), optional :: default
      integer(i8)                      :: val
    end function any_as_int64

    module function any_as_real(self, default) result(val)
      class(any_t), intent(in)      :: self
      real(r4), intent(in), optional :: default
      real(r4)                      :: val
    end function any_as_real

    module function any_as_real64(self, default) result(val)
      class(any_t), intent(in)      :: self
      real(r8), intent(in), optional :: default
      real(r8)                      :: val
    end function any_as_real64

    module function any_as_complex(self, default) result(val)
      class(any_t), intent(in)         :: self
      complex(r4), intent(in), optional :: default
      complex(r4)                      :: val
    end function any_as_complex

    module function any_as_complex64(self, default) result(val)
      class(any_t), intent(in)         :: self
      complex(r8), intent(in), optional :: default
      complex(r8)                      :: val
    end function any_as_complex64

    module function any_as_logical(self, default) result(val)
      class(any_t), intent(in)     :: self
      logical, intent(in), optional :: default
      logical                      :: val
    end function any_as_logical

    module function any_as_string(self, default) result(val)
      class(any_t), intent(in)              :: self
      character(len=*), intent(in), optional :: default
      type(string_t)                        :: val
    end function any_as_string

    module function any_as_list(self) result(val)
      class(any_t), intent(in) :: self
      type(list_t)             :: val
    end function any_as_list

    module function any_as_tuple(self) result(val)
      class(any_t), intent(in) :: self
      type(tuple_t)            :: val
    end function any_as_tuple

    module function any_as_dict(self) result(val)
      class(any_t), intent(in) :: self
      type(dict_t)             :: val
    end function any_as_dict

    module function any_as_set(self) result(val)
      class(any_t), intent(in) :: self
      type(set_t)              :: val
    end function any_as_set

    module function any_as_deque(self) result(val)
      class(any_t), intent(in) :: self
      type(deque_t)            :: val
    end function any_as_deque

    module function any_as_stack(self) result(val)
      class(any_t), intent(in) :: self
      type(stack_t)            :: val
    end function any_as_stack

    module function any_as_queue(self) result(val)
      class(any_t), intent(in) :: self
      type(queue_t)            :: val
    end function any_as_queue

    module recursive function any_hash(self, stat) result(h)
      class(any_t), intent(in)       :: self
      integer, intent(out), optional :: stat
      integer(i8)                    :: h
    end function any_hash

    module recursive subroutine any_append_repr(self, buf)
      class(any_t), intent(in)      :: self
      type(string_t), intent(inout) :: buf
    end subroutine any_append_repr

    module recursive function any_repr(self) result(s)
      class(any_t), intent(in) :: self
      type(string_t)           :: s
    end function any_repr

    module recursive function any_str(self) result(s)
      class(any_t), intent(in) :: self
      type(string_t)           :: s
    end function any_str

    module subroutine any_clear(self)
      class(any_t), intent(inout) :: self
    end subroutine any_clear

    module subroutine any_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(any_t), intent(in)        :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine any_write_formatted
  end interface

  !--- Submodule: container_list ---
  interface
    module function list_empty() result(res)
      type(list_t) :: res
    end function list_empty

    module function list_get_int(self, idx, default) result(val)
      class(list_t), intent(in)         :: self
      integer, intent(in)               :: idx
      integer(i4), intent(in), optional :: default
      integer(i4)                       :: val
    end function list_get_int

    module function list_get_int64(self, idx, default) result(val)
      class(list_t), intent(in)         :: self
      integer, intent(in)               :: idx
      integer(i8), intent(in), optional :: default
      integer(i8)                       :: val
    end function list_get_int64

    module function list_get_real(self, idx, default) result(val)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      real(r4), intent(in), optional :: default
      real(r4)                       :: val
    end function list_get_real

    module function list_get_real64(self, idx, default) result(val)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      real(r8), intent(in), optional :: default
      real(r8)                       :: val
    end function list_get_real64

    module function list_get_logical_fn(self, idx, default) result(val)
      class(list_t), intent(in)     :: self
      integer, intent(in)           :: idx
      logical, intent(in), optional :: default
      logical                       :: val
    end function list_get_logical_fn

    module function list_get_str(self, idx, default) result(val)
      class(list_t), intent(in)              :: self
      integer, intent(in)                    :: idx
      character(len=*), intent(in), optional :: default
      type(string_t)                         :: val
    end function list_get_str

    module function list_from_any_arr(items) result(res)
      type(any_t), intent(in) :: items(:)
      type(list_t)            :: res
    end function list_from_any_arr

    module function list_from_tuple(tup) result(res)
      type(tuple_t), intent(in) :: tup
      type(list_t)              :: res
    end function list_from_tuple

    module function list_from_i4_arr(arr) result(res)
      integer(i4), intent(in) :: arr(:)
      type(list_t)            :: res
    end function list_from_i4_arr

    module function list_from_i8_arr(arr) result(res)
      integer(i8), intent(in) :: arr(:)
      type(list_t)            :: res
    end function list_from_i8_arr

    module function list_from_r4_arr(arr) result(res)
      real(r4), intent(in) :: arr(:)
      type(list_t)         :: res
    end function list_from_r4_arr

    module function list_from_r8_arr(arr) result(res)
      real(r8), intent(in) :: arr(:)
      type(list_t)         :: res
    end function list_from_r8_arr

    module function list_from_str_arr(arr) result(res)
      type(string_t), intent(in) :: arr(:)
      type(list_t)               :: res
    end function list_from_str_arr

    module function list_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
      class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
      type(list_t)                   :: res
    end function list_of

    module pure function list_len(self) result(n)
      class(list_t), intent(in) :: self
      integer                   :: n
    end function list_len

    module pure function list_capacity(self) result(cap)
      class(list_t), intent(in) :: self
      integer                   :: cap
    end function list_capacity

    module pure function list_is_empty(self) result(res)
      class(list_t), intent(in) :: self
      logical                   :: res
    end function list_is_empty

    module function list_at(self, idx) result(item)
      class(list_t), intent(in) :: self
      integer, intent(in)       :: idx
      type(any_t)               :: item
    end function list_at

    module function list_front(self) result(item)
      class(list_t), intent(in) :: self
      type(any_t)               :: item
    end function list_front

    module function list_back(self) result(item)
      class(list_t), intent(in) :: self
      type(any_t)               :: item
    end function list_back

    module function list_ref(self, idx) result(ptr)
      class(list_t), intent(in), target :: self
      integer, intent(in)               :: idx
      class(*), pointer                 :: ptr
    end function list_ref

    module subroutine list_get_raw(self, idx, val, stat)
      class(list_t), intent(in)          :: self
      integer, intent(in)                :: idx
      class(*), allocatable, intent(out) :: val
      integer, intent(out), optional     :: stat
    end subroutine list_get_raw

    module subroutine list_get_i1(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      integer(i1), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_i1

    module subroutine list_get_i2(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      integer(i2), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_i2

    module subroutine list_get_i4(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      integer(i4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_i4

    module subroutine list_get_i8(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      integer(i8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_i8

    module subroutine list_get_r4(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      real(r4), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_r4

    module subroutine list_get_r8(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      real(r8), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
    module subroutine list_get_r16(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      real(r16), intent(out)         :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_r16

    module subroutine list_get_c16(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      complex(r16), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_c16
#endif

    module subroutine list_get_c4(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      complex(r4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_c4

    module subroutine list_get_c8(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      complex(r8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_c8

    module subroutine list_get_logical(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      logical, intent(out)           :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_logical

    module subroutine list_get_char(self, idx, val, stat)
      class(list_t), intent(in)                  :: self
      integer, intent(in)                        :: idx
      character(len=:), allocatable, intent(out) :: val
      integer, intent(out), optional             :: stat
    end subroutine list_get_char

    module subroutine list_get_string(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      type(string_t), intent(out)    :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_string

    module subroutine list_get_any(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      type(any_t), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_any

    module subroutine list_get_list(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      type(list_t), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_list

    module subroutine list_get_tuple(self, idx, val, stat)
      class(list_t), intent(in)      :: self
      integer, intent(in)            :: idx
      type(tuple_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine list_get_tuple

    module function list_contains(self, val) result(found)
      class(list_t), intent(in) :: self
      class(*), intent(in)      :: val
      logical                   :: found
    end function list_contains

    module function list_index(self, val, start, end) result(idx)
      class(list_t), intent(in)     :: self
      class(*), intent(in)          :: val
      integer, intent(in), optional :: start, end
      integer                       :: idx
    end function list_index

    module function list_count(self, val) result(cnt)
      class(list_t), intent(in) :: self
      class(*), intent(in)      :: val
      integer                   :: cnt
    end function list_count

    module subroutine list_append(self, val)
      class(list_t), intent(inout) :: self
      class(*), intent(in)         :: val
    end subroutine list_append

    module subroutine list_extend_list(self, other)
      class(list_t), intent(inout) :: self
      type(list_t), intent(in)     :: other
    end subroutine list_extend_list

    module subroutine list_extend_tuple(self, other)
      class(list_t), intent(inout) :: self
      type(tuple_t), intent(in)    :: other
    end subroutine list_extend_tuple

    module subroutine list_extend_any_arr(self, items)
      class(list_t), intent(inout) :: self
      type(any_t), intent(in)      :: items(:)
    end subroutine list_extend_any_arr

    module subroutine list_insert(self, idx, val)
      class(list_t), intent(inout) :: self
      integer, intent(in)          :: idx
      class(*), intent(in)         :: val
    end subroutine list_insert

    module subroutine list_set(self, idx, val, stat)
      class(list_t), intent(inout)   :: self
      integer, intent(in)            :: idx
      class(*), intent(in)           :: val
      integer, intent(out), optional :: stat
    end subroutine list_set

    module subroutine list_pop(self, idx, val, stat)
      class(list_t), intent(inout)      :: self
      integer, intent(in), optional     :: idx
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional    :: stat
    end subroutine list_pop

    module subroutine list_remove(self, val, stat)
      class(list_t), intent(inout)   :: self
      class(*), intent(in)           :: val
      integer, intent(out), optional :: stat
    end subroutine list_remove

    module subroutine list_erase(self, start, end, stat)
      class(list_t), intent(inout)   :: self
      integer, intent(in)            :: start
      integer, intent(in), optional  :: end
      integer, intent(out), optional :: stat
    end subroutine list_erase

    module subroutine list_clear(self)
      class(list_t), intent(inout) :: self
    end subroutine list_clear

    module subroutine list_reverse(self)
      class(list_t), intent(inout) :: self
    end subroutine list_reverse

    module subroutine list_sort(self, reverse, stat)
      class(list_t), intent(inout)   :: self
      logical, intent(in), optional  :: reverse
      integer, intent(out), optional :: stat
    end subroutine list_sort

    module subroutine list_reserve(self, cap)
      class(list_t), intent(inout) :: self
      integer, intent(in)          :: cap
    end subroutine list_reserve

    module subroutine list_shrink_to_fit(self)
      class(list_t), intent(inout) :: self
    end subroutine list_shrink_to_fit

    module function list_copy(self) result(res)
      class(list_t), intent(in) :: self
      type(list_t)              :: res
    end function list_copy

    module function list_slice(self, start, end, step) result(res)
      class(list_t), intent(in)     :: self
      integer, intent(in), optional :: start, end, step
      type(list_t)                  :: res
    end function list_slice

    module function list_to_tuple(self) result(res)
      class(list_t), intent(in) :: self
      type(tuple_t)             :: res
    end function list_to_tuple

    module recursive subroutine list_append_repr(self, buf)
      class(list_t), intent(in)     :: self
      type(string_t), intent(inout) :: buf
    end subroutine list_append_repr

    module recursive function list_repr(self) result(s)
      class(list_t), intent(in) :: self
      type(string_t)            :: s
    end function list_repr

    module recursive subroutine list_assign_list(lhs, rhs)
      class(list_t), intent(inout) :: lhs
      class(list_t), intent(in)    :: rhs
    end subroutine list_assign_list

    module function list_concat(lhs, rhs) result(res)
      class(list_t), intent(in) :: lhs, rhs
      type(list_t)              :: res
    end function list_concat

    module function list_mul_int(lhs, n) result(res)
      class(list_t), intent(in) :: lhs
      integer, intent(in)       :: n
      type(list_t)              :: res
    end function list_mul_int

    module function int_mul_list(n, rhs) result(res)
      integer, intent(in)       :: n
      class(list_t), intent(in) :: rhs
      type(list_t)              :: res
    end function int_mul_list

    module recursive subroutine list_compare(lhs, rhs, cmp, stat)
      class(list_t), intent(in) :: lhs, rhs
      integer, intent(out)      :: cmp, stat
    end subroutine list_compare

    module recursive function list_eq(lhs, rhs) result(eq)
      class(list_t), intent(in) :: lhs, rhs
      logical                   :: eq
    end function list_eq

    module recursive function list_ne(lhs, rhs) result(ne)
      class(list_t), intent(in) :: lhs, rhs
      logical                   :: ne
    end function list_ne

    module recursive function list_lt(lhs, rhs) result(lt)
      class(list_t), intent(in) :: lhs, rhs
      logical                   :: lt
    end function list_lt

    module recursive function list_le(lhs, rhs) result(le)
      class(list_t), intent(in) :: lhs, rhs
      logical                   :: le
    end function list_le

    module recursive function list_gt(lhs, rhs) result(gt)
      class(list_t), intent(in) :: lhs, rhs
      logical                   :: gt
    end function list_gt

    module recursive function list_ge(lhs, rhs) result(ge)
      class(list_t), intent(in) :: lhs, rhs
      logical                   :: ge
    end function list_ge

    module subroutine list_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(list_t), intent(in)       :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine list_write_formatted
  end interface

  !--- Submodule: container_tuple ---
  interface
    module function tuple_empty() result(res)
      type(tuple_t) :: res
    end function tuple_empty

    module function tuple_get_int(self, idx, default) result(val)
      class(tuple_t), intent(in)        :: self
      integer, intent(in)               :: idx
      integer(i4), intent(in), optional :: default
      integer(i4)                       :: val
    end function tuple_get_int

    module function tuple_get_int64(self, idx, default) result(val)
      class(tuple_t), intent(in)        :: self
      integer, intent(in)               :: idx
      integer(i8), intent(in), optional :: default
      integer(i8)                       :: val
    end function tuple_get_int64

    module function tuple_get_real(self, idx, default) result(val)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r4), intent(in), optional :: default
      real(r4)                       :: val
    end function tuple_get_real

    module function tuple_get_real64(self, idx, default) result(val)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r8), intent(in), optional :: default
      real(r8)                       :: val
    end function tuple_get_real64

    module function tuple_get_logical_fn(self, idx, default) result(val)
      class(tuple_t), intent(in)    :: self
      integer, intent(in)           :: idx
      logical, intent(in), optional :: default
      logical                       :: val
    end function tuple_get_logical_fn

    module function tuple_get_str(self, idx, default) result(val)
      class(tuple_t), intent(in)             :: self
      integer, intent(in)                    :: idx
      character(len=*), intent(in), optional :: default
      type(string_t)                         :: val
    end function tuple_get_str

    module function tuple_from_any_arr(items) result(res)
      type(any_t), intent(in) :: items(:)
      type(tuple_t)           :: res
    end function tuple_from_any_arr

    module function tuple_from_list(lst) result(res)
      type(list_t), intent(in) :: lst
      type(tuple_t)            :: res
    end function tuple_from_list

    module function tuple_from_i4_arr(arr) result(res)
      integer(i4), intent(in) :: arr(:)
      type(tuple_t)           :: res
    end function tuple_from_i4_arr

    module function tuple_from_i8_arr(arr) result(res)
      integer(i8), intent(in) :: arr(:)
      type(tuple_t)           :: res
    end function tuple_from_i8_arr

    module function tuple_from_r4_arr(arr) result(res)
      real(r4), intent(in) :: arr(:)
      type(tuple_t)        :: res
    end function tuple_from_r4_arr

    module function tuple_from_r8_arr(arr) result(res)
      real(r8), intent(in) :: arr(:)
      type(tuple_t)        :: res
    end function tuple_from_r8_arr

    module function tuple_from_str_arr(arr) result(res)
      type(string_t), intent(in) :: arr(:)
      type(tuple_t)              :: res
    end function tuple_from_str_arr

    module function tuple_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
      class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
      type(tuple_t)                  :: res
    end function tuple_of

    module pure function tuple_len(self) result(n)
      class(tuple_t), intent(in) :: self
      integer                    :: n
    end function tuple_len

    module pure function tuple_is_empty(self) result(res)
      class(tuple_t), intent(in) :: self
      logical                    :: res
    end function tuple_is_empty

    module function tuple_at(self, idx) result(item)
      class(tuple_t), intent(in) :: self
      integer, intent(in)        :: idx
      type(any_t)                :: item
    end function tuple_at

    module function tuple_front(self) result(item)
      class(tuple_t), intent(in) :: self
      type(any_t)                :: item
    end function tuple_front

    module function tuple_back(self) result(item)
      class(tuple_t), intent(in) :: self
      type(any_t)                :: item
    end function tuple_back

    module function tuple_ref(self, idx) result(ptr)
      class(tuple_t), intent(in), target :: self
      integer, intent(in)                :: idx
      class(*), pointer                  :: ptr
    end function tuple_ref

    module subroutine tuple_get_raw(self, idx, val, stat)
      class(tuple_t), intent(in)         :: self
      integer, intent(in)                :: idx
      class(*), allocatable, intent(out) :: val
      integer, intent(out), optional     :: stat
    end subroutine tuple_get_raw

    module subroutine tuple_get_i1(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      integer(i1), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_i1

    module subroutine tuple_get_i2(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      integer(i2), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_i2

    module subroutine tuple_get_i4(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      integer(i4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_i4

    module subroutine tuple_get_i8(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      integer(i8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_i8

    module subroutine tuple_get_r4(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r4), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_r4

    module subroutine tuple_get_r8(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r8), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
    module subroutine tuple_get_r16(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r16), intent(out)         :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_r16

    module subroutine tuple_get_c16(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      complex(r16), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_c16
#endif

    module subroutine tuple_get_c4(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      complex(r4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_c4

    module subroutine tuple_get_c8(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      complex(r8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_c8

    module subroutine tuple_get_logical(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      logical, intent(out)           :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_logical

    module subroutine tuple_get_char(self, idx, val, stat)
      class(tuple_t), intent(in)                 :: self
      integer, intent(in)                        :: idx
      character(len=:), allocatable, intent(out) :: val
      integer, intent(out), optional             :: stat
    end subroutine tuple_get_char

    module subroutine tuple_get_string(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      type(string_t), intent(out)    :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_string

    module subroutine tuple_get_any(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      type(any_t), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_any

    module subroutine tuple_get_list(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      type(list_t), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_list

    module subroutine tuple_get_tuple(self, idx, val, stat)
      class(tuple_t), intent(in)     :: self
      integer, intent(in)            :: idx
      type(tuple_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine tuple_get_tuple

    module function tuple_contains(self, val) result(found)
      class(tuple_t), intent(in) :: self
      class(*), intent(in)       :: val
      logical                    :: found
    end function tuple_contains

    module function tuple_index(self, val, start, end) result(idx)
      class(tuple_t), intent(in)    :: self
      class(*), intent(in)          :: val
      integer, intent(in), optional :: start, end
      integer                       :: idx
    end function tuple_index

    module function tuple_count(self, val) result(cnt)
      class(tuple_t), intent(in) :: self
      class(*), intent(in)       :: val
      integer                    :: cnt
    end function tuple_count

    module function tuple_slice(self, start, end, step) result(res)
      class(tuple_t), intent(in)    :: self
      integer, intent(in), optional :: start, end, step
      type(tuple_t)                 :: res
    end function tuple_slice

    module subroutine tuple_unpack(self, a1, a2, a3, a4, a5, a6, a7, a8, stat)
      class(tuple_t), intent(in)         :: self
      type(any_t), intent(out)           :: a1
      type(any_t), intent(out), optional :: a2, a3, a4, a5, a6, a7, a8
      integer, intent(out), optional     :: stat
    end subroutine tuple_unpack

    module function tuple_to_list(self) result(res)
      class(tuple_t), intent(in) :: self
      type(list_t)               :: res
    end function tuple_to_list

    module recursive function tuple_is_hashable(self) result(res)
      class(tuple_t), intent(in) :: self
      logical                    :: res
    end function tuple_is_hashable

    module recursive function tuple_hash(self, stat) result(h)
      class(tuple_t), intent(in)     :: self
      integer, intent(out), optional :: stat
      integer(i8)                    :: h
    end function tuple_hash

    module recursive subroutine tuple_append_repr(self, buf)
      class(tuple_t), intent(in)    :: self
      type(string_t), intent(inout) :: buf
    end subroutine tuple_append_repr

    module recursive function tuple_repr(self) result(s)
      class(tuple_t), intent(in) :: self
      type(string_t)             :: s
    end function tuple_repr

    module recursive subroutine tuple_assign_tuple(lhs, rhs)
      class(tuple_t), intent(inout) :: lhs
      class(tuple_t), intent(in)    :: rhs
    end subroutine tuple_assign_tuple

    module function tuple_concat(lhs, rhs) result(res)
      class(tuple_t), intent(in) :: lhs, rhs
      type(tuple_t)              :: res
    end function tuple_concat

    module function tuple_mul_int(lhs, n) result(res)
      class(tuple_t), intent(in) :: lhs
      integer, intent(in)        :: n
      type(tuple_t)              :: res
    end function tuple_mul_int

    module function int_mul_tuple(n, rhs) result(res)
      integer, intent(in)        :: n
      class(tuple_t), intent(in) :: rhs
      type(tuple_t)              :: res
    end function int_mul_tuple

    module recursive subroutine tuple_compare(lhs, rhs, cmp, stat)
      class(tuple_t), intent(in) :: lhs, rhs
      integer, intent(out)       :: cmp, stat
    end subroutine tuple_compare

    module recursive function tuple_eq(lhs, rhs) result(eq)
      class(tuple_t), intent(in) :: lhs, rhs
      logical                    :: eq
    end function tuple_eq

    module recursive function tuple_ne(lhs, rhs) result(ne)
      class(tuple_t), intent(in) :: lhs, rhs
      logical                    :: ne
    end function tuple_ne

    module recursive function tuple_lt(lhs, rhs) result(lt)
      class(tuple_t), intent(in) :: lhs, rhs
      logical                    :: lt
    end function tuple_lt

    module recursive function tuple_le(lhs, rhs) result(le)
      class(tuple_t), intent(in) :: lhs, rhs
      logical                    :: le
    end function tuple_le

    module recursive function tuple_gt(lhs, rhs) result(gt)
      class(tuple_t), intent(in) :: lhs, rhs
      logical                    :: gt
    end function tuple_gt

    module recursive function tuple_ge(lhs, rhs) result(ge)
      class(tuple_t), intent(in) :: lhs, rhs
      logical                    :: ge
    end function tuple_ge

    module subroutine tuple_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(tuple_t), intent(in)      :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine tuple_write_formatted
  end interface

  !--- Submodule: container_dict ---
  interface
    module function dict_empty() result(res)
      type(dict_t) :: res
    end function dict_empty

    module function dict_from_items(items, stat) result(res)
      type(list_t), intent(in)       :: items
      integer, intent(out), optional :: stat
      type(dict_t)                   :: res
    end function dict_from_items

    module pure function dict_len(self) result(n)
      class(dict_t), intent(in) :: self
      integer                   :: n
    end function dict_len

    module pure function dict_is_empty(self) result(res)
      class(dict_t), intent(in) :: self
      logical                   :: res
    end function dict_is_empty

    module function dict_contains(self, key) result(found)
      class(dict_t), intent(in) :: self
      class(*), intent(in)      :: key
      logical                   :: found
    end function dict_contains

    module function dict_at(self, key, default) result(val)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      class(*), intent(in), optional :: default
      type(any_t)                    :: val
    end function dict_at

    module function dict_ref(self, key) result(ptr)
      class(dict_t), intent(in), target :: self
      class(*), intent(in)              :: key
      class(*), pointer                 :: ptr
    end function dict_ref

    module subroutine dict_get_raw(self, key, val, stat)
      class(dict_t), intent(in)          :: self
      class(*), intent(in)               :: key
      class(*), allocatable, intent(out) :: val
      integer, intent(out), optional     :: stat
    end subroutine dict_get_raw

    module subroutine dict_get_i1(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      integer(i1), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_i1

    module subroutine dict_get_i2(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      integer(i2), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_i2

    module subroutine dict_get_i4(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      integer(i4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_i4

    module subroutine dict_get_i8(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      integer(i8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_i8

    module subroutine dict_get_r4(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      real(r4), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_r4

    module subroutine dict_get_r8(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      real(r8), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
    module subroutine dict_get_r16(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      real(r16), intent(out)         :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_r16

    module subroutine dict_get_c16(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      complex(r16), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_c16
#endif

    module subroutine dict_get_c4(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      complex(r4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_c4

    module subroutine dict_get_c8(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      complex(r8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_c8

    module subroutine dict_get_logical(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      logical, intent(out)           :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_logical

    module subroutine dict_get_char(self, key, val, stat)
      class(dict_t), intent(in)                  :: self
      class(*), intent(in)                       :: key
      character(len=:), allocatable, intent(out) :: val
      integer, intent(out), optional             :: stat
    end subroutine dict_get_char

    module subroutine dict_get_string(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(string_t), intent(out)    :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_string

    module subroutine dict_get_any(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(any_t), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_any

    module subroutine dict_get_list(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(list_t), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_list

    module subroutine dict_get_tuple(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(tuple_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_tuple

    module subroutine dict_get_dict(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(dict_t), intent(out)      :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_dict

    module subroutine dict_get_set(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(set_t), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_set

    module subroutine dict_get_deque(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(deque_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_deque

    module subroutine dict_get_stack(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(stack_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_stack

    module subroutine dict_get_queue(self, key, val, stat)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      type(queue_t), intent(out)     :: val
      integer, intent(out), optional :: stat
    end subroutine dict_get_queue

    module function dict_get_int(self, key, default) result(val)
      class(dict_t), intent(in)         :: self
      class(*), intent(in)              :: key
      integer(i4), intent(in), optional :: default
      integer(i4)                       :: val
    end function dict_get_int

    module function dict_get_int64(self, key, default) result(val)
      class(dict_t), intent(in)         :: self
      class(*), intent(in)              :: key
      integer(i8), intent(in), optional :: default
      integer(i8)                       :: val
    end function dict_get_int64

    module function dict_get_real(self, key, default) result(val)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      real(r4), intent(in), optional :: default
      real(r4)                       :: val
    end function dict_get_real

    module function dict_get_real64(self, key, default) result(val)
      class(dict_t), intent(in)      :: self
      class(*), intent(in)           :: key
      real(r8), intent(in), optional :: default
      real(r8)                       :: val
    end function dict_get_real64

    module function dict_get_logical_fn(self, key, default) result(val)
      class(dict_t), intent(in)     :: self
      class(*), intent(in)          :: key
      logical, intent(in), optional :: default
      logical                       :: val
    end function dict_get_logical_fn

    module function dict_get_str(self, key, default) result(val)
      class(dict_t), intent(in)              :: self
      class(*), intent(in)                   :: key
      character(len=*), intent(in), optional :: default
      type(string_t)                         :: val
    end function dict_get_str

    module subroutine dict_set(self, key, val, stat)
      class(dict_t), intent(inout)   :: self
      class(*), intent(in)           :: key
      class(*), intent(in)           :: val
      integer, intent(out), optional :: stat
    end subroutine dict_set

    module subroutine dict_setdefault(self, key, default_val, val, stat)
      class(dict_t), intent(inout)       :: self
      class(*), intent(in)               :: key
      class(*), intent(in)               :: default_val
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine dict_setdefault

    module subroutine dict_pop(self, key, val, stat)
      class(dict_t), intent(inout)       :: self
      class(*), intent(in)               :: key
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine dict_pop

    module subroutine dict_popitem(self, key, val, stat)
      class(dict_t), intent(inout)       :: self
      type(any_t), intent(out), optional :: key
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine dict_popitem

    module subroutine dict_erase(self, key, stat)
      class(dict_t), intent(inout)   :: self
      class(*), intent(in)           :: key
      integer, intent(out), optional :: stat
    end subroutine dict_erase

    module subroutine dict_clear(self)
      class(dict_t), intent(inout) :: self
    end subroutine dict_clear

    module subroutine dict_update(self, other)
      class(dict_t), intent(inout) :: self
      type(dict_t), intent(in)     :: other
    end subroutine dict_update

    module function dict_keys(self) result(res)
      class(dict_t), intent(in) :: self
      type(list_t)              :: res
    end function dict_keys

    module function dict_values(self) result(res)
      class(dict_t), intent(in) :: self
      type(list_t)              :: res
    end function dict_values

    module function dict_items(self) result(res)
      class(dict_t), intent(in) :: self
      type(list_t)              :: res
    end function dict_items

    module function dict_copy(self) result(res)
      class(dict_t), intent(in) :: self
      type(dict_t)              :: res
    end function dict_copy

    module recursive subroutine dict_append_repr(self, buf)
      class(dict_t), intent(in)     :: self
      type(string_t), intent(inout) :: buf
    end subroutine dict_append_repr

    module recursive function dict_repr(self) result(s)
      class(dict_t), intent(in) :: self
      type(string_t)            :: s
    end function dict_repr

    module recursive subroutine dict_assign_dict(lhs, rhs)
      class(dict_t), intent(inout) :: lhs
      class(dict_t), intent(in)    :: rhs
    end subroutine dict_assign_dict

    module function dict_merge(lhs, rhs) result(res)
      class(dict_t), intent(in) :: lhs, rhs
      type(dict_t)              :: res
    end function dict_merge

    module recursive function dict_eq(lhs, rhs) result(eq)
      class(dict_t), intent(in) :: lhs, rhs
      logical                   :: eq
    end function dict_eq

    module recursive function dict_ne(lhs, rhs) result(ne)
      class(dict_t), intent(in) :: lhs, rhs
      logical                   :: ne
    end function dict_ne

    module subroutine dict_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(dict_t), intent(in)       :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine dict_write_formatted
  end interface

  !--- Submodule: container_set ---
  interface
    module function set_empty() result(res)
      type(set_t) :: res
    end function set_empty

    module function set_from_any_arr(items) result(res)
      type(any_t), intent(in) :: items(:)
      type(set_t)             :: res
    end function set_from_any_arr

    module function set_from_list(lst) result(res)
      type(list_t), intent(in) :: lst
      type(set_t)              :: res
    end function set_from_list

    module function set_from_tuple(tup) result(res)
      type(tuple_t), intent(in) :: tup
      type(set_t)               :: res
    end function set_from_tuple

    module function set_from_i4_arr(arr) result(res)
      integer(i4), intent(in) :: arr(:)
      type(set_t)             :: res
    end function set_from_i4_arr

    module function set_from_i8_arr(arr) result(res)
      integer(i8), intent(in) :: arr(:)
      type(set_t)             :: res
    end function set_from_i8_arr

    module function set_from_str_arr(arr) result(res)
      type(string_t), intent(in) :: arr(:)
      type(set_t)                :: res
    end function set_from_str_arr

    module function set_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
      class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
      type(set_t)                    :: res
    end function set_of

    module pure function set_len(self) result(n)
      class(set_t), intent(in) :: self
      integer                  :: n
    end function set_len

    module pure function set_is_empty(self) result(res)
      class(set_t), intent(in) :: self
      logical                  :: res
    end function set_is_empty

    module function set_contains(self, val) result(found)
      class(set_t), intent(in) :: self
      class(*), intent(in)     :: val
      logical                  :: found
    end function set_contains

    module subroutine set_add(self, val, stat)
      class(set_t), intent(inout)    :: self
      class(*), intent(in)           :: val
      integer, intent(out), optional :: stat
    end subroutine set_add

    module subroutine set_remove(self, val, stat)
      class(set_t), intent(inout)    :: self
      class(*), intent(in)           :: val
      integer, intent(out), optional :: stat
    end subroutine set_remove

    module subroutine set_discard(self, val)
      class(set_t), intent(inout) :: self
      class(*), intent(in)        :: val
    end subroutine set_discard

    module subroutine set_pop(self, val, stat)
      class(set_t), intent(inout)        :: self
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine set_pop

    module subroutine set_clear(self)
      class(set_t), intent(inout) :: self
    end subroutine set_clear

    module subroutine set_update(self, other)
      class(set_t), intent(inout) :: self
      type(set_t), intent(in)     :: other
    end subroutine set_update

    module function set_union(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      type(set_t)              :: res
    end function set_union

    module function set_intersection(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      type(set_t)              :: res
    end function set_intersection

    module function set_difference(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      type(set_t)              :: res
    end function set_difference

    module function set_symmetric_difference(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      type(set_t)              :: res
    end function set_symmetric_difference

    module function set_is_subset(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      logical                  :: res
    end function set_is_subset

    module function set_is_proper_subset(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      logical                  :: res
    end function set_is_proper_subset

    module function set_is_superset(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      logical                  :: res
    end function set_is_superset

    module function set_is_proper_superset(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      logical                  :: res
    end function set_is_proper_superset

    module function set_is_disjoint(lhs, rhs) result(res)
      class(set_t), intent(in) :: lhs, rhs
      logical                  :: res
    end function set_is_disjoint

    module function set_copy(self) result(res)
      class(set_t), intent(in) :: self
      type(set_t)              :: res
    end function set_copy

    module function set_to_list(self) result(res)
      class(set_t), intent(in) :: self
      type(list_t)             :: res
    end function set_to_list

    module function set_to_tuple(self) result(res)
      class(set_t), intent(in) :: self
      type(tuple_t)            :: res
    end function set_to_tuple

    module recursive subroutine set_append_repr(self, buf)
      class(set_t), intent(in)      :: self
      type(string_t), intent(inout) :: buf
    end subroutine set_append_repr

    module recursive function set_repr(self) result(s)
      class(set_t), intent(in) :: self
      type(string_t)           :: s
    end function set_repr

    module recursive subroutine set_assign_set(lhs, rhs)
      class(set_t), intent(inout) :: lhs
      class(set_t), intent(in)    :: rhs
    end subroutine set_assign_set

    module recursive function set_eq(lhs, rhs) result(eq)
      class(set_t), intent(in) :: lhs, rhs
      logical                  :: eq
    end function set_eq

    module recursive function set_ne(lhs, rhs) result(ne)
      class(set_t), intent(in) :: lhs, rhs
      logical                  :: ne
    end function set_ne

    module subroutine set_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(set_t), intent(in)        :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine set_write_formatted
  end interface

  !--- Submodule: container_deque ---
  interface
    module function deque_empty() result(res)
      type(deque_t) :: res
    end function deque_empty

    module function deque_get_int(self, idx, default) result(val)
      class(deque_t), intent(in)        :: self
      integer, intent(in)               :: idx
      integer(i4), intent(in), optional :: default
      integer(i4)                       :: val
    end function deque_get_int

    module function deque_get_int64(self, idx, default) result(val)
      class(deque_t), intent(in)        :: self
      integer, intent(in)               :: idx
      integer(i8), intent(in), optional :: default
      integer(i8)                       :: val
    end function deque_get_int64

    module function deque_get_real64(self, idx, default) result(val)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r8), intent(in), optional :: default
      real(r8)                       :: val
    end function deque_get_real64

    module function deque_get_str(self, idx, default) result(val)
      class(deque_t), intent(in)             :: self
      integer, intent(in)                    :: idx
      character(len=*), intent(in), optional :: default
      type(string_t)                         :: val
    end function deque_get_str

    module function deque_from_any_arr(items, maxlen) result(res)
      type(any_t), intent(in)       :: items(:)
      integer, intent(in), optional :: maxlen
      type(deque_t)                 :: res
    end function deque_from_any_arr

    module function deque_from_list(lst, maxlen) result(res)
      type(list_t), intent(in)      :: lst
      integer, intent(in), optional :: maxlen
      type(deque_t)                 :: res
    end function deque_from_list

    module function deque_from_tuple(tup, maxlen) result(res)
      type(tuple_t), intent(in)     :: tup
      integer, intent(in), optional :: maxlen
      type(deque_t)                 :: res
    end function deque_from_tuple

    module function deque_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
      class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
      type(deque_t)                  :: res
    end function deque_of

    module subroutine deque_init(self, maxlen, stat)
      class(deque_t), intent(inout)  :: self
      integer, intent(in), optional  :: maxlen
      integer, intent(out), optional :: stat
    end subroutine deque_init

    module pure function deque_len(self) result(n)
      class(deque_t), intent(in) :: self
      integer                    :: n
    end function deque_len

    module pure function deque_maxlen(self) result(ml)
      class(deque_t), intent(in) :: self
      integer                    :: ml
    end function deque_maxlen

    module pure function deque_is_empty(self) result(res)
      class(deque_t), intent(in) :: self
      logical                    :: res
    end function deque_is_empty

    module pure function deque_is_full(self) result(res)
      class(deque_t), intent(in) :: self
      logical                    :: res
    end function deque_is_full

    module function deque_at(self, idx) result(item)
      class(deque_t), intent(in) :: self
      integer, intent(in)        :: idx
      type(any_t)                :: item
    end function deque_at

    module function deque_front(self) result(item)
      class(deque_t), intent(in) :: self
      type(any_t)                :: item
    end function deque_front

    module function deque_back(self) result(item)
      class(deque_t), intent(in) :: self
      type(any_t)                :: item
    end function deque_back

    module function deque_ref(self, idx) result(ptr)
      class(deque_t), intent(in), target :: self
      integer, intent(in)                :: idx
      class(*), pointer                  :: ptr
    end function deque_ref

    module subroutine deque_get_any(self, idx, val, stat)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      type(any_t), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine deque_get_any

    module subroutine deque_get_i4(self, idx, val, stat)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      integer(i4), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine deque_get_i4

    module subroutine deque_get_i8(self, idx, val, stat)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      integer(i8), intent(out)       :: val
      integer, intent(out), optional :: stat
    end subroutine deque_get_i8

    module subroutine deque_get_r4(self, idx, val, stat)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r4), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine deque_get_r4

    module subroutine deque_get_r8(self, idx, val, stat)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      real(r8), intent(out)          :: val
      integer, intent(out), optional :: stat
    end subroutine deque_get_r8

    module subroutine deque_get_logical(self, idx, val, stat)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      logical, intent(out)           :: val
      integer, intent(out), optional :: stat
    end subroutine deque_get_logical

    module subroutine deque_get_string(self, idx, val, stat)
      class(deque_t), intent(in)     :: self
      integer, intent(in)            :: idx
      type(string_t), intent(out)    :: val
      integer, intent(out), optional :: stat
    end subroutine deque_get_string

    module subroutine deque_set(self, idx, val, stat)
      class(deque_t), intent(inout)  :: self
      integer, intent(in)            :: idx
      class(*), intent(in)           :: val
      integer, intent(out), optional :: stat
    end subroutine deque_set

    module subroutine deque_append(self, val)
      class(deque_t), intent(inout) :: self
      class(*), intent(in)          :: val
    end subroutine deque_append

    module subroutine deque_append_left(self, val)
      class(deque_t), intent(inout) :: self
      class(*), intent(in)          :: val
    end subroutine deque_append_left

    module subroutine deque_extend_list(self, other)
      class(deque_t), intent(inout) :: self
      type(list_t), intent(in)      :: other
    end subroutine deque_extend_list

    module subroutine deque_extend_deque(self, other)
      class(deque_t), intent(inout) :: self
      type(deque_t), intent(in)     :: other
    end subroutine deque_extend_deque

    module subroutine deque_extend_left_list(self, other)
      class(deque_t), intent(inout) :: self
      type(list_t), intent(in)      :: other
    end subroutine deque_extend_left_list

    module subroutine deque_pop(self, val, stat)
      class(deque_t), intent(inout)      :: self
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine deque_pop

    module subroutine deque_pop_left(self, val, stat)
      class(deque_t), intent(inout)      :: self
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine deque_pop_left

    module subroutine deque_rotate(self, n)
      class(deque_t), intent(inout) :: self
      integer, intent(in), optional :: n
    end subroutine deque_rotate

    module subroutine deque_reverse(self)
      class(deque_t), intent(inout) :: self
    end subroutine deque_reverse

    module function deque_contains(self, val) result(found)
      class(deque_t), intent(in) :: self
      class(*), intent(in)       :: val
      logical                    :: found
    end function deque_contains

    module function deque_count(self, val) result(cnt)
      class(deque_t), intent(in) :: self
      class(*), intent(in)       :: val
      integer                    :: cnt
    end function deque_count

    module subroutine deque_remove(self, val, stat)
      class(deque_t), intent(inout)  :: self
      class(*), intent(in)           :: val
      integer, intent(out), optional :: stat
    end subroutine deque_remove

    module subroutine deque_clear(self)
      class(deque_t), intent(inout) :: self
    end subroutine deque_clear

    module function deque_copy(self) result(res)
      class(deque_t), intent(in) :: self
      type(deque_t)              :: res
    end function deque_copy

    module function deque_to_list(self) result(res)
      class(deque_t), intent(in) :: self
      type(list_t)               :: res
    end function deque_to_list

    module function deque_to_tuple(self) result(res)
      class(deque_t), intent(in) :: self
      type(tuple_t)              :: res
    end function deque_to_tuple

    module recursive subroutine deque_assign_deque(lhs, rhs)
      class(deque_t), intent(inout) :: lhs
      class(deque_t), intent(in)    :: rhs
    end subroutine deque_assign_deque

    module recursive function deque_eq(lhs, rhs) result(eq)
      class(deque_t), intent(in) :: lhs, rhs
      logical                    :: eq
    end function deque_eq

    module recursive function deque_ne(lhs, rhs) result(ne)
      class(deque_t), intent(in) :: lhs, rhs
      logical                    :: ne
    end function deque_ne

    module recursive subroutine deque_append_repr(self, buf)
      class(deque_t), intent(in)    :: self
      type(string_t), intent(inout) :: buf
    end subroutine deque_append_repr

    module recursive function deque_repr(self) result(s)
      class(deque_t), intent(in) :: self
      type(string_t)             :: s
    end function deque_repr

    module subroutine deque_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(deque_t), intent(in)      :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine deque_write_formatted

    !--- stack_t ---
    module pure function stack_len(self) result(n)
      class(stack_t), intent(in) :: self
      integer                    :: n
    end function stack_len

    module pure function stack_is_empty(self) result(res)
      class(stack_t), intent(in) :: self
      logical                    :: res
    end function stack_is_empty

    module subroutine stack_push(self, val)
      class(stack_t), intent(inout) :: self
      class(*), intent(in)          :: val
    end subroutine stack_push

    module subroutine stack_pop(self, val, stat)
      class(stack_t), intent(inout)      :: self
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine stack_pop

    module function stack_top(self) result(item)
      class(stack_t), intent(in) :: self
      type(any_t)                :: item
    end function stack_top

    module subroutine stack_clear(self)
      class(stack_t), intent(inout) :: self
    end subroutine stack_clear

    module function stack_copy(self) result(res)
      class(stack_t), intent(in) :: self
      type(stack_t)              :: res
    end function stack_copy

    module function stack_to_list(self) result(res)
      class(stack_t), intent(in) :: self
      type(list_t)               :: res
    end function stack_to_list

    module recursive subroutine stack_assign_stack(lhs, rhs)
      class(stack_t), intent(inout) :: lhs
      class(stack_t), intent(in)    :: rhs
    end subroutine stack_assign_stack

    module recursive function stack_eq(lhs, rhs) result(eq)
      class(stack_t), intent(in) :: lhs, rhs
      logical                    :: eq
    end function stack_eq

    module recursive function stack_ne(lhs, rhs) result(ne)
      class(stack_t), intent(in) :: lhs, rhs
      logical                    :: ne
    end function stack_ne

    module recursive subroutine stack_append_repr(self, buf)
      class(stack_t), intent(in)    :: self
      type(string_t), intent(inout) :: buf
    end subroutine stack_append_repr

    module recursive function stack_repr(self) result(s)
      class(stack_t), intent(in) :: self
      type(string_t)             :: s
    end function stack_repr

    module subroutine stack_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(stack_t), intent(in)      :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine stack_write_formatted

    !--- queue_t ---
    module pure function queue_len(self) result(n)
      class(queue_t), intent(in) :: self
      integer                    :: n
    end function queue_len

    module pure function queue_is_empty(self) result(res)
      class(queue_t), intent(in) :: self
      logical                    :: res
    end function queue_is_empty

    module subroutine queue_push(self, val)
      class(queue_t), intent(inout) :: self
      class(*), intent(in)          :: val
    end subroutine queue_push

    module subroutine queue_pop(self, val, stat)
      class(queue_t), intent(inout)      :: self
      type(any_t), intent(out), optional :: val
      integer, intent(out), optional     :: stat
    end subroutine queue_pop

    module function queue_front(self) result(item)
      class(queue_t), intent(in) :: self
      type(any_t)                :: item
    end function queue_front

    module function queue_back(self) result(item)
      class(queue_t), intent(in) :: self
      type(any_t)                :: item
    end function queue_back

    module subroutine queue_clear(self)
      class(queue_t), intent(inout) :: self
    end subroutine queue_clear

    module function queue_copy(self) result(res)
      class(queue_t), intent(in) :: self
      type(queue_t)              :: res
    end function queue_copy

    module function queue_to_list(self) result(res)
      class(queue_t), intent(in) :: self
      type(list_t)               :: res
    end function queue_to_list

    module recursive subroutine queue_assign_queue(lhs, rhs)
      class(queue_t), intent(inout) :: lhs
      class(queue_t), intent(in)    :: rhs
    end subroutine queue_assign_queue

    module recursive function queue_eq(lhs, rhs) result(eq)
      class(queue_t), intent(in) :: lhs, rhs
      logical                    :: eq
    end function queue_eq

    module recursive function queue_ne(lhs, rhs) result(ne)
      class(queue_t), intent(in) :: lhs, rhs
      logical                    :: ne
    end function queue_ne

    module recursive subroutine queue_append_repr(self, buf)
      class(queue_t), intent(in)    :: self
      type(string_t), intent(inout) :: buf
    end subroutine queue_append_repr

    module recursive function queue_repr(self) result(s)
      class(queue_t), intent(in) :: self
      type(string_t)             :: s
    end function queue_repr

    module subroutine queue_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
      class(queue_t), intent(in)      :: dtv
      integer, intent(in)             :: unit
      character(len=*), intent(in)    :: iotype
      integer, intent(in)             :: v_list(:)
      integer, intent(out)            :: iostat
      character(len=*), intent(inout) :: iomsg
    end subroutine queue_write_formatted
  end interface

end module container_types
