#include "unittest_macros.inc"
module test_dict_custom_mod
  use iso_fortran_env, only: i8 => int64
  use string, only: string_t
  use container, only: hashable_t
  implicit none

  type, extends(hashable_t) :: grid_key_t
    integer :: row = 0
    integer :: col = 0
  contains
    procedure, pass(self) :: equals => grid_key_equals
    procedure, pass(self) :: hash   => grid_key_hash
    procedure, pass(self) :: repr   => grid_key_repr
  end type grid_key_t

contains

  function grid_key_equals(self, other) result(eq)
    class(grid_key_t), intent(in) :: self
    class(*), intent(in)          :: other
    logical                       :: eq

    eq = .false.
    select type (o => other)
    type is (grid_key_t)
      eq = (self%row == o%row .and. self%col == o%col)
    end select
  end function grid_key_equals

  function grid_key_hash(self) result(h)
    class(grid_key_t), intent(in) :: self
    integer(i8)                   :: h
    h = int(self%row, i8) * 1315423911_i8 + int(self%col, i8)
  end function grid_key_hash

  function grid_key_repr(self) result(s)
    class(grid_key_t), intent(in) :: self
    type(string_t)                :: s
    s = 'Grid(' // string_t(self%row) // ',' // string_t(self%col) // ')'
  end function grid_key_repr
end module test_dict_custom_mod

program test_dict
  use iso_fortran_env, only: i4 => int32, i8 => int64, r8 => real64
  use string, only: string_t
  use unittest, only: unittest_t
  use container, only: any_t, list_t, dict_t, &
                       dict, list_of, tuple_of, set_of, &
                       CONTAINER_OK, CONTAINER_ERR_KEY, CONTAINER_ERR_EMPTY, &
                       CONTAINER_ERR_UNHASHABLE, CONTAINER_ERR_TYPE
  use test_dict_custom_mod, only: grid_key_t
  implicit none

  type(unittest_t)   :: t
  type(dict_t)       :: d, d2, merged, inner
  type(list_t)       :: ks, vs, its
  type(any_t)        :: k_pop, v_pop, sd_val, item
  integer            :: st, i, iv
  real(r8)           :: rv
  type(string_t)     :: sv
  character(len=256) :: buf

  call t%init('Fortran_Container::dict_t', color=.false.)

  !--- 1. Empty, set, get, at, contains ---
  call t%start_case('basic_crud')
  EXPECT_TRUE(t, d%is_empty())
  EXPECT_EQ(t, d%len(), 0)
  EXPECT_EQ(t, d%repr(), string_t('{}'))

  call d%set('name', 'Fortran', st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  call d%set('year', 2008, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  call d%set('pi', 3.14159_r8, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, d%len(), 3)
  EXPECT_TRUE(t, d%contains('name'))
  EXPECT_TRUE(t, d%contains(string_t('name')))
  EXPECT_FALSE(t, d%contains('missing'))

  call d%get('name', sv, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, sv, string_t('Fortran'))
  call d%get('year', iv, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, iv, 2008)
  call d%get('pi', rv, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, rv, 3.14159_r8)

  ! Missing key & type mismatch
  call d%get('missing', iv, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_KEY)
  call d%get('name', iv, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_TYPE)
  EXPECT_EQ(t, d%get_int('missing', default=99), 99)

  ! Update existing key preserves insertion order
  call d%set('year', 2023, st)
  EXPECT_EQ(t, d%len(), 3)
  EXPECT_EQ(t, d%get_int('year'), 2023)
  EXPECT_TRUE(t, d%keys() == list_of('name', 'year', 'pi'))
  call t%end_case()

  !--- 2. Tuple keys, int kind equivalence, custom hashable_t keys, unhashable rejection ---
  call t%start_case('heterogeneous_and_composite_keys')
  call d%clear()
  call d%set(1_i4, 'int_key', st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, d%contains(1_i8))
  EXPECT_EQ(t, d%get_str(1_i8), string_t('int_key'))

  call d%set(tuple_of(1, 2), 'cell_1_2', st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, d%get_str(tuple_of(1_i8, 2_i8)), string_t('cell_1_2'))

  call d%set(grid_key_t(3, 5), 42, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, d%get_int(grid_key_t(3, 5)), 42)

  ! Mutable list key must be rejected as unhashable
  call d%set(list_of(1, 2), 'bad', st)
  EXPECT_EQ(t, st, CONTAINER_ERR_UNHASHABLE)
  call d%set(tuple_of(1, list_of(2)), 'bad', st)
  EXPECT_EQ(t, st, CONTAINER_ERR_UNHASHABLE)
  call t%end_case()

  !--- 3. setdefault, pop, popitem, erase, update, merge, equality ---
  call t%start_case('pop_update_merge_equality')
  call d%clear()
  call d%setdefault('a', 1, sd_val, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, sd_val%as_int(), 1)
  call d%setdefault('a', 999, sd_val, st)
  EXPECT_EQ(t, sd_val%as_int(), 1)
  call d%set('b', 2, st)
  call d%set('c', 3, st)

  ! LIFO popitem (Python 3.7+ semantics)
  call d%popitem(k_pop, v_pop, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, k_pop%as_string(), string_t('c'))
  EXPECT_EQ(t, v_pop%as_int(), 3)

  call d%pop('a', v_pop, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, v_pop%as_int(), 1)
  call d%pop('a', v_pop, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_KEY)

  ! Order-independent equality
  call d%clear()
  call d%set('x', 10)
  call d%set('y', 20)
  call d2%clear()
  call d2%set('y', 20)
  call d2%set('x', 10)
  EXPECT_TRUE(t, d == d2)
  EXPECT_FALSE(t, d /= d2)

  ! Merge (//) and update
  call d2%set('z', 30)
  call d2%set('x', 99)
  merged = d // d2
  EXPECT_EQ(t, merged%len(), 3)
  EXPECT_EQ(t, merged%get_int('x'), 99)
  EXPECT_EQ(t, merged%get_int('y'), 20)
  EXPECT_EQ(t, merged%get_int('z'), 30)

  ! Construct from items() round-trip
  its = merged%items()
  d2 = dict(its, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, d2 == merged)
  call t%end_case()

  !--- 4. Stress test: rehash, tombstone compaction & order preservation ---
  call t%start_case('rehash_and_tombstone_stress')
  call d%clear()
  do i = 1, 200
    call d%set(i, i * 10, st)
  end do
  EXPECT_EQ(t, d%len(), 200)

  ! Delete all even keys
  do i = 2, 200, 2
    call d%erase(i, st)
    EXPECT_EQ(t, st, CONTAINER_OK)
  end do
  EXPECT_EQ(t, d%len(), 100)

  ! Insert more keys to trigger compaction rehash
  do i = 201, 300
    call d%set(i, i * 10, st)
  end do
  EXPECT_EQ(t, d%len(), 200)

  ! Verify every odd key in 1..199 and every key in 201..300
  do i = 1, 199, 2
    EXPECT_EQ(t, d%get_int(i), i * 10)
  end do
  do i = 2, 200, 2
    EXPECT_FALSE(t, d%contains(i))
  end do
  do i = 201, 300
    EXPECT_EQ(t, d%get_int(i), i * 10)
  end do

  ! Keys remain in insertion order
  ks = d%keys()
  vs = d%values()
  EXPECT_EQ(t, ks%len(), 200)
  EXPECT_EQ(t, ks%get_int(1), 1)
  EXPECT_EQ(t, ks%get_int(2), 3)
  EXPECT_EQ(t, ks%get_int(100), 199)
  EXPECT_EQ(t, ks%get_int(101), 201)
  EXPECT_EQ(t, vs%get_int(101), 2010)
  call t%end_case()

  !--- 5. Nesting & DTIO ---
  call t%start_case('nesting_and_dtio')
  call inner%clear()
  call inner%set('k', 1)
  call d%clear()
  call d%set('nested', inner)
  call d%set('tags', set_of('a', 'b'))
  item = d%at('nested')
  EXPECT_TRUE(t, item%is_dict())
  item = d%at('tags')
  EXPECT_TRUE(t, item%is_set())

  call d%clear()
  call d%set('a', 1)
  call d%set('b', list_of(2, 3))
  write(buf, '(dt)') d
  EXPECT_EQ(t, trim(buf), "{'a': 1, 'b': [2, 3]}")

  call d%clear()
  call d%popitem(k_pop, v_pop, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  call t%end_case()

  call t%summary()
end program test_dict
