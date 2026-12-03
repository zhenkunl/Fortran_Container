#include "unittest_macros.inc"
program test_tuple
  use iso_fortran_env, only: i4 => int32, r8 => real64
  use string, only: string_t
  use unittest, only: unittest_t
  use container, only: any_t, list_t, tuple_t, list_of, tuple, tuple_of, &
                       CONTAINER_OK, CONTAINER_ERR_INDEX, CONTAINER_ERR_UNPACK, &
                       CONTAINER_ERR_UNHASHABLE
  implicit none

  type(unittest_t)   :: t
  type(tuple_t)      :: tup, tup2, sl
  type(list_t)       :: lst
  type(any_t)        :: a, b, c, item
  integer            :: st, iv
  real(r8)           :: rv
  character(len=128) :: buf

  call t%init('Fortran_Container::tuple_t', color=.false.)

  !--- 1. Constructors & repr ---
  call t%start_case('constructors_and_repr')
  EXPECT_TRUE(t, tup%is_empty())
  EXPECT_EQ(t, tup%len(), 0)
  EXPECT_EQ(t, tup%repr(), string_t('()'))

  tup = tuple_of(42)
  EXPECT_EQ(t, tup%len(), 1)
  EXPECT_EQ(t, tup%repr(), string_t('(42,)'))

  tup = tuple_of(1, 'two', 3.5_r8)
  EXPECT_EQ(t, tup%len(), 3)
  item = tup%front()
  EXPECT_EQ(t, item%as_int(), 1)
  item = tup%back()
  EXPECT_NEAR(t, item%as_real64(), 3.5_r8)
  EXPECT_EQ(t, tup%get_str(-2), string_t('two'))

  tup2 = tuple([10_i4, 20_i4, 30_i4])
  EXPECT_TRUE(t, tup2 == tuple_of(10, 20, 30))

  lst = list_of('x', 'y')
  tup2 = tuple(lst)
  EXPECT_TRUE(t, tup2 == tuple_of('x', 'y'))
  EXPECT_TRUE(t, tup2%to_list() == lst)
  call t%end_case()

  !--- 2. Typed get & unpack ---
  call t%start_case('get_and_unpack')
  tup = tuple_of(7, 2.5_r8, 'hello')
  call tup%get(1, iv, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, iv, 7)
  call tup%get(2, rv, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, rv, 2.5_r8)
  call tup%get(99, iv, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_INDEX)

  call tup%unpack(a, b, c, stat=st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, a%as_int(), 7)
  EXPECT_NEAR(t, b%as_real64(), 2.5_r8)
  EXPECT_EQ(t, c%as_string(), string_t('hello'))

  ! Mismatched arity returns CONTAINER_ERR_UNPACK
  call tup%unpack(a, b, stat=st)
  EXPECT_EQ(t, st, CONTAINER_ERR_UNPACK)
  call t%end_case()

  !--- 3. Search, slicing, operators ---
  call t%start_case('search_slice_operators')
  tup = tuple_of(1, 2, 3, 2, 1)
  EXPECT_TRUE(t, tup%contains(3))
  EXPECT_FALSE(t, tup%contains(9))
  EXPECT_EQ(t, tup%index(2), 2)
  EXPECT_EQ(t, tup%index(2, start=3), 4)
  EXPECT_EQ(t, tup%count(1), 2)

  sl = tup%slice(2, 4)
  EXPECT_TRUE(t, sl == tuple_of(2, 3, 2))
  sl = tup%slice(step=-1)
  EXPECT_TRUE(t, sl == tuple_of(1, 2, 3, 2, 1))

  EXPECT_TRUE(t, tuple_of(1, 2) // tuple_of(3, 4) == tuple_of(1, 2, 3, 4))
  EXPECT_TRUE(t, tuple_of('a') * 3 == tuple_of('a', 'a', 'a'))
  EXPECT_TRUE(t, 2 * tuple_of(1, 2) == tuple_of(1, 2, 1, 2))
  EXPECT_TRUE(t, tuple_of(1, 2) < tuple_of(1, 3))
  EXPECT_TRUE(t, tuple_of(1, 2) < tuple_of(1, 2, 0))
  call t%end_case()

  !--- 4. Hashing & nested hashability ---
  call t%start_case('hashing_and_dtio')
  tup = tuple_of(1, 'a', tuple_of(2, 3))
  tup2 = tuple_of(1, 'a', tuple_of(2, 3))
  EXPECT_EQ(t, tup%len(), 3)
  EXPECT_TRUE(t, tup%is_hashable())
  EXPECT_EQ(t, tup%hash(st), tup2%hash())
  EXPECT_EQ(t, st, CONTAINER_OK)

  ! Tuple containing mutable list is NOT hashable (just like Python)
  tup = tuple_of(1, list_of(2, 3))
  EXPECT_FALSE(t, tup%is_hashable())
  if (tup%hash(st) /= 0) then
    call t%fail('Expected 0 hash for unhashable tuple')
  end if
  EXPECT_EQ(t, st, CONTAINER_ERR_UNHASHABLE)

  write(buf, '(dt)') tuple_of(1, 'ok', tuple_of(9))
  EXPECT_EQ(t, trim(buf), "(1, 'ok', (9,))")
  call t%end_case()

  call t%summary()
end program test_tuple
