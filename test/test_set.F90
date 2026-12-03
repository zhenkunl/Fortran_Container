#include "unittest_macros.inc"
program test_set
  use iso_fortran_env, only: i4 => int32, i8 => int64
  use string, only: string_t
  use unittest, only: unittest_t
  use container, only: any_t, list_t, tuple_t, set_t, &
                       set, set_of, list_of, tuple_of, &
                       CONTAINER_OK, CONTAINER_ERR_KEY, CONTAINER_ERR_EMPTY, &
                       CONTAINER_ERR_UNHASHABLE
  implicit none

  type(unittest_t)   :: t
  type(set_t)        :: s, s1, s2, res
  type(any_t)        :: popped
  type(list_t)       :: lst
  type(tuple_t)      :: tup
  integer            :: st, i
  character(len=128) :: buf

  call t%init('Fortran_Container::set_t', color=.false.)

  !--- 1. Empty, constructors, deduplication ---
  call t%start_case('constructors_and_dedup')
  EXPECT_TRUE(t, s%is_empty())
  EXPECT_EQ(t, s%len(), 0)
  EXPECT_EQ(t, s%repr(), string_t('set()'))

  s = set_of(1, 2, 2, 3, 1_i8, 'a', 'a')
  EXPECT_EQ(t, s%len(), 4)
  EXPECT_TRUE(t, s%contains(1))
  EXPECT_TRUE(t, s%contains(1_i8))
  EXPECT_TRUE(t, s%contains('a'))
  EXPECT_FALSE(t, s%contains('b'))

  s = set([10_i4, 20_i4, 10_i4, 30_i4])
  EXPECT_EQ(t, s%len(), 3)

  s = set(list_of('x', 'y', 'x'))
  EXPECT_EQ(t, s%len(), 2)
  call t%end_case()

  !--- 2. Add, remove, discard, pop, unhashable rejection ---
  call t%start_case('mutators')
  call s%clear()
  call s%add(10, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  call s%add(tuple_of(1, 2), st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  call s%add(list_of(1, 2), st)
  EXPECT_EQ(t, st, CONTAINER_ERR_UNHASHABLE)
  EXPECT_EQ(t, s%len(), 2)

  call s%remove(10, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  call s%remove(10, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_KEY)

  call s%discard(999) ! silent no-op
  EXPECT_EQ(t, s%len(), 1)

  call s%pop(popped, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, popped%as_tuple() == tuple_of(1, 2))
  EXPECT_TRUE(t, s%is_empty())

  call s%pop(popped, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  call t%end_case()

  !--- 3. Set algebra & relational operators ---
  call t%start_case('set_algebra')
  s1 = set_of(1, 2, 3, 4)
  s2 = set_of(3, 4, 5, 6)

  res = s1%union(s2)
  EXPECT_TRUE(t, res == set_of(1, 2, 3, 4, 5, 6))
  EXPECT_TRUE(t, (s1 + s2) == set_of(6, 5, 4, 3, 2, 1)) ! order-independent ==

  res = s1%intersection(s2)
  EXPECT_TRUE(t, res == set_of(3, 4))
  EXPECT_TRUE(t, (s1 * s2) == set_of(4, 3))

  res = s1%difference(s2)
  EXPECT_TRUE(t, res == set_of(1, 2))
  EXPECT_TRUE(t, (s1 - s2) == set_of(1, 2))

  res = s1%symmetric_difference(s2)
  EXPECT_TRUE(t, res == set_of(1, 2, 5, 6))

  EXPECT_TRUE(t, set_of(1, 2) <= s1)
  EXPECT_TRUE(t, set_of(1, 2) < s1)
  EXPECT_FALSE(t, s1 < s1)
  EXPECT_TRUE(t, s1 <= s1)
  EXPECT_TRUE(t, s1 >= set_of(3, 4))
  EXPECT_TRUE(t, s1 > set_of(3, 4))
  res = set_of(1, 2)
  EXPECT_TRUE(t, res%is_disjoint(set_of(5, 6)))
  EXPECT_FALSE(t, s1%is_disjoint(s2))
  call t%end_case()

  !--- 4. Stress rehash, conversions, DTIO ---
  call t%start_case('stress_conversions_dtio')
  call s%clear()
  do i = 1, 150
    call s%add(i, st)
  end do
  EXPECT_EQ(t, s%len(), 150)
  do i = 1, 100
    call s%remove(i, st)
  end do
  EXPECT_EQ(t, s%len(), 50)
  do i = 101, 150
    EXPECT_TRUE(t, s%contains(i))
  end do

  s = set_of(1, 'hi')
  lst = s%to_list()
  tup = s%to_tuple()
  EXPECT_EQ(t, lst%len(), 2)
  EXPECT_EQ(t, tup%len(), 2)

  write(buf, '(dt)') s
  EXPECT_EQ(t, trim(buf), "{1, 'hi'}")
  call t%end_case()

  call t%summary()
end program test_set
