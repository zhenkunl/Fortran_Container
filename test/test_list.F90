#include "unittest_macros.inc"
program test_list
  use iso_fortran_env, only: i4 => int32, i8 => int64, r8 => real64
  use string, only: string_t
  use unittest, only: unittest_t
  use container, only: any_t, any, list_t, tuple_t, list, list_of, tuple_of, &
                       CONTAINER_OK, CONTAINER_ERR_INDEX, CONTAINER_ERR_EMPTY, &
                       CONTAINER_ERR_KEY, CONTAINER_ERR_TYPE
  implicit none

  type(unittest_t)  :: t
  type(list_t)      :: lst, lst2, sl, cp, inner, empty_mul
  type(tuple_t)     :: tup
  type(any_t)       :: popped, item
  integer           :: st, iv, i
  real(r8)          :: rv
  type(string_t)    :: sv
  character(len=128):: buf

  call t%init('Fortran_Container::list_t', color=.false.)

  !--- 1. Empty & constructors ---
  call t%start_case('constructors')
  EXPECT_TRUE(t, lst%is_empty())
  EXPECT_EQ(t, lst%len(), 0)
  EXPECT_EQ(t, lst%repr(), string_t('[]'))

  lst = list_of(1, 'two', 3.5_r8, .true.)
  EXPECT_EQ(t, lst%len(), 4)
  EXPECT_FALSE(t, lst%is_empty())
  EXPECT_EQ(t, lst%get_int(1), 1)
  EXPECT_EQ(t, lst%get_str(2), string_t('two'))
  EXPECT_NEAR(t, lst%get_real64(3), 3.5_r8)
  EXPECT_TRUE(t, lst%get_logical(4))

  lst2 = list([10_i4, 20_i4, 30_i4])
  EXPECT_EQ(t, lst2%len(), 3)
  item = lst2%front()
  EXPECT_EQ(t, item%as_int(), 10)
  item = lst2%back()
  EXPECT_EQ(t, item%as_int(), 30)

  lst2 = list([any(1), any('x'), any(2.5_r8)])
  EXPECT_EQ(t, lst2%len(), 3)
  EXPECT_NEAR(t, lst2%get_real64(-1), 2.5_r8)
  call t%end_case()

  !--- 2. Append, insert, set, pop, remove, erase, clear ---
  call t%start_case('mutators')
  call lst%clear()
  EXPECT_TRUE(t, lst%is_empty())

  do i = 1, 20
    call lst%append(i)
  end do
  EXPECT_EQ(t, lst%len(), 20)
  EXPECT_GE(t, lst%capacity(), 20)
  EXPECT_EQ(t, lst%get_int(-1), 20)
  EXPECT_EQ(t, lst%get_int(-20), 1)

  ! Out-of-bounds safe get/set
  call lst%get(99, iv, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_INDEX)
  call lst%set(99, 0, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_INDEX)

  ! Insert front, middle, negative, past-end
  lst = list_of(10, 20, 30)
  call lst%insert(1, 5)        ! [5, 10, 20, 30]
  call lst%insert(-1, 25)      ! [5, 10, 20, 25, 30]
  call lst%insert(100, 40)     ! [5, 10, 20, 25, 30, 40]
  EXPECT_TRUE(t, lst == list_of(5, 10, 20, 25, 30, 40))

  call lst%set(-1, 99, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  item = lst%back()
  EXPECT_EQ(t, item%as_int(), 99)

  ! Pop default (back) and indexed
  call lst%pop(val=popped, stat=st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, popped%as_int(), 99)
  call lst%pop(2, popped, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, popped%as_int(), 10)
  EXPECT_TRUE(t, lst == list_of(5, 20, 25, 30))

  ! Remove by value
  call lst%remove(25, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, lst == list_of(5, 20, 30))
  call lst%remove(999, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_KEY)

  ! Erase range
  lst = list_of(1, 2, 3, 4, 5)
  call lst%erase(2, 4, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, lst == list_of(1, 5))

  ! Pop empty
  call lst%clear()
  call lst%pop(val=popped, stat=st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  EXPECT_TRUE(t, popped%is_none())
  call t%end_case()

  !--- 3. Extend (including self-extend), reserve, shrink_to_fit ---
  call t%start_case('extend_and_capacity')
  lst = list_of(1, 2)
  call lst%extend(lst)
  EXPECT_TRUE(t, lst == list_of(1, 2, 1, 2))
  call lst%extend(tuple_of('a', 'b'))
  EXPECT_TRUE(t, lst == list_of(1, 2, 1, 2, 'a', 'b'))
  call lst%reserve(64)
  EXPECT_GE(t, lst%capacity(), 64)
  call lst%shrink_to_fit()
  EXPECT_EQ(t, lst%capacity(), 6)
  call t%end_case()

  !--- 4. Search: contains, index, count ---
  call t%start_case('search')
  lst = list_of('a', 1, 'b', 1, 'a', 2)
  EXPECT_TRUE(t, lst%contains('b'))
  EXPECT_FALSE(t, lst%contains('z'))
  EXPECT_EQ(t, lst%index(1), 2)
  EXPECT_EQ(t, lst%index(1, start=3), 4)
  EXPECT_EQ(t, lst%index(1, start=5), 0)
  EXPECT_EQ(t, lst%count('a'), 2)
  EXPECT_EQ(t, lst%count(1_i8), 2)
  call t%end_case()

  !--- 5. Slicing, reverse, sort ---
  call t%start_case('slice_reverse_sort')
  lst = list_of(10, 20, 30, 40, 50)
  sl = lst%slice(2, 4)
  EXPECT_TRUE(t, sl == list_of(20, 30, 40))
  sl = lst%slice(step=2)
  EXPECT_TRUE(t, sl == list_of(10, 30, 50))
  sl = lst%slice(step=-1)
  EXPECT_TRUE(t, sl == list_of(50, 40, 30, 20, 10))
  sl = lst%slice(-2, -1)
  EXPECT_TRUE(t, sl == list_of(40, 50))
  sl = lst%slice(step=0)
  EXPECT_TRUE(t, sl%is_empty())

  call lst%reverse()
  EXPECT_TRUE(t, lst == list_of(50, 40, 30, 20, 10))

  lst = list_of(5, 1, 4, 2, 8, 5, 3)
  call lst%sort(stat=st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, lst == list_of(1, 2, 3, 4, 5, 5, 8))
  call lst%sort(reverse=.true., stat=st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, lst == list_of(8, 5, 5, 4, 3, 2, 1))

  ! Incomparable elements keep original list intact
  lst = list_of(3, 'a', 1)
  call lst%sort(stat=st)
  EXPECT_EQ(t, st, CONTAINER_ERR_TYPE)
  EXPECT_TRUE(t, lst == list_of(3, 'a', 1))
  call t%end_case()

  !--- 6. Operators, deep copy, nesting, DTIO ---
  call t%start_case('operators_nesting_dtio')
  lst = list_of(1, 2) // list_of(3, 4)
  EXPECT_TRUE(t, lst == list_of(1, 2, 3, 4))
  EXPECT_TRUE(t, list_of(0) * 3 == list_of(0, 0, 0))
  EXPECT_TRUE(t, 2 * list_of('x', 'y') == list_of('x', 'y', 'x', 'y'))
  empty_mul = list_of(1, 2) * 0
  EXPECT_TRUE(t, empty_mul%is_empty())

  EXPECT_TRUE(t, list_of(1, 2) < list_of(1, 3))
  EXPECT_TRUE(t, list_of(1, 2) < list_of(1, 2, 0))
  EXPECT_TRUE(t, list_of(2) > list_of(1, 9, 9))

  ! Deep copy independence
  inner = list_of(10, 20)
  lst = list_of('root', inner)
  cp = lst%copy()
  call inner%append(30)
  call cp%get(2, lst2, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, lst2 == list_of(10, 20))
  call lst%get(1, sv, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, sv, string_t('root'))

  ! Convert to tuple and check typed get
  lst = list_of(1, 2.5_r8, 'ok')
  call lst%get(2, rv, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, rv, 2.5_r8)
  tup = lst%to_tuple()
  EXPECT_EQ(t, tup%len(), 3)

  write(buf, '(dt)') list_of(1, 'a', list_of(2, 3))
  EXPECT_EQ(t, trim(buf), "[1, 'a', [2, 3]]")
  call t%end_case()

  call t%summary()
end program test_list
