#include "unittest_macros.inc"
program test_deque_stack_queue
  use iso_fortran_env, only: r8 => real64
  use string, only: string_t
  use unittest, only: unittest_t
  use container, only: any_t, list_t, tuple_t, deque_t, stack_t, queue_t, &
                       deque, deque_of, list_of, tuple_of, &
                       CONTAINER_OK, CONTAINER_ERR_EMPTY, CONTAINER_ERR_INDEX, &
                       CONTAINER_ERR_KEY, CONTAINER_ERR_VALUE
  implicit none

  type(unittest_t)   :: t
  type(deque_t)      :: dq, dq2, cp
  type(stack_t)      :: stk, stk2
  type(queue_t)      :: q, q2
  type(any_t)        :: item
  type(list_t)       :: lst
  type(tuple_t)      :: tup
  integer            :: st, i
  character(len=128) :: buf

  call t%init('Fortran_Container::deque_stack_queue', color=.false.)

  !--- 1. Deque basic double-ended operations & ring-buffer wraparound ---
  call t%start_case('deque_basic_and_wraparound')
  EXPECT_TRUE(t, dq%is_empty())
  EXPECT_EQ(t, dq%len(), 0)
  EXPECT_EQ(t, dq%maxlen(), -1)
  EXPECT_EQ(t, dq%repr(), string_t('deque([])'))

  call dq%append(2)
  call dq%append(3)
  call dq%append_left(1)
  call dq%append_left(0)
  EXPECT_EQ(t, dq%len(), 4)
  EXPECT_TRUE(t, dq == deque_of(0, 1, 2, 3))
  EXPECT_EQ(t, dq%get_int(1), 0)
  EXPECT_EQ(t, dq%get_int(-1), 3)

  ! Force wraparound & growth across circular buffer boundary
  do i = 1, 20
    call dq%pop_left(item, st)
    EXPECT_EQ(t, st, CONTAINER_OK)
    call dq%append(i + 10)
    call dq%append_left(-i)
  end do
  EXPECT_EQ(t, dq%len(), 24)
  EXPECT_EQ(t, dq%get_int(1), -20)
  EXPECT_EQ(t, dq%get_int(-1), 30)

  call dq%set(1, 'head', st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, dq%get_str(1), string_t('head'))
  call dq%set(999, 0, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_INDEX)
  call t%end_case()

  !--- 2. Deque maxlen ring buffer (Python collections.deque(maxlen=N)) ---
  call t%start_case('deque_maxlen')
  call dq%init(maxlen=-2, stat=st)
  EXPECT_EQ(t, st, CONTAINER_ERR_VALUE)

  call dq%init(maxlen=3, stat=st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, dq%maxlen(), 3)
  EXPECT_FALSE(t, dq%is_full())

  call dq%append(1)
  call dq%append(2)
  call dq%append(3)
  EXPECT_TRUE(t, dq%is_full())
  call dq%append(4)        ! drops 1 from left -> [2, 3, 4]
  EXPECT_TRUE(t, dq == deque_of(2, 3, 4))
  call dq%append_left(9)   ! drops 4 from right -> [9, 2, 3]
  EXPECT_TRUE(t, dq == deque_of(9, 2, 3))
  EXPECT_EQ(t, dq%repr(), string_t('deque([9, 2, 3], maxlen=3)'))

  ! maxlen=0 discards everything
  call dq%init(maxlen=0, stat=st)
  call dq%append(1)
  call dq%append_left(2)
  EXPECT_TRUE(t, dq%is_empty())
  EXPECT_TRUE(t, dq%is_full())
  call t%end_case()

  !--- 3. Deque rotate, reverse, search, remove, extend, conversions ---
  call t%start_case('deque_rotate_reverse_search')
  dq = deque_of(1, 2, 3, 4, 5)
  call dq%rotate(2)        ! [4, 5, 1, 2, 3]
  EXPECT_TRUE(t, dq == deque_of(4, 5, 1, 2, 3))
  call dq%rotate(-2)       ! [1, 2, 3, 4, 5]
  EXPECT_TRUE(t, dq == deque_of(1, 2, 3, 4, 5))
  call dq%reverse()
  EXPECT_TRUE(t, dq == deque_of(5, 4, 3, 2, 1))

  EXPECT_TRUE(t, dq%contains(3))
  EXPECT_EQ(t, dq%count(3), 1)
  call dq%remove(3, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, dq == deque_of(5, 4, 2, 1))
  call dq%remove(99, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_KEY)

  call dq%extend(list_of(0, -1))
  EXPECT_TRUE(t, dq == deque_of(5, 4, 2, 1, 0, -1))
  call dq%extend_left(list_of(6, 7))
  EXPECT_TRUE(t, dq == deque_of(7, 6, 5, 4, 2, 1, 0, -1))

  cp = dq%copy()
  EXPECT_TRUE(t, cp == dq)
  lst = dq%to_list()
  tup = dq%to_tuple()
  EXPECT_EQ(t, lst%len(), 8)
  EXPECT_EQ(t, tup%len(), 8)

  dq2 = deque(list_of('a', 'b'))
  write(buf, '(dt)') dq2
  EXPECT_EQ(t, trim(buf), "deque(['a', 'b'])")

  call dq%clear()
  call dq%pop(item, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  call dq%pop_left(item, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  call t%end_case()

  !--- 4. Stack (LIFO) ---
  call t%start_case('stack_lifo')
  EXPECT_TRUE(t, stk%is_empty())
  call stk%push(10)
  call stk%push('mid')
  call stk%push(3.5_r8)
  EXPECT_EQ(t, stk%len(), 3)
  item = stk%top()
  EXPECT_NEAR(t, item%as_real64(), 3.5_r8)

  stk2 = stk%copy()
  EXPECT_TRUE(t, stk == stk2)
  write(buf, '(dt)') stk
  EXPECT_EQ(t, trim(buf), "stack([10, 'mid', 3.5])")

  call stk%pop(item, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, item%as_real64(), 3.5_r8)
  call stk%pop(item, st)
  EXPECT_EQ(t, item%as_string(), string_t('mid'))
  call stk%pop(item, st)
  EXPECT_EQ(t, item%as_int(), 10)
  EXPECT_TRUE(t, stk%is_empty())
  call stk%pop(item, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  call t%end_case()

  !--- 5. Queue (FIFO) ---
  call t%start_case('queue_fifo')
  EXPECT_TRUE(t, q%is_empty())
  call q%enqueue('first')
  call q%enqueue(2)
  call q%push(tuple_of(3, 4))
  EXPECT_EQ(t, q%len(), 3)
  item = q%front()
  EXPECT_EQ(t, item%as_string(), string_t('first'))
  item = q%back()
  EXPECT_TRUE(t, item%is_tuple())

  q2 = q%copy()
  EXPECT_TRUE(t, q == q2)
  write(buf, '(dt)') q
  EXPECT_EQ(t, trim(buf), "queue(['first', 2, (3, 4)])")

  call q%dequeue(item, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, item%as_string(), string_t('first'))
  call q%pop(item, st)
  EXPECT_EQ(t, item%as_int(), 2)
  call q%dequeue(item, st)
  EXPECT_TRUE(t, item%as_tuple() == tuple_of(3, 4))
  EXPECT_TRUE(t, q%is_empty())
  call q%dequeue(item, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  call t%end_case()

  call t%summary()
end program test_deque_stack_queue
