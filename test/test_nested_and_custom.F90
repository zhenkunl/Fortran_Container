#include "unittest_macros.inc"
module test_nested_custom_mod
  use iso_fortran_env, only: i8 => int64
  use string, only: string_t
  use container, only: hashable_t
  implicit none

  type, extends(hashable_t) :: record_key_t
    type(string_t) :: ns
    integer        :: id = 0
  contains
    procedure, pass(self) :: equals => rk_equals
    procedure, pass(self) :: hash   => rk_hash
    procedure, pass(self) :: repr   => rk_repr
  end type record_key_t

contains

  function rk_equals(self, other) result(eq)
    class(record_key_t), intent(in) :: self
    class(*), intent(in)            :: other
    logical                         :: eq
    eq = .false.
    select type (o => other)
    type is (record_key_t)
      eq = (self%ns == o%ns .and. self%id == o%id)
    end select
  end function rk_equals

  function rk_hash(self) result(h)
    class(record_key_t), intent(in) :: self
    integer(i8)                     :: h
    integer                         :: i
    character(len=:), allocatable   :: s
    s = self%ns%char()
    h = int(self%id, i8) * 1000003_i8
    do i = 1, len(s)
      h = h * 31_i8 + int(iachar(s(i:i)), i8)
    end do
  end function rk_hash

  function rk_repr(self) result(s)
    class(record_key_t), intent(in) :: self
    type(string_t)                  :: s
    s = self%ns // ':' // string_t(self%id)
  end function rk_repr
end module test_nested_custom_mod

program test_nested_and_custom
  use iso_fortran_env, only: r8 => real64
  use string, only: string_t
  use unittest, only: unittest_t
  use container, only: any_t, list_t, tuple_t, dict_t, set_t, deque_t, stack_t, queue_t, &
                       list_of, tuple_of, set_of, deque_of, CONTAINER_OK
  use test_nested_custom_mod, only: record_key_t
  implicit none

  type(unittest_t) :: t
  type(dict_t)     :: root, cfg, cfg_out, copy_root
  type(list_t)     :: items, items_out
  type(tuple_t)    :: coord
  type(set_t)      :: tags, tags_out
  type(deque_t)    :: hist, hist_out
  type(stack_t)    :: stk, stk_out
  type(queue_t)    :: q, q_out
  type(any_t)      :: a
  type(record_key_t) :: rk1, rk2
  integer          :: st

  call t%init('Fortran_Container::nested_and_custom', color=.false.)

  !--- 1. JSON-like deep nesting: dict -> list -> dict -> set/tuple/deque/stack/queue ---
  call t%start_case('deep_json_like_structure')
  call cfg%set('tol', 1.0e-8_r8)
  call cfg%set('max_iter', 500)
  call cfg%set('labels', list_of('alpha', 'beta', 'gamma'))
  call cfg%set('coords', tuple_of(1.0_r8, 2.0_r8, 3.0_r8))

  tags = set_of('cfd', 'fem', 'mpi')
  hist = deque_of('init', 'solve', 'post')
  call stk%push('frame0')
  call stk%push('frame1')
  call q%enqueue('job1')
  call q%enqueue('job2')

  call root%set('config', cfg)
  call root%set('tags', tags)
  call root%set('history', hist)
  call root%set('stack', stk)
  call root%set('queue', q)

  ! Deep copy isolation
  copy_root = root%copy()
  call cfg%set('max_iter', 999)
  call root%set('config', cfg)

  call copy_root%get('config', cfg_out, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, cfg_out%get_int('max_iter'), 500)
  EXPECT_NEAR(t, cfg_out%get_real64('tol'), 1.0e-8_r8)

  call cfg_out%get('labels', items_out, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, items_out == list_of('alpha', 'beta', 'gamma'))

  call cfg_out%get('coords', coord, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, coord%get_real64(3), 3.0_r8)

  call copy_root%get('tags', tags_out, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, tags_out == set_of('mpi', 'cfd', 'fem'))

  call copy_root%get('history', hist_out, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, hist_out == deque_of('init', 'solve', 'post'))

  call copy_root%get('stack', stk_out, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, stk_out == stk)

  call copy_root%get('queue', q_out, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, q_out == q)

  ! Deep equality detects nested mutation
  EXPECT_TRUE(t, root /= copy_root)
  call t%end_case()

  !--- 2. Custom hashable_t inside tuple keys, sets, dicts, and lists ---
  call t%start_case('custom_hashable_in_all_containers')
  rk1 = record_key_t(string_t('mesh'), 10)
  rk2 = record_key_t(string_t('mesh'), 20)

  tags = set_of(rk1, rk2, record_key_t(string_t('mesh'), 10))
  EXPECT_EQ(t, tags%len(), 2)
  EXPECT_TRUE(t, tags%contains(rk1))

  call root%clear()
  call root%set(tuple_of(rk1, 'v1'), 100, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  call root%set(tuple_of(rk2, 'v2'), 200, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, root%get_int(tuple_of(record_key_t(string_t('mesh'), 10), 'v1')), 100)
  EXPECT_EQ(t, root%get_int(tuple_of(record_key_t(string_t('mesh'), 20), 'v2')), 200)

  items = list_of(rk1, rk2)
  EXPECT_TRUE(t, items%contains(record_key_t(string_t('mesh'), 20)))
  a = items%at(1)
  EXPECT_EQ(t, a%repr(), string_t('mesh:10'))
  call t%end_case()

  call t%summary()
end program test_nested_and_custom
