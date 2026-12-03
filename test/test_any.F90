#include "unittest_macros.inc"
module test_any_custom_mod
  use iso_fortran_env, only: i8 => int64
  use string, only: string_t
  use container, only: hashable_t
  implicit none

  type, extends(hashable_t) :: point_t
    integer :: x = 0
    integer :: y = 0
  contains
    procedure, pass(self) :: equals => point_equals
    procedure, pass(self) :: hash   => point_hash
    procedure, pass(self) :: repr   => point_repr
  end type point_t

  type :: raw_box_t
    integer :: tag = 0
  end type raw_box_t

contains

  function point_equals(self, other) result(eq)
    class(point_t), intent(in) :: self
    class(*), intent(in)       :: other
    logical                    :: eq

    eq = .false.
    select type (o => other)
    type is (point_t)
      eq = (self%x == o%x .and. self%y == o%y)
    end select
  end function point_equals

  function point_hash(self) result(h)
    class(point_t), intent(in) :: self
    integer(i8)                :: h
    h = int(self%x, i8) * 1000003_i8 + int(self%y, i8)
  end function point_hash

  function point_repr(self) result(s)
    class(point_t), intent(in) :: self
    type(string_t)             :: s
    s = 'Point(' // string_t(self%x) // ', ' // string_t(self%y) // ')'
  end function point_repr
end module test_any_custom_mod

program test_any
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, &
                             r4 => real32, r8 => real64
#ifdef FORTRAN_CONTAINER_HAS_REAL128
  use iso_fortran_env, only: r16 => real128
#endif
  use string, only: string_t
  use unittest, only: unittest_t
  use container, only: any_t, any, none_val, list_of, tuple_of, &
                       CONTAINER_OK, CONTAINER_ERR_TYPE, CONTAINER_ERR_UNHASHABLE, &
                       CONTAINER_ERR_EMPTY
  use test_any_custom_mod, only: point_t, raw_box_t
  implicit none

  type(unittest_t)               :: t
  type(any_t), target            :: a, b, c
  integer(i1)                    :: v_i1
  integer(i2)                    :: v_i2
  integer(i4)                    :: v_i4
  integer(i8)                    :: v_i8
  real(r4)                       :: v_r4
  real(r8)                       :: v_r8
#ifdef FORTRAN_CONTAINER_HAS_REAL128
  real(r16)                      :: v_r16
  complex(r16)                   :: v_c16
#endif
  complex(r4)                    :: v_c4
  complex(r8)                    :: v_c8
  logical                        :: v_l
  character(len=:), allocatable  :: v_ch
  type(string_t)                 :: v_s
  class(*), allocatable          :: raw
  class(*), pointer              :: ptr
  integer                        :: st
  character(len=128)             :: buf

  call t%init('Fortran_Container::any_t', color=.false.)

  !--- 1. None & uninitialized ---
  call t%start_case('none_and_uninitialized')
  EXPECT_TRUE(t, a%is_none())
  EXPECT_TRUE(t, a == none_val())
  EXPECT_EQ(t, a%type_name(), string_t('none'))
  EXPECT_EQ(t, a%repr(), string_t('None'))
  EXPECT_TRUE(t, a%is_hashable())
  call a%get_raw(raw, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_EMPTY)
  call t%end_case()

  !--- 2. Intrinsic types, assignment, and extraction ---
  call t%start_case('intrinsic_assignment_and_get')
  a = 42_i4
  EXPECT_TRUE(t, a%is_int())
  EXPECT_FALSE(t, a%is_real())
  EXPECT_EQ(t, a%as_int(), 42_i4)
  EXPECT_EQ(t, a%as_int64(), 42_i8)
  call a%get(v_i1, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, v_i1, 42_i1)
  call a%get(v_i2, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, v_i2, 42_i2)
  call a%get(v_i4, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, v_i4, 42_i4)
  call a%get(v_i8, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, v_i8, 42_i8)
  call a%get(v_r8, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_TYPE)
  EXPECT_NEAR(t, a%as_real64(default=-1.5_r8), -1.5_r8)

  ! Out-of-range narrow integer extraction fails cleanly
  a = 500_i4
  call a%get(v_i1, st)
  EXPECT_EQ(t, st, CONTAINER_ERR_TYPE)

  a = 3.25_r8
  EXPECT_TRUE(t, a%is_real())
  call a%get(v_r4, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, v_r4, 3.25_r4)
  call a%get(v_r8, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, v_r8, 3.25_r8)

#ifdef FORTRAN_CONTAINER_HAS_REAL128
  a = 1.5_r16
  call a%get(v_r16, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, v_r16, 1.5_r16)
  a = (2.0_r16, -3.0_r16)
  call a%get(v_c16, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, v_c16, (2.0_r16, -3.0_r16))
#endif

  a = (1.5_r8, -2.5_r8)
  EXPECT_TRUE(t, a%is_complex())
  call a%get(v_c4, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, v_c4, (1.5_r4, -2.5_r4))
  call a%get(v_c8, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_NEAR(t, v_c8, (1.5_r8, -2.5_r8))

  a = .true.
  EXPECT_TRUE(t, a%is_logical())
  call a%get(v_l, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_TRUE(t, v_l)
  EXPECT_EQ(t, a%repr(), string_t('True'))

  a = 'hello'
  EXPECT_TRUE(t, a%is_string())
  call a%get(v_ch, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, v_ch, 'hello')
  call a%get(v_s, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, v_s, string_t('hello'))
  EXPECT_EQ(t, a%str(), string_t('hello'))
  EXPECT_EQ(t, a%repr(), string_t("'hello'"))
  call t%end_case()

  !--- 3. Idempotent any(any(x)) and character/string_t equivalence ---
  call t%start_case('idempotence_and_equality')
  a = any(any('fortran'))
  b = any(string_t('fortran'))
  EXPECT_TRUE(t, a == b)
  EXPECT_EQ(t, a%hash(st), b%hash())
  EXPECT_EQ(t, st, CONTAINER_OK)

  ! Integer kind cross-equality and identical hash
  a = any(100_i4)
  b = any(100_i8)
  c = any(100_i2)
  EXPECT_TRUE(t, a == b)
  EXPECT_TRUE(t, b == c)
  EXPECT_EQ(t, a%hash(), b%hash())
  EXPECT_EQ(t, b%hash(), c%hash())

  ! Distinct types do not conflate
  EXPECT_TRUE(t, any(1_i4) /= any(1.0_r8))
  EXPECT_TRUE(t, any(1_i4) /= any(.true.))
  EXPECT_TRUE(t, any(0_i4) /= none_val())

  ! Relational ordering
  EXPECT_TRUE(t, any(1) < any(2))
  EXPECT_TRUE(t, any(2) <= any(2))
  EXPECT_TRUE(t, any(3.5_r8) > any(2.5_r8))
  EXPECT_TRUE(t, any('apple') < any('banana'))
  EXPECT_TRUE(t, any(.false.) < any(.true.))
  EXPECT_FALSE(t, any(1) < any('a'))
  EXPECT_FALSE(t, any(1) > any('a'))

  ! Negative zero hash matches positive zero
  a = any(-0.0_r8)
  b = any(0.0_r8)
  EXPECT_TRUE(t, a == b)
  EXPECT_EQ(t, a%hash(), b%hash())
  call t%end_case()

  !--- 4. Custom hashable_t and raw user types ---
  call t%start_case('custom_types_and_ref')
  a = any(point_t(3, 4))
  b = any(point_t(3, 4))
  c = any(point_t(4, 3))
  EXPECT_TRUE(t, a%is_hashable())
  EXPECT_TRUE(t, a == b)
  EXPECT_TRUE(t, a /= c)
  EXPECT_EQ(t, a%hash(st), b%hash())
  EXPECT_EQ(t, st, CONTAINER_OK)
  EXPECT_EQ(t, a%repr(), string_t('Point(3, 4)'))

  a = any(raw_box_t(77))
  EXPECT_FALSE(t, a%is_hashable())
  v_i8 = a%hash(st)
  EXPECT_EQ(t, st, CONTAINER_ERR_UNHASHABLE)
  call a%get_raw(raw, st)
  EXPECT_EQ(t, st, CONTAINER_OK)
  select type (rb => raw)
  type is (raw_box_t)
    EXPECT_EQ(t, rb%tag, 77)
  class default
    call t%fail('Expected raw_box_t from get_raw')
  end select

  ptr => a%ref()
  EXPECT_TRUE(t, associated(ptr))
  select type (rb => ptr)
  type is (raw_box_t)
    EXPECT_EQ(t, rb%tag, 77)
  class default
    call t%fail('Expected raw_box_t from ref')
  end select
  call t%end_case()

  !--- 5. Nested containers & DTIO ---
  call t%start_case('nested_and_dtio')
  a = any(list_of(1, 'hi', tuple_of(2, 3)))
  EXPECT_TRUE(t, a%is_list())
  EXPECT_FALSE(t, a%is_hashable())
  write(buf, '(dt)') a
  EXPECT_EQ(t, trim(buf), "[1, 'hi', (2, 3)]")

  call a%clear()
  EXPECT_TRUE(t, a%is_none())
  call t%end_case()

  call t%summary()
end program test_any
