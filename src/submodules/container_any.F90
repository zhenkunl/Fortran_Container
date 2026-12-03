!> Submodule implementing `any_t` dynamic value boxing, typed extraction,
!> comparisons, hashing, Python-style `repr`/`str`, and DTIO.
submodule (container_types) container_any
  use string_type, only: string_t_ifx_ => string_t
  implicit none

  integer(i8), parameter :: TAG_NONE     = 101_i8
  integer(i8), parameter :: TAG_INT      = 203_i8
  integer(i8), parameter :: TAG_REAL     = 307_i8
  integer(i8), parameter :: TAG_COMPLEX  = 409_i8
  integer(i8), parameter :: TAG_LOGICAL  = 509_i8
  integer(i8), parameter :: TAG_STRING   = 607_i8
  integer(i8), parameter :: TAG_HASHABLE = 809_i8

contains

  !--- Internal extraction helpers ---

  pure subroutine extract_int64(a, val, ok)
    class(any_t), intent(in) :: a
    integer(i8), intent(out) :: val
    logical, intent(out)     :: ok

    val = 0_i8
    ok = .false.
    if (.not. allocated(a%val_)) return

    select type (v => a%val_)
    type is (integer(i1))
      val = int(v, i8)
      ok = .true.
    type is (integer(i2))
      val = int(v, i8)
      ok = .true.
    type is (integer(i4))
      val = int(v, i8)
      ok = .true.
    type is (integer(i8))
      val = v
      ok = .true.
    end select
  end subroutine extract_int64

  pure subroutine extract_real64(a, val, ok)
    class(any_t), intent(in) :: a
    real(r8), intent(out)    :: val
    logical, intent(out)     :: ok

    val = 0.0_r8
    ok = .false.
    if (.not. allocated(a%val_)) return

    select type (v => a%val_)
    type is (real(r4))
      val = real(v, r8)
      ok = .true.
    type is (real(r8))
      val = v
      ok = .true.
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (real(r16))
      val = real(v, r8)
      ok = .true.
#endif
    end select
  end subroutine extract_real64

  pure subroutine extract_complex64(a, val, ok)
    class(any_t), intent(in) :: a
    complex(r8), intent(out) :: val
    logical, intent(out)     :: ok

    val = (0.0_r8, 0.0_r8)
    ok = .false.
    if (.not. allocated(a%val_)) return

    select type (v => a%val_)
    type is (complex(r4))
      val = cmplx(real(v, r8), aimag(v), kind=r8)
      ok = .true.
    type is (complex(r8))
      val = v
      ok = .true.
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (complex(r16))
      val = cmplx(real(v, r8), real(aimag(v), r8), kind=r8)
      ok = .true.
#endif
    end select
  end subroutine extract_complex64

  pure function format_real64(x) result(s)
    real(r8), intent(in) :: x
    type(string_t)       :: s
    character(len=64)    :: buf
    integer              :: n, dot_pos, exp_pos

    write(buf, '(g0)') x
    buf = adjustl(buf)
    n = len_trim(buf)
    dot_pos = index(buf(1:n), '.')
    exp_pos = scan(buf(1:n), 'eEdD')
    if (dot_pos > 0 .and. exp_pos == 0) then
      do while (n > dot_pos + 1 .and. buf(n:n) == '0')
        n = n - 1
      end do
      if (n == dot_pos) then
        n = n + 1
        buf(n:n) = '0'
      end if
    end if
    if (n >= 1) then
      if (buf(1:1) == '.') then
        s = string_t('0' // buf(1:n))
        return
      else if (n >= 2) then
        if (buf(1:2) == '-.') then
          s = string_t('-0.' // buf(3:n))
          return
        end if
      end if
    end if
    s = string_t(buf(1:n))
  end function format_real64

  recursive subroutine any_box_raw(dst, val)
    class(*), allocatable, intent(out) :: dst
    class(*), intent(in)               :: val

    select type (v => val)
    type is (integer(i1))
      allocate(dst, source=v)
    type is (integer(i2))
      allocate(dst, source=v)
    type is (integer(i4))
      allocate(dst, source=v)
    type is (integer(i8))
      allocate(dst, source=v)
    type is (real(r4))
      allocate(dst, source=v)
    type is (real(r8))
      allocate(dst, source=v)
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (real(r16))
      allocate(dst, source=v)
    type is (complex(r16))
      allocate(dst, source=v)
#endif
    type is (complex(r4))
      allocate(dst, source=v)
    type is (complex(r8))
      allocate(dst, source=v)
    type is (logical)
      allocate(dst, source=v)
    type is (character(len=*))
      allocate(string_t :: dst)
      select type (d => dst)
      type is (string_t)
        d = v
      end select
    type is (string_t)
      allocate(string_t :: dst)
      select type (d => dst)
      type is (string_t)
        d = v
      end select
    type is (list_t)
      allocate(list_t :: dst)
      select type (d => dst)
      type is (list_t)
        d = v
      end select
    type is (tuple_t)
      allocate(tuple_t :: dst)
      select type (d => dst)
      type is (tuple_t)
        d = v
      end select
    type is (dict_t)
      allocate(dict_t :: dst)
      select type (d => dst)
      type is (dict_t)
        d = v
      end select
    type is (set_t)
      allocate(set_t :: dst)
      select type (d => dst)
      type is (set_t)
        d = v
      end select
    type is (deque_t)
      allocate(deque_t :: dst)
      select type (d => dst)
      type is (deque_t)
        d = v
      end select
    type is (stack_t)
      allocate(stack_t :: dst)
      select type (d => dst)
      type is (stack_t)
        d = v
      end select
    type is (queue_t)
      allocate(queue_t :: dst)
      select type (d => dst)
      type is (queue_t)
        d = v
      end select
    class default
      allocate(dst, source=val)
    end select
  end subroutine any_box_raw

  !--- Constructors ---

  module function any(val) result(res)
    class(*), intent(in) :: val
    type(any_t)          :: res

    select type (v => val)
    type is (any_t)
      if (allocated(v%val_)) call any_box_raw(res%val_, v%val_)
    class default
      call any_box_raw(res%val_, v)
    end select
  end function any

  module function none_val() result(res)
    type(any_t) :: res
    if (allocated(res%val_)) deallocate(res%val_)
  end function none_val

  !--- Value assignment ---

  recursive subroutine any_assign_impl(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    class(any_t), intent(in)    :: rhs

    if (.not. allocated(rhs%val_)) then
      if (allocated(lhs%val_)) deallocate(lhs%val_)
    else if (.not. allocated(lhs%val_)) then
      call any_box_raw(lhs%val_, rhs%val_)
    else
      block
        class(*), allocatable :: tmp
        call any_box_raw(tmp, rhs%val_)
        call move_alloc(tmp, lhs%val_)
      end block
    end if
  end subroutine any_assign_impl

  module recursive subroutine any_assign_any(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    class(any_t), intent(in)    :: rhs
    call any_assign_impl(lhs, rhs)
  end subroutine any_assign_any

  module subroutine any_assign_i1(lhs, rhs)
    class(any_t), intent(out) :: lhs
    integer(i1), intent(in)   :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_i1

  module subroutine any_assign_i2(lhs, rhs)
    class(any_t), intent(out) :: lhs
    integer(i2), intent(in)   :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_i2

  module subroutine any_assign_i4(lhs, rhs)
    class(any_t), intent(out) :: lhs
    integer(i4), intent(in)   :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_i4

  module subroutine any_assign_i8(lhs, rhs)
    class(any_t), intent(out) :: lhs
    integer(i8), intent(in)   :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_i8

  module subroutine any_assign_r4(lhs, rhs)
    class(any_t), intent(out) :: lhs
    real(r4), intent(in)      :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_r4

  module subroutine any_assign_r8(lhs, rhs)
    class(any_t), intent(out) :: lhs
    real(r8), intent(in)      :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
  module subroutine any_assign_r16(lhs, rhs)
    class(any_t), intent(out) :: lhs
    real(r16), intent(in)     :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_r16

  module subroutine any_assign_c16(lhs, rhs)
    class(any_t), intent(out) :: lhs
    complex(r16), intent(in)  :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_c16
#endif

  module subroutine any_assign_c4(lhs, rhs)
    class(any_t), intent(out) :: lhs
    complex(r4), intent(in)   :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_c4

  module subroutine any_assign_c8(lhs, rhs)
    class(any_t), intent(out) :: lhs
    complex(r8), intent(in)   :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_c8

  module subroutine any_assign_logical(lhs, rhs)
    class(any_t), intent(out) :: lhs
    logical, intent(in)       :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_logical

  module subroutine any_assign_char(lhs, rhs)
    class(any_t), intent(out)    :: lhs
    character(len=*), intent(in) :: rhs
    allocate(lhs%val_, source=string_t(rhs))
  end subroutine any_assign_char

  module subroutine any_assign_string(lhs, rhs)
    class(any_t), intent(out)  :: lhs
    type(string_t), intent(in) :: rhs
    allocate(lhs%val_, source=rhs)
  end subroutine any_assign_string

  recursive subroutine any_assign_raw_impl(lhs, val)
    class(any_t), intent(inout) :: lhs
    class(*), intent(in)        :: val
    class(*), allocatable       :: tmp

    call any_box_raw(tmp, val)
    call move_alloc(tmp, lhs%val_)
  end subroutine any_assign_raw_impl

  module recursive subroutine any_assign_list(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    type(list_t), intent(in)    :: rhs
    call any_assign_raw_impl(lhs, rhs)
  end subroutine any_assign_list

  module recursive subroutine any_assign_tuple(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    type(tuple_t), intent(in)   :: rhs
    call any_assign_raw_impl(lhs, rhs)
  end subroutine any_assign_tuple

  module recursive subroutine any_assign_dict(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    type(dict_t), intent(in)    :: rhs
    call any_assign_raw_impl(lhs, rhs)
  end subroutine any_assign_dict

  module recursive subroutine any_assign_set(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    type(set_t), intent(in)     :: rhs
    call any_assign_raw_impl(lhs, rhs)
  end subroutine any_assign_set

  module recursive subroutine any_assign_deque(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    type(deque_t), intent(in)   :: rhs
    call any_assign_raw_impl(lhs, rhs)
  end subroutine any_assign_deque

  module recursive subroutine any_assign_stack(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    type(stack_t), intent(in)   :: rhs
    call any_assign_raw_impl(lhs, rhs)
  end subroutine any_assign_stack

  module recursive subroutine any_assign_queue(lhs, rhs)
    class(any_t), intent(inout) :: lhs
    type(queue_t), intent(in)   :: rhs
    call any_assign_raw_impl(lhs, rhs)
  end subroutine any_assign_queue

  !--- Comparison & Equality ---

  module recursive subroutine any_compare(lhs, rhs, cmp, stat)
    class(any_t), intent(in) :: lhs, rhs
    integer, intent(out)     :: cmp, stat
    integer(i8)             :: i1v, i2v
    real(r8)                :: r1v, r2v
    logical                 :: ok1, ok2

    cmp = 0
    stat = CONTAINER_ERR_TYPE

    if (.not. allocated(lhs%val_) .and. .not. allocated(rhs%val_)) then
      cmp = 0
      stat = CONTAINER_OK
      return
    else if (.not. allocated(lhs%val_) .or. .not. allocated(rhs%val_)) then
      return
    end if

    call extract_int64(lhs, i1v, ok1)
    call extract_int64(rhs, i2v, ok2)
    if (ok1 .and. ok2) then
      if (i1v < i2v) then
        cmp = -1
      else if (i1v > i2v) then
        cmp = 1
      else
        cmp = 0
      end if
      stat = CONTAINER_OK
      return
    end if

    call extract_real64(lhs, r1v, ok1)
    call extract_real64(rhs, r2v, ok2)
    if (ok1 .and. ok2) then
      if (r1v < r2v) then
        cmp = -1
        stat = CONTAINER_OK
      else if (r1v > r2v) then
        cmp = 1
        stat = CONTAINER_OK
      else if (r1v == r2v) then
        cmp = 0
        stat = CONTAINER_OK
      end if
      return
    end if

    select type (v1 => lhs%val_)
    type is (logical)
      select type (v2 => rhs%val_)
      type is (logical)
        if (v1 .eqv. v2) then
          cmp = 0
        else if (.not. v1 .and. v2) then
          cmp = -1
        else
          cmp = 1
        end if
        stat = CONTAINER_OK
      end select
    type is (string_t)
      select type (v2 => rhs%val_)
      type is (string_t)
        if (v1 < v2) then
          cmp = -1
        else if (v1 > v2) then
          cmp = 1
        else
          cmp = 0
        end if
        stat = CONTAINER_OK
      end select
    type is (list_t)
      select type (v2 => rhs%val_)
      type is (list_t)
        call list_compare(v1, v2, cmp, stat)
      end select
    type is (tuple_t)
      select type (v2 => rhs%val_)
      type is (tuple_t)
        call tuple_compare(v1, v2, cmp, stat)
      end select
    end select
  end subroutine any_compare

  module recursive function any_eq(lhs, rhs) result(eq)
    class(any_t), intent(in) :: lhs, rhs
    logical                  :: eq
    integer(i8)              :: i1v, i2v
    real(r8)                 :: r1v, r2v
    complex(r8)              :: c1v, c2v
    logical                  :: ok1, ok2

    eq = .false.
    if (.not. allocated(lhs%val_) .and. .not. allocated(rhs%val_)) then
      eq = .true.
      return
    else if (.not. allocated(lhs%val_) .or. .not. allocated(rhs%val_)) then
      return
    end if

    call extract_int64(lhs, i1v, ok1)
    call extract_int64(rhs, i2v, ok2)
    if (ok1 .and. ok2) then
      eq = (i1v == i2v)
      return
    end if

    call extract_real64(lhs, r1v, ok1)
    call extract_real64(rhs, r2v, ok2)
    if (ok1 .and. ok2) then
      eq = (r1v == r2v)
      return
    end if

    call extract_complex64(lhs, c1v, ok1)
    call extract_complex64(rhs, c2v, ok2)
    if (ok1 .and. ok2) then
      eq = (c1v == c2v)
      return
    end if

    select type (v1 => lhs%val_)
    type is (logical)
      select type (v2 => rhs%val_)
      type is (logical)
        eq = (v1 .eqv. v2)
      end select
    type is (string_t)
      select type (v2 => rhs%val_)
      type is (string_t)
        eq = (v1 == v2)
      end select
    type is (list_t)
      select type (v2 => rhs%val_)
      type is (list_t)
        eq = (v1 == v2)
      end select
    type is (tuple_t)
      select type (v2 => rhs%val_)
      type is (tuple_t)
        eq = (v1 == v2)
      end select
    type is (dict_t)
      select type (v2 => rhs%val_)
      type is (dict_t)
        eq = (v1 == v2)
      end select
    type is (set_t)
      select type (v2 => rhs%val_)
      type is (set_t)
        eq = (v1 == v2)
      end select
    type is (deque_t)
      select type (v2 => rhs%val_)
      type is (deque_t)
        eq = (v1 == v2)
      end select
    type is (stack_t)
      select type (v2 => rhs%val_)
      type is (stack_t)
        eq = (v1 == v2)
      end select
    type is (queue_t)
      select type (v2 => rhs%val_)
      type is (queue_t)
        eq = (v1 == v2)
      end select
    class is (hashable_t)
      eq = v1%equals(rhs%val_)
    end select
  end function any_eq

  module recursive function any_ne(lhs, rhs) result(ne)
    class(any_t), intent(in) :: lhs, rhs
    logical                  :: ne
    ne = .not. any_eq(lhs, rhs)
  end function any_ne

  module recursive function any_lt(lhs, rhs) result(lt)
    class(any_t), intent(in) :: lhs, rhs
    logical                  :: lt
    integer                  :: cmp, st
    call any_compare(lhs, rhs, cmp, st)
    lt = (st == CONTAINER_OK .and. cmp < 0)
  end function any_lt

  module recursive function any_le(lhs, rhs) result(le)
    class(any_t), intent(in) :: lhs, rhs
    logical                  :: le
    integer                  :: cmp, st
    call any_compare(lhs, rhs, cmp, st)
    le = (st == CONTAINER_OK .and. cmp <= 0)
  end function any_le

  module recursive function any_gt(lhs, rhs) result(gt)
    class(any_t), intent(in) :: lhs, rhs
    logical                  :: gt
    integer                  :: cmp, st
    call any_compare(lhs, rhs, cmp, st)
    gt = (st == CONTAINER_OK .and. cmp > 0)
  end function any_gt

  module recursive function any_ge(lhs, rhs) result(ge)
    class(any_t), intent(in) :: lhs, rhs
    logical                  :: ge
    integer                  :: cmp, st
    call any_compare(lhs, rhs, cmp, st)
    ge = (st == CONTAINER_OK .and. cmp >= 0)
  end function any_ge

  !--- Type predicates ---

  module pure function any_is_none(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .not. allocated(self%val_)
  end function any_is_none

  module pure function any_is_int(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (integer(i1))
      res = .true.
    type is (integer(i2))
      res = .true.
    type is (integer(i4))
      res = .true.
    type is (integer(i8))
      res = .true.
    end select
  end function any_is_int

  module pure function any_is_real(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (real(r4))
      res = .true.
    type is (real(r8))
      res = .true.
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (real(r16))
      res = .true.
#endif
    end select
  end function any_is_real

  module pure function any_is_complex(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (complex(r4))
      res = .true.
    type is (complex(r8))
      res = .true.
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (complex(r16))
      res = .true.
#endif
    end select
  end function any_is_complex

  module pure function any_is_logical(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (logical)
      res = .true.
    end select
  end function any_is_logical

  module pure function any_is_string(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (string_t)
      res = .true.
    end select
  end function any_is_string

  module pure function any_is_list(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (list_t)
      res = .true.
    end select
  end function any_is_list

  module pure function any_is_tuple(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (tuple_t)
      res = .true.
    end select
  end function any_is_tuple

  module pure function any_is_dict(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (dict_t)
      res = .true.
    end select
  end function any_is_dict

  module pure function any_is_set(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (set_t)
      res = .true.
    end select
  end function any_is_set

  module pure function any_is_deque(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (deque_t)
      res = .true.
    end select
  end function any_is_deque

  module pure function any_is_stack(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (stack_t)
      res = .true.
    end select
  end function any_is_stack

  module pure function any_is_queue(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res
    res = .false.
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (queue_t)
      res = .true.
    end select
  end function any_is_queue

  module recursive function any_is_hashable(self) result(res)
    class(any_t), intent(in) :: self
    logical                  :: res

    if (.not. allocated(self%val_)) then
      res = .true.
      return
    end if

    select type (v => self%val_)
    type is (integer(i1))
      res = .true.
    type is (integer(i2))
      res = .true.
    type is (integer(i4))
      res = .true.
    type is (integer(i8))
      res = .true.
    type is (real(r4))
      res = .true.
    type is (real(r8))
      res = .true.
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (real(r16))
      res = .true.
#endif
    type is (complex(r4))
      res = .true.
    type is (complex(r8))
      res = .true.
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (complex(r16))
      res = .true.
#endif
    type is (logical)
      res = .true.
    type is (string_t)
      res = .true.
    type is (tuple_t)
      res = v%is_hashable()
    class is (hashable_t)
      res = .true.
    class default
      res = .false.
    end select
  end function any_is_hashable

  module function any_type_name(self) result(name)
    class(any_t), intent(in) :: self
    type(string_t)           :: name

    if (.not. allocated(self%val_)) then
      name = 'none'
      return
    end if

    select type (v => self%val_)
    type is (integer(i1))
      name = 'int8'
    type is (integer(i2))
      name = 'int16'
    type is (integer(i4))
      name = 'int32'
    type is (integer(i8))
      name = 'int64'
    type is (real(r4))
      name = 'real32'
    type is (real(r8))
      name = 'real64'
#ifdef FORTRAN_CONTAINER_HAS_REAL128
    type is (real(r16))
      name = 'real128'
    type is (complex(r16))
      name = 'complex128'
#endif
    type is (complex(r4))
      name = 'complex32'
    type is (complex(r8))
      name = 'complex64'
    type is (logical)
      name = 'logical'
    type is (string_t)
      name = 'string'
    type is (list_t)
      name = 'list'
    type is (tuple_t)
      name = 'tuple'
    type is (dict_t)
      name = 'dict'
    type is (set_t)
      name = 'set'
    type is (deque_t)
      name = 'deque'
    type is (stack_t)
      name = 'stack'
    type is (queue_t)
      name = 'queue'
    class is (hashable_t)
      name = 'hashable'
    class default
      name = 'object'
    end select
  end function any_type_name

  !--- Typed extraction ---

  module subroutine any_get_i1(self, val, stat)
    class(any_t), intent(in)       :: self
    integer(i1), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer(i8)                    :: tmp
    logical                        :: ok

    val = 0_i1
    call extract_int64(self, tmp, ok)
    if (ok .and. tmp >= -int(huge(val), i8) - 1_i8 .and. tmp <= int(huge(val), i8)) then
      val = int(tmp, i1)
      if (present(stat)) stat = CONTAINER_OK
    else
      if (present(stat)) stat = CONTAINER_ERR_TYPE
    end if
  end subroutine any_get_i1

  module subroutine any_get_i2(self, val, stat)
    class(any_t), intent(in)       :: self
    integer(i2), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer(i8)                    :: tmp
    logical                        :: ok

    val = 0_i2
    call extract_int64(self, tmp, ok)
    if (ok .and. tmp >= -int(huge(val), i8) - 1_i8 .and. tmp <= int(huge(val), i8)) then
      val = int(tmp, i2)
      if (present(stat)) stat = CONTAINER_OK
    else
      if (present(stat)) stat = CONTAINER_ERR_TYPE
    end if
  end subroutine any_get_i2

  module subroutine any_get_i4(self, val, stat)
    class(any_t), intent(in)       :: self
    integer(i4), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer(i8)                    :: tmp
    logical                        :: ok

    val = 0_i4
    call extract_int64(self, tmp, ok)
    if (ok .and. tmp >= -int(huge(val), i8) - 1_i8 .and. tmp <= int(huge(val), i8)) then
      val = int(tmp, i4)
      if (present(stat)) stat = CONTAINER_OK
    else
      if (present(stat)) stat = CONTAINER_ERR_TYPE
    end if
  end subroutine any_get_i4

  module subroutine any_get_i8(self, val, stat)
    class(any_t), intent(in)       :: self
    integer(i8), intent(out)       :: val
    integer, intent(out), optional :: stat
    logical                        :: ok

    call extract_int64(self, val, ok)
    if (present(stat)) then
      if (ok) then
        stat = CONTAINER_OK
      else
        stat = CONTAINER_ERR_TYPE
      end if
    end if
  end subroutine any_get_i8

  module subroutine any_get_r4(self, val, stat)
    class(any_t), intent(in)       :: self
    real(r4), intent(out)          :: val
    integer, intent(out), optional :: stat
    real(r8)                       :: tmp
    logical                        :: ok

    val = 0.0_r4
    call extract_real64(self, tmp, ok)
    if (ok) then
      val = real(tmp, r4)
      if (present(stat)) stat = CONTAINER_OK
    else
      if (present(stat)) stat = CONTAINER_ERR_TYPE
    end if
  end subroutine any_get_r4

  module subroutine any_get_r8(self, val, stat)
    class(any_t), intent(in)       :: self
    real(r8), intent(out)          :: val
    integer, intent(out), optional :: stat
    logical                        :: ok

    call extract_real64(self, val, ok)
    if (present(stat)) then
      if (ok) then
        stat = CONTAINER_OK
      else
        stat = CONTAINER_ERR_TYPE
      end if
    end if
  end subroutine any_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
  module subroutine any_get_r16(self, val, stat)
    class(any_t), intent(in)       :: self
    real(r16), intent(out)         :: val
    integer, intent(out), optional :: stat

    val = 0.0_r16
    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return

    select type (v => self%val_)
    type is (real(r4))
      val = real(v, r16)
      if (present(stat)) stat = CONTAINER_OK
    type is (real(r8))
      val = real(v, r16)
      if (present(stat)) stat = CONTAINER_OK
    type is (real(r16))
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_r16

  module subroutine any_get_c16(self, val, stat)
    class(any_t), intent(in)       :: self
    complex(r16), intent(out)      :: val
    integer, intent(out), optional :: stat

    val = (0.0_r16, 0.0_r16)
    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return

    select type (v => self%val_)
    type is (complex(r4))
      val = cmplx(real(v, r16), real(aimag(v), r16), kind=r16)
      if (present(stat)) stat = CONTAINER_OK
    type is (complex(r8))
      val = cmplx(real(v, r16), real(aimag(v), r16), kind=r16)
      if (present(stat)) stat = CONTAINER_OK
    type is (complex(r16))
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_c16
#endif

  module subroutine any_get_c4(self, val, stat)
    class(any_t), intent(in)       :: self
    complex(r4), intent(out)       :: val
    integer, intent(out), optional :: stat
    complex(r8)                    :: tmp
    logical                        :: ok

    val = (0.0_r4, 0.0_r4)
    call extract_complex64(self, tmp, ok)
    if (ok) then
      val = cmplx(real(tmp, r4), real(aimag(tmp), r4), kind=r4)
      if (present(stat)) stat = CONTAINER_OK
    else
      if (present(stat)) stat = CONTAINER_ERR_TYPE
    end if
  end subroutine any_get_c4

  module subroutine any_get_c8(self, val, stat)
    class(any_t), intent(in)       :: self
    complex(r8), intent(out)       :: val
    integer, intent(out), optional :: stat
    logical                        :: ok

    call extract_complex64(self, val, ok)
    if (present(stat)) then
      if (ok) then
        stat = CONTAINER_OK
      else
        stat = CONTAINER_ERR_TYPE
      end if
    end if
  end subroutine any_get_c8

  module subroutine any_get_logical(self, val, stat)
    class(any_t), intent(in)       :: self
    logical, intent(out)           :: val
    integer, intent(out), optional :: stat

    val = .false.
    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (logical)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_logical

  module subroutine any_get_char(self, val, stat)
    class(any_t), intent(in)                   :: self
    character(len=:), allocatable, intent(out) :: val
    integer, intent(out), optional             :: stat

    val = ''
    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (string_t)
      val = v%char()
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_char

  module subroutine any_get_string(self, val, stat)
    class(any_t), intent(in)       :: self
    type(string_t), intent(out)    :: val
    integer, intent(out), optional :: stat

    val = ''
    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (string_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_string

  module subroutine any_get_list(self, val, stat)
    class(any_t), intent(in)       :: self
    type(list_t), intent(out)      :: val
    integer, intent(out), optional :: stat

    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (list_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_list

  module subroutine any_get_tuple(self, val, stat)
    class(any_t), intent(in)       :: self
    type(tuple_t), intent(out)     :: val
    integer, intent(out), optional :: stat

    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (tuple_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_tuple

  module subroutine any_get_dict(self, val, stat)
    class(any_t), intent(in)       :: self
    type(dict_t), intent(out)      :: val
    integer, intent(out), optional :: stat

    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (dict_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_dict

  module subroutine any_get_set(self, val, stat)
    class(any_t), intent(in)       :: self
    type(set_t), intent(out)       :: val
    integer, intent(out), optional :: stat

    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (set_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_set

  module subroutine any_get_deque(self, val, stat)
    class(any_t), intent(in)       :: self
    type(deque_t), intent(out)     :: val
    integer, intent(out), optional :: stat

    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (deque_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_deque

  module subroutine any_get_stack(self, val, stat)
    class(any_t), intent(in)       :: self
    type(stack_t), intent(out)     :: val
    integer, intent(out), optional :: stat

    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (stack_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_stack

  module subroutine any_get_queue(self, val, stat)
    class(any_t), intent(in)       :: self
    type(queue_t), intent(out)     :: val
    integer, intent(out), optional :: stat

    if (present(stat)) stat = CONTAINER_ERR_TYPE
    if (.not. allocated(self%val_)) return
    select type (v => self%val_)
    type is (queue_t)
      val = v
      if (present(stat)) stat = CONTAINER_OK
    end select
  end subroutine any_get_queue

  module subroutine any_get_raw(self, val, stat)
    class(any_t), intent(in)           :: self
    class(*), allocatable, intent(out) :: val
    integer, intent(out), optional     :: stat

    if (allocated(self%val_)) then
      call any_box_raw(val, self%val_)
      if (present(stat)) stat = CONTAINER_OK
    else
      if (present(stat)) stat = CONTAINER_ERR_EMPTY
    end if
  end subroutine any_get_raw

  module function any_ref(self) result(ptr)
    class(any_t), intent(in), target :: self
    class(*), pointer                :: ptr

    if (allocated(self%val_)) then
      ptr => self%val_
    else
      ptr => null()
    end if
  end function any_ref

  !--- Convenience extraction functions ---

  module function any_as_int(self, default) result(val)
    class(any_t), intent(in)          :: self
    integer(i4), intent(in), optional :: default
    integer(i4)                       :: val
    integer                           :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = 0_i4
      end if
    end if
  end function any_as_int

  module function any_as_int64(self, default) result(val)
    class(any_t), intent(in)          :: self
    integer(i8), intent(in), optional :: default
    integer(i8)                       :: val
    integer                           :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = 0_i8
      end if
    end if
  end function any_as_int64

  module function any_as_real(self, default) result(val)
    class(any_t), intent(in)       :: self
    real(r4), intent(in), optional :: default
    real(r4)                       :: val
    integer                        :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = 0.0_r4
      end if
    end if
  end function any_as_real

  module function any_as_real64(self, default) result(val)
    class(any_t), intent(in)       :: self
    real(r8), intent(in), optional :: default
    real(r8)                       :: val
    integer                        :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = 0.0_r8
      end if
    end if
  end function any_as_real64

  module function any_as_complex(self, default) result(val)
    class(any_t), intent(in)          :: self
    complex(r4), intent(in), optional :: default
    complex(r4)                       :: val
    integer                           :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = (0.0_r4, 0.0_r4)
      end if
    end if
  end function any_as_complex

  module function any_as_complex64(self, default) result(val)
    class(any_t), intent(in)          :: self
    complex(r8), intent(in), optional :: default
    complex(r8)                       :: val
    integer                           :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = (0.0_r8, 0.0_r8)
      end if
    end if
  end function any_as_complex64

  module function any_as_logical(self, default) result(val)
    class(any_t), intent(in)      :: self
    logical, intent(in), optional :: default
    logical                       :: val
    integer                       :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = .false.
      end if
    end if
  end function any_as_logical

  module function any_as_string(self, default) result(val)
    class(any_t), intent(in)               :: self
    character(len=*), intent(in), optional :: default
    type(string_t)                         :: val
    integer                                :: st

    call self%get(val, st)
    if (st /= CONTAINER_OK) then
      if (present(default)) then
        val = default
      else
        val = ''
      end if
    end if
  end function any_as_string

  module function any_as_list(self) result(val)
    class(any_t), intent(in) :: self
    type(list_t)             :: val
    integer                  :: st
    call self%get(val, st)
  end function any_as_list

  module function any_as_tuple(self) result(val)
    class(any_t), intent(in) :: self
    type(tuple_t)            :: val
    integer                  :: st
    call self%get(val, st)
  end function any_as_tuple

  module function any_as_dict(self) result(val)
    class(any_t), intent(in) :: self
    type(dict_t)             :: val
    integer                  :: st
    call self%get(val, st)
  end function any_as_dict

  module function any_as_set(self) result(val)
    class(any_t), intent(in) :: self
    type(set_t)              :: val
    integer                  :: st
    call self%get(val, st)
  end function any_as_set

  module function any_as_deque(self) result(val)
    class(any_t), intent(in) :: self
    type(deque_t)            :: val
    integer                  :: st
    call self%get(val, st)
  end function any_as_deque

  module function any_as_stack(self) result(val)
    class(any_t), intent(in) :: self
    type(stack_t)            :: val
    integer                  :: st
    call self%get(val, st)
  end function any_as_stack

  module function any_as_queue(self) result(val)
    class(any_t), intent(in) :: self
    type(queue_t)            :: val
    integer                  :: st
    call self%get(val, st)
  end function any_as_queue

  !--- Hashing ---

  module recursive function any_hash(self, stat) result(h)
    class(any_t), intent(in)       :: self
    integer, intent(out), optional :: stat
    integer(i8)                    :: h
    integer(i8)                    :: iv, b1, b2
    real(r8)                       :: rv, ri
    complex(r8)                    :: cv
    logical                        :: ok
    integer                        :: st

    h = 0_i8
    if (.not. allocated(self%val_)) then
      h = hash_mix_i8(TAG_NONE)
      if (present(stat)) stat = CONTAINER_OK
      return
    end if

    call extract_int64(self, iv, ok)
    if (ok) then
      h = hash_combine_i8(TAG_INT, hash_mix_i8(iv))
      if (present(stat)) stat = CONTAINER_OK
      return
    end if

    call extract_real64(self, rv, ok)
    if (ok) then
      if (rv == 0.0_r8) rv = 0.0_r8
      b1 = transfer(rv, 0_i8)
      h = hash_combine_i8(TAG_REAL, hash_mix_i8(b1))
      if (present(stat)) stat = CONTAINER_OK
      return
    end if

    call extract_complex64(self, cv, ok)
    if (ok) then
      rv = real(cv, r8)
      ri = aimag(cv)
      if (rv == 0.0_r8) rv = 0.0_r8
      if (ri == 0.0_r8) ri = 0.0_r8
      b1 = transfer(rv, 0_i8)
      b2 = transfer(ri, 0_i8)
      h = hash_combine_i8(hash_combine_i8(TAG_COMPLEX, hash_mix_i8(b1)), hash_mix_i8(b2))
      if (present(stat)) stat = CONTAINER_OK
      return
    end if

    select type (v => self%val_)
    type is (logical)
      if (v) then
        h = hash_combine_i8(TAG_LOGICAL, 1_i8)
      else
        h = hash_combine_i8(TAG_LOGICAL, 0_i8)
      end if
      if (present(stat)) stat = CONTAINER_OK
    type is (string_t)
      h = hash_combine_i8(TAG_STRING, hash_bytes_char(v%char()))
      if (present(stat)) stat = CONTAINER_OK
    type is (tuple_t)
      h = v%hash(st)
      if (present(stat)) stat = st
    class is (hashable_t)
      h = hash_combine_i8(TAG_HASHABLE, hash_mix_i8(v%hash()))
      if (present(stat)) stat = CONTAINER_OK
    class default
      h = 0_i8
      if (present(stat)) stat = CONTAINER_ERR_UNHASHABLE
    end select
  end function any_hash

  !--- Formatting (repr / str / DTIO) ---

  module recursive subroutine any_append_repr(self, buf)
    class(any_t), intent(in)      :: self
    type(string_t), intent(inout) :: buf
    real(r8)                      :: rv
    complex(r8)                   :: cv
    logical                       :: ok

    if (.not. allocated(self%val_)) then
      call buf%append('None')
      return
    end if

    call extract_real64(self, rv, ok)
    if (ok) then
      call buf%append(format_real64(rv))
      return
    end if

    call extract_complex64(self, cv, ok)
    if (ok) then
      call buf%append('(')
      call buf%append(format_real64(real(cv, r8)))
      call buf%append(', ')
      call buf%append(format_real64(aimag(cv)))
      call buf%append(')')
      return
    end if

    select type (v => self%val_)
    type is (integer(i1))
      call buf%append(string_t(v))
    type is (integer(i2))
      call buf%append(string_t(v))
    type is (integer(i4))
      call buf%append(string_t(v))
    type is (integer(i8))
      call buf%append(string_t(v))
    type is (logical)
      if (v) then
        call buf%append('True')
      else
        call buf%append('False')
      end if
    type is (string_t)
      call buf%append(quote_repr_string(v%char()))
    type is (list_t)
      call list_append_repr(v, buf)
    type is (tuple_t)
      call tuple_append_repr(v, buf)
    type is (dict_t)
      call dict_append_repr(v, buf)
    type is (set_t)
      call set_append_repr(v, buf)
    type is (deque_t)
      call deque_append_repr(v, buf)
    type is (stack_t)
      call stack_append_repr(v, buf)
    type is (queue_t)
      call queue_append_repr(v, buf)
    class is (hashable_t)
      call buf%append(v%repr())
    class default
      call buf%append('<object>')
    end select
  end subroutine any_append_repr

  module recursive function any_repr(self) result(s)
    class(any_t), intent(in) :: self
    type(string_t)           :: s
    s = ''
    call any_append_repr(self, s)
  end function any_repr

  module recursive function any_str(self) result(s)
    class(any_t), intent(in) :: self
    type(string_t)           :: s

    if (allocated(self%val_)) then
      select type (v => self%val_)
      type is (string_t)
        s = v
        return
      end select
    end if
    s = ''
    call any_append_repr(self, s)
  end function any_str

  module subroutine any_clear(self)
    class(any_t), intent(inout) :: self
    if (allocated(self%val_)) deallocate(self%val_)
  end subroutine any_clear

  module subroutine any_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(any_t), intent(in)        :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    txt = ''
    call any_append_repr(dtv, txt)
    iostat = 0
    if (len(iotype) >= 2) then
      if (iotype(1:2) == 'DT' .and. size(v_list) >= 1) then
        if (v_list(1) > 0) then
          write(fmt_str, '(a,i0,a)') '(a', v_list(1), ')'
          write(unit, fmt_str, iostat=iostat, iomsg=iomsg) txt%char()
          return
        end if
      end if
    end if
    write(unit, '(a)', iostat=iostat, iomsg=iomsg) txt%char()
  end subroutine any_write_formatted

end submodule container_any
