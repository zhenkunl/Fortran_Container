!> Submodule implementing immutable Python-like sequence `tuple_t`.
submodule (container_types) container_tuple
  use string, only: string_t_ifx_ => string_t
  implicit none

  integer(i8), parameter :: TAG_TUPLE = 709_i8

contains

  !--- Constructors ---

  module function tuple_empty() result(res)
    type(tuple_t) :: res
    if (allocated(res%data_)) deallocate(res%data_)
  end function tuple_empty

  module function tuple_get_int(self, idx, default) result(val)
    class(tuple_t), intent(in)        :: self
    integer, intent(in)               :: idx
    integer(i4), intent(in), optional :: default
    integer(i4)                       :: val
    type(any_t)                       :: item
    item = self%at(idx)
    val = item%as_int(default)
  end function tuple_get_int

  module function tuple_get_int64(self, idx, default) result(val)
    class(tuple_t), intent(in)        :: self
    integer, intent(in)               :: idx
    integer(i8), intent(in), optional :: default
    integer(i8)                       :: val
    type(any_t)                       :: item
    item = self%at(idx)
    val = item%as_int64(default)
  end function tuple_get_int64

  module function tuple_get_real(self, idx, default) result(val)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    real(r4), intent(in), optional :: default
    real(r4)                       :: val
    type(any_t)                    :: item
    item = self%at(idx)
    val = item%as_real(default)
  end function tuple_get_real

  module function tuple_get_real64(self, idx, default) result(val)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    real(r8), intent(in), optional :: default
    real(r8)                       :: val
    type(any_t)                    :: item
    item = self%at(idx)
    val = item%as_real64(default)
  end function tuple_get_real64

  module function tuple_get_logical_fn(self, idx, default) result(val)
    class(tuple_t), intent(in)    :: self
    integer, intent(in)           :: idx
    logical, intent(in), optional :: default
    logical                       :: val
    type(any_t)                   :: item
    item = self%at(idx)
    val = item%as_logical(default)
  end function tuple_get_logical_fn

  module function tuple_get_str(self, idx, default) result(val)
    class(tuple_t), intent(in)             :: self
    integer, intent(in)                    :: idx
    character(len=*), intent(in), optional :: default
    type(string_t)                         :: val
    type(any_t)                            :: item
    item = self%at(idx)
    val = item%as_string(default)
  end function tuple_get_str

  module function tuple_from_any_arr(items) result(res)
    type(any_t), intent(in) :: items(:)
    type(tuple_t)           :: res
    integer                 :: n, i

    n = size(items)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = items(i)
    end do
  end function tuple_from_any_arr

  module function tuple_from_list(lst) result(res)
    type(list_t), intent(in) :: lst
    type(tuple_t)            :: res
    res = lst%to_tuple()
  end function tuple_from_list

  module function tuple_from_i4_arr(arr) result(res)
    integer(i4), intent(in) :: arr(:)
    type(tuple_t)           :: res
    integer                 :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
  end function tuple_from_i4_arr

  module function tuple_from_i8_arr(arr) result(res)
    integer(i8), intent(in) :: arr(:)
    type(tuple_t)           :: res
    integer                 :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
  end function tuple_from_i8_arr

  module function tuple_from_r4_arr(arr) result(res)
    real(r4), intent(in) :: arr(:)
    type(tuple_t)        :: res
    integer              :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
  end function tuple_from_r4_arr

  module function tuple_from_r8_arr(arr) result(res)
    real(r8), intent(in) :: arr(:)
    type(tuple_t)        :: res
    integer              :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
  end function tuple_from_r8_arr

  module function tuple_from_str_arr(arr) result(res)
    type(string_t), intent(in) :: arr(:)
    type(tuple_t)              :: res
    integer                    :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
  end function tuple_from_str_arr

  module function tuple_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
    class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
    type(tuple_t)                  :: res
    type(list_t)                   :: tmp

    if (present(a1))  call tmp%append(a1)
    if (present(a2))  call tmp%append(a2)
    if (present(a3))  call tmp%append(a3)
    if (present(a4))  call tmp%append(a4)
    if (present(a5))  call tmp%append(a5)
    if (present(a6))  call tmp%append(a6)
    if (present(a7))  call tmp%append(a7)
    if (present(a8))  call tmp%append(a8)
    if (present(a9))  call tmp%append(a9)
    if (present(a10)) call tmp%append(a10)
    if (present(a11)) call tmp%append(a11)
    if (present(a12)) call tmp%append(a12)
    res = tmp%to_tuple()
  end function tuple_of

  !--- Inspection & Indexing ---

  module pure function tuple_len(self) result(n)
    class(tuple_t), intent(in) :: self
    integer                    :: n
    if (allocated(self%data_)) then
      n = size(self%data_)
    else
      n = 0
    end if
  end function tuple_len

  module pure function tuple_is_empty(self) result(res)
    class(tuple_t), intent(in) :: self
    logical                    :: res
    res = (tuple_len(self) == 0)
  end function tuple_is_empty

  module function tuple_at(self, idx) result(item)
    class(tuple_t), intent(in) :: self
    integer, intent(in)        :: idx
    type(any_t)                :: item
    integer                    :: pos

    pos = normalize_index(idx, self%len())
    if (pos > 0) item = self%data_(pos)
  end function tuple_at

  module function tuple_front(self) result(item)
    class(tuple_t), intent(in) :: self
    type(any_t)                :: item
    if (self%len() > 0) item = self%data_(1)
  end function tuple_front

  module function tuple_back(self) result(item)
    class(tuple_t), intent(in) :: self
    type(any_t)                :: item
    integer                    :: n
    n = self%len()
    if (n > 0) item = self%data_(n)
  end function tuple_back

  module function tuple_ref(self, idx) result(ptr)
    class(tuple_t), intent(in), target :: self
    integer, intent(in)                :: idx
    class(*), pointer                  :: ptr
    integer                            :: pos

    ptr => null()
    pos = normalize_index(idx, self%len())
    if (pos > 0) ptr => self%data_(pos)%ref()
  end function tuple_ref

  module subroutine tuple_get_raw(self, idx, val, stat)
    class(tuple_t), intent(in)         :: self
    integer, intent(in)                :: idx
    class(*), allocatable, intent(out) :: val
    integer, intent(out), optional     :: stat
    integer                            :: pos

    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get_raw(val, stat)
  end subroutine tuple_get_raw

  module subroutine tuple_get_i1(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    integer(i1), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i1
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_i1

  module subroutine tuple_get_i2(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    integer(i2), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i2
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_i2

  module subroutine tuple_get_i4(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    integer(i4), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i4
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_i4

  module subroutine tuple_get_i8(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    integer(i8), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i8
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_i8

  module subroutine tuple_get_r4(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    real(r4), intent(out)          :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0.0_r4
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_r4

  module subroutine tuple_get_r8(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    real(r8), intent(out)          :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0.0_r8
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
  module subroutine tuple_get_r16(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    real(r16), intent(out)         :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0.0_r16
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_r16

  module subroutine tuple_get_c16(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    complex(r16), intent(out)      :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = (0.0_r16, 0.0_r16)
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_c16
#endif

  module subroutine tuple_get_c4(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    complex(r4), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = (0.0_r4, 0.0_r4)
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_c4

  module subroutine tuple_get_c8(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    complex(r8), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = (0.0_r8, 0.0_r8)
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_c8

  module subroutine tuple_get_logical(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    logical, intent(out)           :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = .false.
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_logical

  module subroutine tuple_get_char(self, idx, val, stat)
    class(tuple_t), intent(in)                 :: self
    integer, intent(in)                        :: idx
    character(len=:), allocatable, intent(out) :: val
    integer, intent(out), optional             :: stat
    integer                                    :: pos

    val = ''
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_char

  module subroutine tuple_get_string(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    type(string_t), intent(out)    :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = ''
    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_string

  module subroutine tuple_get_any(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    type(any_t), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    val = self%data_(pos)
    if (present(stat)) stat = CONTAINER_OK
  end subroutine tuple_get_any

  module subroutine tuple_get_list(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    type(list_t), intent(out)      :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_list

  module subroutine tuple_get_tuple(self, idx, val, stat)
    class(tuple_t), intent(in)     :: self
    integer, intent(in)            :: idx
    type(tuple_t), intent(out)     :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%len())
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine tuple_get_tuple

  !--- Search, Slicing, Unpacking & Conversion ---

  module function tuple_contains(self, val) result(found)
    class(tuple_t), intent(in) :: self
    class(*), intent(in)       :: val
    logical                    :: found
    found = (self%index(val) > 0)
  end function tuple_contains

  module function tuple_index(self, val, start, end) result(idx)
    class(tuple_t), intent(in)    :: self
    class(*), intent(in)          :: val
    integer, intent(in), optional :: start, end
    integer                       :: idx
    type(any_t)                   :: target
    integer                       :: n, s, e, i

    idx = 0
    n = self%len()
    if (n <= 0) return

    s = 1
    e = n
    if (present(start)) then
      s = start
      if (s < 0) s = n + 1 + s
      if (s < 1) s = 1
    end if
    if (present(end)) then
      e = end
      if (e < 0) e = n + 1 + e
      if (e > n) e = n
    end if
    if (s > e .or. s > n .or. e < 1) return

    target = any(val)
    do i = s, e
      if (self%data_(i) == target) then
        idx = i
        return
      end if
    end do
  end function tuple_index

  module function tuple_count(self, val) result(cnt)
    class(tuple_t), intent(in) :: self
    class(*), intent(in)       :: val
    integer                    :: cnt
    type(any_t)                :: target
    integer                    :: n, i

    cnt = 0
    n = self%len()
    if (n <= 0) return
    target = any(val)
    do i = 1, n
      if (self%data_(i) == target) cnt = cnt + 1
    end do
  end function tuple_count

  module function tuple_slice(self, start, end, step) result(res)
    class(tuple_t), intent(in)    :: self
    integer, intent(in), optional :: start, end, step
    type(tuple_t)                 :: res
    integer                       :: n, s, e, st, count, i, pos

    n = self%len()
    call compute_slice_bounds(n, start, end, step, s, e, st, count)
    if (count <= 0) return

    allocate(res%data_(count))
    pos = s
    do i = 1, count
      res%data_(i) = self%data_(pos)
      pos = pos + st
    end do
  end function tuple_slice

  module subroutine tuple_unpack(self, a1, a2, a3, a4, a5, a6, a7, a8, stat)
    class(tuple_t), intent(in)         :: self
    type(any_t), intent(out)           :: a1
    type(any_t), intent(out), optional :: a2, a3, a4, a5, a6, a7, a8
    integer, intent(out), optional     :: stat
    integer                            :: expected, k

    expected = 1
    if (present(a2)) expected = expected + 1
    if (present(a3)) expected = expected + 1
    if (present(a4)) expected = expected + 1
    if (present(a5)) expected = expected + 1
    if (present(a6)) expected = expected + 1
    if (present(a7)) expected = expected + 1
    if (present(a8)) expected = expected + 1

    if (self%len() /= expected) then
      if (present(stat)) stat = CONTAINER_ERR_UNPACK
      return
    end if

    k = 1
    a1 = self%data_(k)
    if (present(a2)) then
      k = k + 1
      a2 = self%data_(k)
    end if
    if (present(a3)) then
      k = k + 1
      a3 = self%data_(k)
    end if
    if (present(a4)) then
      k = k + 1
      a4 = self%data_(k)
    end if
    if (present(a5)) then
      k = k + 1
      a5 = self%data_(k)
    end if
    if (present(a6)) then
      k = k + 1
      a6 = self%data_(k)
    end if
    if (present(a7)) then
      k = k + 1
      a7 = self%data_(k)
    end if
    if (present(a8)) then
      k = k + 1
      a8 = self%data_(k)
    end if

    if (present(stat)) stat = CONTAINER_OK
  end subroutine tuple_unpack

  module function tuple_to_list(self) result(res)
    class(tuple_t), intent(in) :: self
    type(list_t)               :: res
    integer                    :: n, i

    n = self%len()
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = self%data_(i)
    end do
    res%size_ = n
  end function tuple_to_list

  module recursive function tuple_is_hashable(self) result(res)
    class(tuple_t), intent(in) :: self
    logical                    :: res
    integer                    :: n, i

    n = self%len()
    do i = 1, n
      if (.not. self%data_(i)%is_hashable()) then
        res = .false.
        return
      end if
    end do
    res = .true.
  end function tuple_is_hashable

  module recursive function tuple_hash(self, stat) result(h)
    class(tuple_t), intent(in)     :: self
    integer, intent(out), optional :: stat
    integer(i8)                    :: h
    integer(i8)                    :: eh
    integer                        :: n, i, st

    n = self%len()
    h = hash_combine_i8(TAG_TUPLE, int(n, i8))
    do i = 1, n
      eh = self%data_(i)%hash(st)
      if (st /= CONTAINER_OK) then
        h = 0_i8
        if (present(stat)) stat = st
        return
      end if
      h = hash_combine_i8(h, eh)
    end do
    if (present(stat)) stat = CONTAINER_OK
  end function tuple_hash

  recursive subroutine tuple_repr_impl(self, s)
    class(tuple_t), intent(in)  :: self
    type(string_t), intent(out) :: s
    integer                     :: n, i
    type(string_t)              :: elem_s

    n = self%len()
    if (n == 0) then
      s = '()'
      return
    else if (n == 1) then
      call any_repr_sub(self%data_(1), elem_s)
      s = '(' // elem_s // ',)'
      return
    end if

    s = '('
    do i = 1, n
      if (i > 1) call s%append(', ')
      call any_repr_sub(self%data_(i), elem_s)
      call s%append(elem_s)
    end do
    call s%append(')')
  end subroutine tuple_repr_impl

  module recursive subroutine tuple_repr_sub(self, s)
    class(tuple_t), intent(in)  :: self
    type(string_t), intent(out) :: s
    call tuple_repr_impl(self, s)
  end subroutine tuple_repr_sub

  module recursive function tuple_repr(self) result(s)
    class(tuple_t), intent(in) :: self
    type(string_t)             :: s
    call tuple_repr_impl(self, s)
  end function tuple_repr

  !--- Operators ---

  recursive subroutine tuple_assign_impl(lhs, rhs)
    class(tuple_t), intent(inout) :: lhs
    class(tuple_t), intent(in)    :: rhs
    integer                       :: n, i

    n = rhs%len()
    if (n <= 0) then
      if (allocated(lhs%data_)) deallocate(lhs%data_)
    else if (.not. allocated(lhs%data_)) then
      allocate(lhs%data_(n))
      do i = 1, n
        lhs%data_(i) = rhs%data_(i)
      end do
    else
      block
        type(any_t), allocatable :: tmp(:)
        allocate(tmp(n))
        do i = 1, n
          tmp(i) = rhs%data_(i)
        end do
        call move_alloc(tmp, lhs%data_)
      end block
    end if
  end subroutine tuple_assign_impl

  module recursive subroutine tuple_assign_tuple(lhs, rhs)
    class(tuple_t), intent(inout) :: lhs
    class(tuple_t), intent(in)    :: rhs
    call tuple_assign_impl(lhs, rhs)
  end subroutine tuple_assign_tuple

  module function tuple_concat(lhs, rhs) result(res)
    class(tuple_t), intent(in) :: lhs, rhs
    type(tuple_t)              :: res
    integer                    :: n1, n2, i

    n1 = lhs%len()
    n2 = rhs%len()
    if (n1 + n2 <= 0) return
    allocate(res%data_(n1 + n2))
    do i = 1, n1
      res%data_(i) = lhs%data_(i)
    end do
    do i = 1, n2
      res%data_(n1 + i) = rhs%data_(i)
    end do
  end function tuple_concat

  module function tuple_mul_int(lhs, n) result(res)
    class(tuple_t), intent(in) :: lhs
    integer, intent(in)        :: n
    type(tuple_t)              :: res
    integer                    :: len_l, k, i, idx

    len_l = lhs%len()
    if (n <= 0 .or. len_l <= 0) return
    allocate(res%data_(len_l * n))
    idx = 0
    do k = 1, n
      do i = 1, len_l
        idx = idx + 1
        res%data_(idx) = lhs%data_(i)
      end do
    end do
  end function tuple_mul_int

  module function int_mul_tuple(n, rhs) result(res)
    integer, intent(in)        :: n
    class(tuple_t), intent(in) :: rhs
    type(tuple_t)              :: res
    res = tuple_mul_int(rhs, n)
  end function int_mul_tuple

  module recursive subroutine tuple_compare(lhs, rhs, cmp, stat)
    class(tuple_t), intent(in) :: lhs, rhs
    integer, intent(out)       :: cmp, stat
    integer                    :: n1, n2, nmin, i

    cmp = 0
    stat = CONTAINER_OK
    n1 = lhs%len()
    n2 = rhs%len()
    nmin = min(n1, n2)

    do i = 1, nmin
      call any_compare(lhs%data_(i), rhs%data_(i), cmp, stat)
      if (stat /= CONTAINER_OK) return
      if (cmp /= 0) return
    end do

    if (n1 < n2) then
      cmp = -1
    else if (n1 > n2) then
      cmp = 1
    else
      cmp = 0
    end if
  end subroutine tuple_compare

  module recursive function tuple_eq(lhs, rhs) result(eq)
    class(tuple_t), intent(in) :: lhs, rhs
    logical                    :: eq
    integer                    :: n1, n2, i

    n1 = lhs%len()
    n2 = rhs%len()
    if (n1 /= n2) then
      eq = .false.
      return
    end if
    do i = 1, n1
      if (.not. (lhs%data_(i) == rhs%data_(i))) then
        eq = .false.
        return
      end if
    end do
    eq = .true.
  end function tuple_eq

  module recursive function tuple_ne(lhs, rhs) result(ne)
    class(tuple_t), intent(in) :: lhs, rhs
    logical                    :: ne
    ne = .not. tuple_eq(lhs, rhs)
  end function tuple_ne

  module recursive function tuple_lt(lhs, rhs) result(lt)
    class(tuple_t), intent(in) :: lhs, rhs
    logical                    :: lt
    integer                    :: cmp, st
    call tuple_compare(lhs, rhs, cmp, st)
    lt = (st == CONTAINER_OK .and. cmp < 0)
  end function tuple_lt

  module recursive function tuple_le(lhs, rhs) result(le)
    class(tuple_t), intent(in) :: lhs, rhs
    logical                    :: le
    integer                    :: cmp, st
    call tuple_compare(lhs, rhs, cmp, st)
    le = (st == CONTAINER_OK .and. cmp <= 0)
  end function tuple_le

  module recursive function tuple_gt(lhs, rhs) result(gt)
    class(tuple_t), intent(in) :: lhs, rhs
    logical                    :: gt
    integer                    :: cmp, st
    call tuple_compare(lhs, rhs, cmp, st)
    gt = (st == CONTAINER_OK .and. cmp > 0)
  end function tuple_gt

  module recursive function tuple_ge(lhs, rhs) result(ge)
    class(tuple_t), intent(in) :: lhs, rhs
    logical                    :: ge
    integer                    :: cmp, st
    call tuple_compare(lhs, rhs, cmp, st)
    ge = (st == CONTAINER_OK .and. cmp >= 0)
  end function tuple_ge

  !--- DTIO ---

  module subroutine tuple_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(tuple_t), intent(in)      :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    call tuple_repr_sub(dtv, txt)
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
  end subroutine tuple_write_formatted

end submodule container_tuple
