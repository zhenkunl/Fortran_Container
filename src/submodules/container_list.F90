!> Submodule implementing mutable Python-like dynamic sequence `list_t`.
submodule (container_types) container_list
  use string, only: string_t_ifx_ => string_t
  implicit none

contains

  subroutine ensure_capacity(self, required)
    class(list_t), intent(inout) :: self
    integer, intent(in)          :: required
    type(any_t), allocatable     :: tmp(:)
    integer                      :: cur_cap, new_cap, i

    cur_cap = 0
    if (allocated(self%data_)) cur_cap = size(self%data_)
    if (required <= cur_cap) return

    new_cap = next_capacity(cur_cap, required)
    allocate(tmp(new_cap))
    do i = 1, self%size_
      tmp(i) = self%data_(i)
    end do
    call move_alloc(tmp, self%data_)
  end subroutine ensure_capacity

  !--- Constructors ---

  module function list_empty() result(res)
    type(list_t) :: res
    res%size_ = 0
  end function list_empty

  module function list_get_int(self, idx, default) result(val)
    class(list_t), intent(in)         :: self
    integer, intent(in)               :: idx
    integer(i4), intent(in), optional :: default
    integer(i4)                       :: val
    type(any_t)                       :: item
    item = self%at(idx)
    val = item%as_int(default)
  end function list_get_int

  module function list_get_int64(self, idx, default) result(val)
    class(list_t), intent(in)         :: self
    integer, intent(in)               :: idx
    integer(i8), intent(in), optional :: default
    integer(i8)                       :: val
    type(any_t)                       :: item
    item = self%at(idx)
    val = item%as_int64(default)
  end function list_get_int64

  module function list_get_real(self, idx, default) result(val)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    real(r4), intent(in), optional :: default
    real(r4)                       :: val
    type(any_t)                    :: item
    item = self%at(idx)
    val = item%as_real(default)
  end function list_get_real

  module function list_get_real64(self, idx, default) result(val)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    real(r8), intent(in), optional :: default
    real(r8)                       :: val
    type(any_t)                    :: item
    item = self%at(idx)
    val = item%as_real64(default)
  end function list_get_real64

  module function list_get_logical_fn(self, idx, default) result(val)
    class(list_t), intent(in)     :: self
    integer, intent(in)           :: idx
    logical, intent(in), optional :: default
    logical                       :: val
    type(any_t)                   :: item
    item = self%at(idx)
    val = item%as_logical(default)
  end function list_get_logical_fn

  module function list_get_str(self, idx, default) result(val)
    class(list_t), intent(in)              :: self
    integer, intent(in)                    :: idx
    character(len=*), intent(in), optional :: default
    type(string_t)                         :: val
    type(any_t)                            :: item
    item = self%at(idx)
    val = item%as_string(default)
  end function list_get_str

  module function list_from_any_arr(items) result(res)
    type(any_t), intent(in) :: items(:)
    type(list_t)            :: res
    integer                 :: n, i

    n = size(items)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = items(i)
    end do
    res%size_ = n
  end function list_from_any_arr

  module function list_from_tuple(tup) result(res)
    type(tuple_t), intent(in) :: tup
    type(list_t)              :: res
    integer                   :: n, i

    n = tup%len()
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = tup%data_(i)
    end do
    res%size_ = n
  end function list_from_tuple

  module function list_from_i4_arr(arr) result(res)
    integer(i4), intent(in) :: arr(:)
    type(list_t)            :: res
    integer                 :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
    res%size_ = n
  end function list_from_i4_arr

  module function list_from_i8_arr(arr) result(res)
    integer(i8), intent(in) :: arr(:)
    type(list_t)            :: res
    integer                 :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
    res%size_ = n
  end function list_from_i8_arr

  module function list_from_r4_arr(arr) result(res)
    real(r4), intent(in) :: arr(:)
    type(list_t)         :: res
    integer              :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
    res%size_ = n
  end function list_from_r4_arr

  module function list_from_r8_arr(arr) result(res)
    real(r8), intent(in) :: arr(:)
    type(list_t)         :: res
    integer              :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
    res%size_ = n
  end function list_from_r8_arr

  module function list_from_str_arr(arr) result(res)
    type(string_t), intent(in) :: arr(:)
    type(list_t)               :: res
    integer                    :: n, i

    n = size(arr)
    if (n <= 0) return
    allocate(res%data_(n))
    do i = 1, n
      res%data_(i) = arr(i)
    end do
    res%size_ = n
  end function list_from_str_arr

  module function list_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
    class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
    type(list_t)                   :: res

    if (present(a1))  call res%append(a1)
    if (present(a2))  call res%append(a2)
    if (present(a3))  call res%append(a3)
    if (present(a4))  call res%append(a4)
    if (present(a5))  call res%append(a5)
    if (present(a6))  call res%append(a6)
    if (present(a7))  call res%append(a7)
    if (present(a8))  call res%append(a8)
    if (present(a9))  call res%append(a9)
    if (present(a10)) call res%append(a10)
    if (present(a11)) call res%append(a11)
    if (present(a12)) call res%append(a12)
  end function list_of

  !--- Inspection & Indexing ---

  module pure function list_len(self) result(n)
    class(list_t), intent(in) :: self
    integer                   :: n
    n = self%size_
  end function list_len

  module pure function list_capacity(self) result(cap)
    class(list_t), intent(in) :: self
    integer                   :: cap
    if (allocated(self%data_)) then
      cap = size(self%data_)
    else
      cap = 0
    end if
  end function list_capacity

  module pure function list_is_empty(self) result(res)
    class(list_t), intent(in) :: self
    logical                   :: res
    res = (self%size_ == 0)
  end function list_is_empty

  module function list_at(self, idx) result(item)
    class(list_t), intent(in) :: self
    integer, intent(in)       :: idx
    type(any_t)               :: item
    integer                   :: pos

    pos = normalize_index(idx, self%size_)
    if (pos > 0) item = self%data_(pos)
  end function list_at

  module function list_front(self) result(item)
    class(list_t), intent(in) :: self
    type(any_t)               :: item
    if (self%size_ > 0) item = self%data_(1)
  end function list_front

  module function list_back(self) result(item)
    class(list_t), intent(in) :: self
    type(any_t)               :: item
    if (self%size_ > 0) item = self%data_(self%size_)
  end function list_back

  module function list_ref(self, idx) result(ptr)
    class(list_t), intent(in), target :: self
    integer, intent(in)               :: idx
    class(*), pointer                 :: ptr
    integer                           :: pos

    ptr => null()
    pos = normalize_index(idx, self%size_)
    if (pos > 0) ptr => self%data_(pos)%ref()
  end function list_ref

  module subroutine list_get_raw(self, idx, val, stat)
    class(list_t), intent(in)          :: self
    integer, intent(in)                :: idx
    class(*), allocatable, intent(out) :: val
    integer, intent(out), optional     :: stat
    integer                            :: pos

    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get_raw(val, stat)
  end subroutine list_get_raw

  module subroutine list_get_i1(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    integer(i1), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i1
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_i1

  module subroutine list_get_i2(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    integer(i2), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i2
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_i2

  module subroutine list_get_i4(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    integer(i4), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i4
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_i4

  module subroutine list_get_i8(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    integer(i8), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0_i8
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_i8

  module subroutine list_get_r4(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    real(r4), intent(out)          :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0.0_r4
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_r4

  module subroutine list_get_r8(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    real(r8), intent(out)          :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0.0_r8
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
  module subroutine list_get_r16(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    real(r16), intent(out)         :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = 0.0_r16
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_r16

  module subroutine list_get_c16(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    complex(r16), intent(out)      :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = (0.0_r16, 0.0_r16)
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_c16
#endif

  module subroutine list_get_c4(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    complex(r4), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = (0.0_r4, 0.0_r4)
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_c4

  module subroutine list_get_c8(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    complex(r8), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = (0.0_r8, 0.0_r8)
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_c8

  module subroutine list_get_logical(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    logical, intent(out)           :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = .false.
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_logical

  module subroutine list_get_char(self, idx, val, stat)
    class(list_t), intent(in)                  :: self
    integer, intent(in)                        :: idx
    character(len=:), allocatable, intent(out) :: val
    integer, intent(out), optional             :: stat
    integer                                    :: pos

    val = ''
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_char

  module subroutine list_get_string(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    type(string_t), intent(out)    :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    val = ''
    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_string

  module subroutine list_get_any(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    type(any_t), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    val = self%data_(pos)
    if (present(stat)) stat = CONTAINER_OK
  end subroutine list_get_any

  module subroutine list_get_list(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    type(list_t), intent(out)      :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_list

  module subroutine list_get_tuple(self, idx, val, stat)
    class(list_t), intent(in)      :: self
    integer, intent(in)            :: idx
    type(tuple_t), intent(out)     :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    call self%data_(pos)%get(val, stat)
  end subroutine list_get_tuple

  !--- Search & Queries ---

  module function list_contains(self, val) result(found)
    class(list_t), intent(in) :: self
    class(*), intent(in)      :: val
    logical                   :: found
    found = (self%index(val) > 0)
  end function list_contains

  module function list_index(self, val, start, end) result(idx)
    class(list_t), intent(in)     :: self
    class(*), intent(in)          :: val
    integer, intent(in), optional :: start, end
    integer                       :: idx
    type(any_t)                   :: target
    integer                       :: s, e, i

    idx = 0
    if (self%size_ <= 0) return

    s = 1
    e = self%size_
    if (present(start)) then
      s = start
      if (s < 0) s = self%size_ + 1 + s
      if (s < 1) s = 1
    end if
    if (present(end)) then
      e = end
      if (e < 0) e = self%size_ + 1 + e
      if (e > self%size_) e = self%size_
    end if
    if (s > e .or. s > self%size_ .or. e < 1) return

    target = any(val)
    do i = s, e
      if (self%data_(i) == target) then
        idx = i
        return
      end if
    end do
  end function list_index

  module function list_count(self, val) result(cnt)
    class(list_t), intent(in) :: self
    class(*), intent(in)      :: val
    integer                   :: cnt
    type(any_t)               :: target
    integer                   :: i

    cnt = 0
    if (self%size_ <= 0) return
    target = any(val)
    do i = 1, self%size_
      if (self%data_(i) == target) cnt = cnt + 1
    end do
  end function list_count

  !--- Mutators ---

  module subroutine list_append(self, val)
    class(list_t), intent(inout) :: self
    class(*), intent(in)         :: val

    call ensure_capacity(self, self%size_ + 1)
    self%size_ = self%size_ + 1
    self%data_(self%size_) = any(val)
  end subroutine list_append

  module subroutine list_extend_list(self, other)
    class(list_t), intent(inout) :: self
    type(list_t), intent(in)     :: other
    integer                      :: n_other, i

    n_other = other%size_
    if (n_other <= 0) return
    call ensure_capacity(self, self%size_ + n_other)
    do i = 1, n_other
      self%data_(self%size_ + i) = other%data_(i)
    end do
    self%size_ = self%size_ + n_other
  end subroutine list_extend_list

  module subroutine list_extend_tuple(self, other)
    class(list_t), intent(inout) :: self
    type(tuple_t), intent(in)    :: other
    integer                      :: n_other, i

    n_other = other%len()
    if (n_other <= 0) return
    call ensure_capacity(self, self%size_ + n_other)
    do i = 1, n_other
      self%data_(self%size_ + i) = other%data_(i)
    end do
    self%size_ = self%size_ + n_other
  end subroutine list_extend_tuple

  module subroutine list_extend_any_arr(self, items)
    class(list_t), intent(inout) :: self
    type(any_t), intent(in)      :: items(:)
    integer                      :: n_items, i

    n_items = size(items)
    if (n_items <= 0) return
    call ensure_capacity(self, self%size_ + n_items)
    do i = 1, n_items
      self%data_(self%size_ + i) = items(i)
    end do
    self%size_ = self%size_ + n_items
  end subroutine list_extend_any_arr

  module subroutine list_insert(self, idx, val)
    class(list_t), intent(inout) :: self
    integer, intent(in)          :: idx
    class(*), intent(in)         :: val
    integer                      :: pos, i

    if (idx < 0) then
      pos = self%size_ + 1 + idx
    else
      pos = idx
    end if
    if (pos < 1) pos = 1
    if (pos > self%size_ + 1) pos = self%size_ + 1

    call ensure_capacity(self, self%size_ + 1)
    do i = self%size_, pos, -1
      self%data_(i + 1) = self%data_(i)
    end do
    self%data_(pos) = any(val)
    self%size_ = self%size_ + 1
  end subroutine list_insert

  module subroutine list_set(self, idx, val, stat)
    class(list_t), intent(inout)   :: self
    integer, intent(in)            :: idx
    class(*), intent(in)           :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    self%data_(pos) = any(val)
    if (present(stat)) stat = CONTAINER_OK
  end subroutine list_set

  module subroutine list_pop(self, idx, val, stat)
    class(list_t), intent(inout)       :: self
    integer, intent(in), optional      :: idx
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    integer                            :: target_idx, pos, i

    if (self%size_ == 0) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_EMPTY
      return
    end if

    if (present(idx)) then
      target_idx = idx
    else
      target_idx = self%size_
    end if

    pos = normalize_index(target_idx, self%size_)
    if (pos == 0) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if

    if (present(val)) val = self%data_(pos)
    do i = pos, self%size_ - 1
      self%data_(i) = self%data_(i + 1)
    end do
    call self%data_(self%size_)%clear()
    self%size_ = self%size_ - 1
    if (present(stat)) stat = CONTAINER_OK
  end subroutine list_pop

  module subroutine list_remove(self, val, stat)
    class(list_t), intent(inout)   :: self
    class(*), intent(in)           :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = self%index(val)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if
    call self%erase(pos, stat=stat)
  end subroutine list_remove

  module subroutine list_erase(self, start, end, stat)
    class(list_t), intent(inout)   :: self
    integer, intent(in)            :: start
    integer, intent(in), optional  :: end
    integer, intent(out), optional :: stat
    integer                        :: s, e, count, i

    s = normalize_index(start, self%size_)
    if (present(end)) then
      e = normalize_index(end, self%size_)
    else
      e = s
    end if

    if (s == 0 .or. e == 0 .or. s > e) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if

    count = e - s + 1
    do i = e + 1, self%size_
      self%data_(i - count) = self%data_(i)
    end do
    do i = self%size_ - count + 1, self%size_
      call self%data_(i)%clear()
    end do
    self%size_ = self%size_ - count
    if (present(stat)) stat = CONTAINER_OK
  end subroutine list_erase

  module subroutine list_clear(self)
    class(list_t), intent(inout) :: self
    integer                      :: i

    if (allocated(self%data_)) then
      do i = 1, self%size_
        call self%data_(i)%clear()
      end do
    end if
    self%size_ = 0
  end subroutine list_clear

  module subroutine list_reverse(self)
    class(list_t), intent(inout) :: self
    type(any_t)                  :: tmp
    integer                      :: i, j

    i = 1
    j = self%size_
    do while (i < j)
      tmp = self%data_(i)
      self%data_(i) = self%data_(j)
      self%data_(j) = tmp
      i = i + 1
      j = j - 1
    end do
  end subroutine list_reverse

  module subroutine list_sort(self, reverse, stat)
    class(list_t), intent(inout)   :: self
    logical, intent(in), optional  :: reverse
    integer, intent(out), optional :: stat
    type(any_t), allocatable       :: src(:), dst(:)
    logical                        :: rev, take_left
    integer                        :: n, width, left, mid, right, i, j, k, cmp, st

    if (present(stat)) stat = CONTAINER_OK
    n = self%size_
    if (n <= 1) return

    rev = .false.
    if (present(reverse)) rev = reverse

    allocate(src(n), dst(n))
    do i = 1, n
      src(i) = self%data_(i)
    end do

    width = 1
    do while (width < n)
      left = 1
      do while (left <= n)
        mid = min(left + width - 1, n)
        right = min(left + 2 * width - 1, n)
        i = left
        j = mid + 1
        k = left
        do while (i <= mid .and. j <= right)
          call any_compare(src(i), src(j), cmp, st)
          if (st /= CONTAINER_OK) then
            if (present(stat)) stat = st
            return
          end if
          if (rev) then
            take_left = (cmp >= 0)
          else
            take_left = (cmp <= 0)
          end if
          if (take_left) then
            dst(k) = src(i)
            i = i + 1
          else
            dst(k) = src(j)
            j = j + 1
          end if
          k = k + 1
        end do
        do while (i <= mid)
          dst(k) = src(i)
          i = i + 1
          k = k + 1
        end do
        do while (j <= right)
          dst(k) = src(j)
          j = j + 1
          k = k + 1
        end do
        left = left + 2 * width
      end do
      do i = 1, n
        src(i) = dst(i)
      end do
      width = width * 2
    end do

    do i = 1, n
      self%data_(i) = src(i)
    end do
  end subroutine list_sort

  module subroutine list_reserve(self, cap)
    class(list_t), intent(inout) :: self
    integer, intent(in)          :: cap
    if (cap > 0) call ensure_capacity(self, cap)
  end subroutine list_reserve

  module subroutine list_shrink_to_fit(self)
    class(list_t), intent(inout) :: self
    type(any_t), allocatable     :: tmp(:)
    integer                      :: i

    if (self%size_ == 0) then
      if (allocated(self%data_)) deallocate(self%data_)
      return
    end if
    if (.not. allocated(self%data_)) return
    if (size(self%data_) == self%size_) return

    allocate(tmp(self%size_))
    do i = 1, self%size_
      tmp(i) = self%data_(i)
    end do
    call move_alloc(tmp, self%data_)
  end subroutine list_shrink_to_fit

  !--- Copy, Slice, Conversion & Formatting ---

  module function list_copy(self) result(res)
    class(list_t), intent(in) :: self
    type(list_t)              :: res
    integer                   :: i

    if (self%size_ <= 0) return
    allocate(res%data_(self%size_))
    do i = 1, self%size_
      res%data_(i) = self%data_(i)
    end do
    res%size_ = self%size_
  end function list_copy

  module function list_slice(self, start, end, step) result(res)
    class(list_t), intent(in)     :: self
    integer, intent(in), optional :: start, end, step
    type(list_t)                  :: res
    integer                       :: s, e, st, count, i, pos

    call compute_slice_bounds(self%size_, start, end, step, s, e, st, count)
    if (count <= 0) return

    allocate(res%data_(count))
    pos = s
    do i = 1, count
      res%data_(i) = self%data_(pos)
      pos = pos + st
    end do
    res%size_ = count
  end function list_slice

  module function list_to_tuple(self) result(res)
    class(list_t), intent(in) :: self
    type(tuple_t)             :: res
    integer                   :: i

    if (self%size_ <= 0) return
    allocate(res%data_(self%size_))
    do i = 1, self%size_
      res%data_(i) = self%data_(i)
    end do
  end function list_to_tuple

  recursive subroutine list_repr_impl(self, s)
    class(list_t), intent(in)   :: self
    type(string_t), intent(out) :: s
    integer                     :: i
    type(string_t)              :: elem_s

    if (self%size_ <= 0) then
      s = '[]'
      return
    end if

    s = '['
    do i = 1, self%size_
      if (i > 1) call s%append(', ')
      call any_repr_sub(self%data_(i), elem_s)
      call s%append(elem_s)
    end do
    call s%append(']')
  end subroutine list_repr_impl

  module recursive subroutine list_repr_sub(self, s)
    class(list_t), intent(in)   :: self
    type(string_t), intent(out) :: s
    call list_repr_impl(self, s)
  end subroutine list_repr_sub

  module recursive function list_repr(self) result(s)
    class(list_t), intent(in) :: self
    type(string_t)            :: s
    call list_repr_impl(self, s)
  end function list_repr

  !--- Operators ---

  recursive subroutine list_assign_impl(lhs, rhs)
    class(list_t), intent(inout) :: lhs
    class(list_t), intent(in)    :: rhs
    integer                      :: n, i

    n = rhs%size_
    if (n <= 0) then
      if (allocated(lhs%data_)) deallocate(lhs%data_)
      lhs%size_ = 0
    else if (.not. allocated(lhs%data_)) then
      allocate(lhs%data_(n))
      do i = 1, n
        lhs%data_(i) = rhs%data_(i)
      end do
      lhs%size_ = n
    else
      block
        type(any_t), allocatable :: tmp(:)
        allocate(tmp(n))
        do i = 1, n
          tmp(i) = rhs%data_(i)
        end do
        call move_alloc(tmp, lhs%data_)
        lhs%size_ = n
      end block
    end if
  end subroutine list_assign_impl

  module recursive subroutine list_assign_list(lhs, rhs)
    class(list_t), intent(inout) :: lhs
    class(list_t), intent(in)    :: rhs
    call list_assign_impl(lhs, rhs)
  end subroutine list_assign_list

  module function list_concat(lhs, rhs) result(res)
    class(list_t), intent(in) :: lhs, rhs
    type(list_t)              :: res
    integer                   :: n1, n2, i

    n1 = lhs%size_
    n2 = rhs%size_
    if (n1 + n2 <= 0) return
    allocate(res%data_(n1 + n2))
    do i = 1, n1
      res%data_(i) = lhs%data_(i)
    end do
    do i = 1, n2
      res%data_(n1 + i) = rhs%data_(i)
    end do
    res%size_ = n1 + n2
  end function list_concat

  module function list_mul_int(lhs, n) result(res)
    class(list_t), intent(in) :: lhs
    integer, intent(in)       :: n
    type(list_t)              :: res
    integer                   :: k, i, idx

    if (n <= 0 .or. lhs%size_ <= 0) return
    allocate(res%data_(lhs%size_ * n))
    idx = 0
    do k = 1, n
      do i = 1, lhs%size_
        idx = idx + 1
        res%data_(idx) = lhs%data_(i)
      end do
    end do
    res%size_ = idx
  end function list_mul_int

  module function int_mul_list(n, rhs) result(res)
    integer, intent(in)       :: n
    class(list_t), intent(in) :: rhs
    type(list_t)              :: res
    res = list_mul_int(rhs, n)
  end function int_mul_list

  module recursive subroutine list_compare(lhs, rhs, cmp, stat)
    class(list_t), intent(in) :: lhs, rhs
    integer, intent(out)      :: cmp, stat
    integer                   :: i, nmin

    cmp = 0
    stat = CONTAINER_OK
    nmin = min(lhs%size_, rhs%size_)

    do i = 1, nmin
      call any_compare(lhs%data_(i), rhs%data_(i), cmp, stat)
      if (stat /= CONTAINER_OK) return
      if (cmp /= 0) return
    end do

    if (lhs%size_ < rhs%size_) then
      cmp = -1
    else if (lhs%size_ > rhs%size_) then
      cmp = 1
    else
      cmp = 0
    end if
  end subroutine list_compare

  module recursive function list_eq(lhs, rhs) result(eq)
    class(list_t), intent(in) :: lhs, rhs
    logical                   :: eq
    integer                   :: i

    if (lhs%size_ /= rhs%size_) then
      eq = .false.
      return
    end if
    do i = 1, lhs%size_
      if (.not. (lhs%data_(i) == rhs%data_(i))) then
        eq = .false.
        return
      end if
    end do
    eq = .true.
  end function list_eq

  module recursive function list_ne(lhs, rhs) result(ne)
    class(list_t), intent(in) :: lhs, rhs
    logical                   :: ne
    ne = .not. list_eq(lhs, rhs)
  end function list_ne

  module recursive function list_lt(lhs, rhs) result(lt)
    class(list_t), intent(in) :: lhs, rhs
    logical                   :: lt
    integer                   :: cmp, st
    call list_compare(lhs, rhs, cmp, st)
    lt = (st == CONTAINER_OK .and. cmp < 0)
  end function list_lt

  module recursive function list_le(lhs, rhs) result(le)
    class(list_t), intent(in) :: lhs, rhs
    logical                   :: le
    integer                   :: cmp, st
    call list_compare(lhs, rhs, cmp, st)
    le = (st == CONTAINER_OK .and. cmp <= 0)
  end function list_le

  module recursive function list_gt(lhs, rhs) result(gt)
    class(list_t), intent(in) :: lhs, rhs
    logical                   :: gt
    integer                   :: cmp, st
    call list_compare(lhs, rhs, cmp, st)
    gt = (st == CONTAINER_OK .and. cmp > 0)
  end function list_gt

  module recursive function list_ge(lhs, rhs) result(ge)
    class(list_t), intent(in) :: lhs, rhs
    logical                   :: ge
    integer                   :: cmp, st
    call list_compare(lhs, rhs, cmp, st)
    ge = (st == CONTAINER_OK .and. cmp >= 0)
  end function list_ge

  !--- DTIO ---

  module subroutine list_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(list_t), intent(in)       :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    call list_repr_sub(dtv, txt)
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
  end subroutine list_write_formatted

end submodule container_list
