!> Submodule implementing O(1) circular ring-buffer `deque_t` (with optional
!> Python-like `maxlen`), plus `stack_t` (LIFO) and `queue_t` (FIFO).
submodule (container_types) container_deque
  implicit none

contains

  pure function deque_slot(self, logical_idx) result(slot)
    class(deque_t), intent(in) :: self
    integer, intent(in)        :: logical_idx
    integer                    :: slot, cap

    cap = size(self%data_)
    slot = mod(self%head_ - 1 + logical_idx - 1, cap) + 1
  end function deque_slot

  subroutine deque_ensure_capacity(self, required)
    class(deque_t), intent(inout) :: self
    integer, intent(in)           :: required
    type(any_t), allocatable      :: tmp(:)
    integer                       :: cur_cap, new_cap, i

    cur_cap = 0
    if (allocated(self%data_)) cur_cap = size(self%data_)
    if (required <= cur_cap) return

    new_cap = next_capacity(cur_cap, required)
    if (self%maxlen_ > 0) new_cap = min(new_cap, self%maxlen_)
    if (new_cap < required) new_cap = required

    allocate(tmp(new_cap))
    do i = 1, self%size_
      tmp(i) = self%data_(deque_slot(self, i))
    end do
    call move_alloc(tmp, self%data_)
    self%head_ = 1
  end subroutine deque_ensure_capacity

  !===========================================================================
  ! deque_t
  !===========================================================================

  module function deque_empty() result(res)
    type(deque_t) :: res
    res%head_   = 1
    res%size_   = 0
    res%maxlen_ = -1
  end function deque_empty

  module function deque_get_int(self, idx, default) result(val)
    class(deque_t), intent(in)        :: self
    integer, intent(in)               :: idx
    integer(i4), intent(in), optional :: default
    integer(i4)                       :: val
    type(any_t)                       :: item
    item = self%at(idx)
    val = item%as_int(default)
  end function deque_get_int

  module function deque_get_int64(self, idx, default) result(val)
    class(deque_t), intent(in)        :: self
    integer, intent(in)               :: idx
    integer(i8), intent(in), optional :: default
    integer(i8)                       :: val
    type(any_t)                       :: item
    item = self%at(idx)
    val = item%as_int64(default)
  end function deque_get_int64

  module function deque_get_real64(self, idx, default) result(val)
    class(deque_t), intent(in)     :: self
    integer, intent(in)            :: idx
    real(r8), intent(in), optional :: default
    real(r8)                       :: val
    type(any_t)                    :: item
    item = self%at(idx)
    val = item%as_real64(default)
  end function deque_get_real64

  module function deque_get_str(self, idx, default) result(val)
    class(deque_t), intent(in)             :: self
    integer, intent(in)                    :: idx
    character(len=*), intent(in), optional :: default
    type(string_t)                         :: val
    type(any_t)                            :: item
    item = self%at(idx)
    val = item%as_string(default)
  end function deque_get_str

  module function deque_from_any_arr(items, maxlen) result(res)
    type(any_t), intent(in)       :: items(:)
    integer, intent(in), optional :: maxlen
    type(deque_t)                 :: res
    integer                       :: i, st

    if (present(maxlen)) call res%init(maxlen=maxlen, stat=st)
    do i = 1, size(items)
      call res%append(items(i))
    end do
  end function deque_from_any_arr

  module function deque_from_list(lst, maxlen) result(res)
    type(list_t), intent(in)      :: lst
    integer, intent(in), optional :: maxlen
    type(deque_t)                 :: res
    integer                       :: i, st

    if (present(maxlen)) call res%init(maxlen=maxlen, stat=st)
    do i = 1, lst%len()
      call res%append(lst%at(i))
    end do
  end function deque_from_list

  module function deque_from_tuple(tup, maxlen) result(res)
    type(tuple_t), intent(in)     :: tup
    integer, intent(in), optional :: maxlen
    type(deque_t)                 :: res
    integer                       :: i, st

    if (present(maxlen)) call res%init(maxlen=maxlen, stat=st)
    do i = 1, tup%len()
      call res%append(tup%at(i))
    end do
  end function deque_from_tuple

  module function deque_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
    class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
    type(deque_t)                  :: res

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
  end function deque_of

  module subroutine deque_init(self, maxlen, stat)
    class(deque_t), intent(inout)  :: self
    integer, intent(in), optional  :: maxlen
    integer, intent(out), optional :: stat

    call self%clear()
    if (allocated(self%data_)) deallocate(self%data_)
    if (present(maxlen)) then
      if (maxlen < 0) then
        if (present(stat)) stat = CONTAINER_ERR_VALUE
        return
      end if
      self%maxlen_ = maxlen
    else
      self%maxlen_ = -1
    end if
    if (present(stat)) stat = CONTAINER_OK
  end subroutine deque_init

  module pure function deque_len(self) result(n)
    class(deque_t), intent(in) :: self
    integer                    :: n
    n = self%size_
  end function deque_len

  module pure function deque_maxlen(self) result(ml)
    class(deque_t), intent(in) :: self
    integer                    :: ml
    ml = self%maxlen_
  end function deque_maxlen

  module pure function deque_is_empty(self) result(res)
    class(deque_t), intent(in) :: self
    logical                    :: res
    res = (self%size_ == 0)
  end function deque_is_empty

  module pure function deque_is_full(self) result(res)
    class(deque_t), intent(in) :: self
    logical                    :: res
    res = (self%maxlen_ >= 0 .and. self%size_ >= self%maxlen_)
  end function deque_is_full

  module function deque_at(self, idx) result(item)
    class(deque_t), intent(in) :: self
    integer, intent(in)        :: idx
    type(any_t)                :: item
    integer                    :: pos

    pos = normalize_index(idx, self%size_)
    if (pos > 0) item = self%data_(deque_slot(self, pos))
  end function deque_at

  module function deque_front(self) result(item)
    class(deque_t), intent(in) :: self
    type(any_t)                :: item
    if (self%size_ > 0) item = self%data_(self%head_)
  end function deque_front

  module function deque_back(self) result(item)
    class(deque_t), intent(in) :: self
    type(any_t)                :: item
    if (self%size_ > 0) item = self%data_(deque_slot(self, self%size_))
  end function deque_back

  module function deque_ref(self, idx) result(ptr)
    class(deque_t), intent(in), target :: self
    integer, intent(in)                :: idx
    class(*), pointer                  :: ptr
    integer                            :: pos

    ptr => null()
    pos = normalize_index(idx, self%size_)
    if (pos > 0) ptr => self%data_(deque_slot(self, pos))%ref()
  end function deque_ref

  module subroutine deque_get_any(self, idx, val, stat)
    class(deque_t), intent(in)     :: self
    integer, intent(in)            :: idx
    type(any_t), intent(out)       :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    val = self%data_(deque_slot(self, pos))
    if (present(stat)) stat = CONTAINER_OK
  end subroutine deque_get_any

  module subroutine deque_get_i4(self, idx, val, stat)
    class(deque_t), intent(in)     :: self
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
    call self%data_(deque_slot(self, pos))%get(val, stat)
  end subroutine deque_get_i4

  module subroutine deque_get_i8(self, idx, val, stat)
    class(deque_t), intent(in)     :: self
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
    call self%data_(deque_slot(self, pos))%get(val, stat)
  end subroutine deque_get_i8

  module subroutine deque_get_r4(self, idx, val, stat)
    class(deque_t), intent(in)     :: self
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
    call self%data_(deque_slot(self, pos))%get(val, stat)
  end subroutine deque_get_r4

  module subroutine deque_get_r8(self, idx, val, stat)
    class(deque_t), intent(in)     :: self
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
    call self%data_(deque_slot(self, pos))%get(val, stat)
  end subroutine deque_get_r8

  module subroutine deque_get_logical(self, idx, val, stat)
    class(deque_t), intent(in)     :: self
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
    call self%data_(deque_slot(self, pos))%get(val, stat)
  end subroutine deque_get_logical

  module subroutine deque_get_string(self, idx, val, stat)
    class(deque_t), intent(in)     :: self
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
    call self%data_(deque_slot(self, pos))%get(val, stat)
  end subroutine deque_get_string

  module subroutine deque_set(self, idx, val, stat)
    class(deque_t), intent(inout)  :: self
    integer, intent(in)            :: idx
    class(*), intent(in)           :: val
    integer, intent(out), optional :: stat
    integer                        :: pos

    pos = normalize_index(idx, self%size_)
    if (pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_INDEX
      return
    end if
    self%data_(deque_slot(self, pos)) = any(val)
    if (present(stat)) stat = CONTAINER_OK
  end subroutine deque_set

  module subroutine deque_append(self, val)
    class(deque_t), intent(inout) :: self
    class(*), intent(in)          :: val
    integer                       :: cap, tail

    if (self%maxlen_ == 0) return

    if (self%maxlen_ > 0 .and. self%size_ == self%maxlen_) then
      cap = size(self%data_)
      tail = mod(self%head_ - 1 + self%size_, cap) + 1
      if (tail /= self%head_) call self%data_(self%head_)%clear()
      self%data_(tail) = any(val)
      self%head_ = mod(self%head_, cap) + 1
      return
    end if

    call deque_ensure_capacity(self, self%size_ + 1)
    cap = size(self%data_)
    if (self%size_ == 0) self%head_ = 1
    tail = mod(self%head_ - 1 + self%size_, cap) + 1
    self%data_(tail) = any(val)
    self%size_ = self%size_ + 1
  end subroutine deque_append

  module subroutine deque_append_left(self, val)
    class(deque_t), intent(inout) :: self
    class(*), intent(in)          :: val
    integer                       :: cap, old_tail

    if (self%maxlen_ == 0) return

    if (self%maxlen_ > 0 .and. self%size_ == self%maxlen_) then
      cap = size(self%data_)
      old_tail = deque_slot(self, self%size_)
      self%head_ = self%head_ - 1
      if (self%head_ < 1) self%head_ = cap
      if (old_tail /= self%head_) call self%data_(old_tail)%clear()
      self%data_(self%head_) = any(val)
      return
    end if

    call deque_ensure_capacity(self, self%size_ + 1)
    cap = size(self%data_)
    if (self%size_ == 0) then
      self%head_ = 1
    else
      self%head_ = self%head_ - 1
      if (self%head_ < 1) self%head_ = cap
    end if
    self%data_(self%head_) = any(val)
    self%size_ = self%size_ + 1
  end subroutine deque_append_left

  module subroutine deque_extend_list(self, other)
    class(deque_t), intent(inout) :: self
    type(list_t), intent(in)      :: other
    integer                       :: i

    do i = 1, other%len()
      call self%append(other%at(i))
    end do
  end subroutine deque_extend_list

  module subroutine deque_extend_deque(self, other)
    class(deque_t), intent(inout) :: self
    type(deque_t), intent(in)     :: other
    type(deque_t)                 :: snap
    integer                       :: i

    snap = other%copy()
    do i = 1, snap%len()
      call self%append(snap%at(i))
    end do
  end subroutine deque_extend_deque

  module subroutine deque_extend_left_list(self, other)
    class(deque_t), intent(inout) :: self
    type(list_t), intent(in)      :: other
    integer                       :: i

    do i = 1, other%len()
      call self%append_left(other%at(i))
    end do
  end subroutine deque_extend_left_list

  module subroutine deque_pop(self, val, stat)
    class(deque_t), intent(inout)      :: self
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    integer                            :: tail

    if (self%size_ == 0) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_EMPTY
      return
    end if

    tail = deque_slot(self, self%size_)
    if (present(val)) val = self%data_(tail)
    call self%data_(tail)%clear()
    self%size_ = self%size_ - 1
    if (self%size_ == 0) self%head_ = 1
    if (present(stat)) stat = CONTAINER_OK
  end subroutine deque_pop

  module subroutine deque_pop_left(self, val, stat)
    class(deque_t), intent(inout)      :: self
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    integer                            :: cap

    if (self%size_ == 0) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_EMPTY
      return
    end if

    cap = size(self%data_)
    if (present(val)) val = self%data_(self%head_)
    call self%data_(self%head_)%clear()
    self%size_ = self%size_ - 1
    if (self%size_ == 0) then
      self%head_ = 1
    else
      self%head_ = mod(self%head_, cap) + 1
    end if
    if (present(stat)) stat = CONTAINER_OK
  end subroutine deque_pop_left

  module subroutine deque_rotate(self, n)
    class(deque_t), intent(inout) :: self
    integer, intent(in), optional :: n
    type(any_t)                   :: tmp
    integer                       :: shift, steps, i, st

    if (self%size_ <= 1) return
    shift = 1
    if (present(n)) shift = n

    steps = modulo(shift, self%size_)
    if (steps == 0) return

    if (steps <= self%size_ / 2) then
      ! Rotate right: pop back, append_left
      do i = 1, steps
        call self%pop(tmp, st)
        call self%append_left(tmp)
      end do
    else
      ! Rotate left: pop_left, append
      do i = 1, self%size_ - steps
        call self%pop_left(tmp, st)
        call self%append(tmp)
      end do
    end if
  end subroutine deque_rotate

  module subroutine deque_reverse(self)
    class(deque_t), intent(inout) :: self
    type(any_t)                   :: tmp
    integer                       :: i, j, si, sj

    i = 1
    j = self%size_
    do while (i < j)
      si = deque_slot(self, i)
      sj = deque_slot(self, j)
      tmp = self%data_(si)
      self%data_(si) = self%data_(sj)
      self%data_(sj) = tmp
      i = i + 1
      j = j - 1
    end do
  end subroutine deque_reverse

  module function deque_contains(self, val) result(found)
    class(deque_t), intent(in) :: self
    class(*), intent(in)       :: val
    logical                    :: found
    type(any_t)                :: target
    integer                    :: i

    found = .false.
    if (self%size_ == 0) return
    target = any(val)
    do i = 1, self%size_
      if (self%data_(deque_slot(self, i)) == target) then
        found = .true.
        return
      end if
    end do
  end function deque_contains

  module function deque_count(self, val) result(cnt)
    class(deque_t), intent(in) :: self
    class(*), intent(in)       :: val
    integer                    :: cnt
    type(any_t)                :: target
    integer                    :: i

    cnt = 0
    if (self%size_ == 0) return
    target = any(val)
    do i = 1, self%size_
      if (self%data_(deque_slot(self, i)) == target) cnt = cnt + 1
    end do
  end function deque_count

  module subroutine deque_remove(self, val, stat)
    class(deque_t), intent(inout)  :: self
    class(*), intent(in)           :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: target
    integer                        :: i, found_pos, j

    found_pos = 0
    target = any(val)
    do i = 1, self%size_
      if (self%data_(deque_slot(self, i)) == target) then
        found_pos = i
        exit
      end if
    end do

    if (found_pos == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if

    do j = found_pos, self%size_ - 1
      self%data_(deque_slot(self, j)) = self%data_(deque_slot(self, j + 1))
    end do
    call self%data_(deque_slot(self, self%size_))%clear()
    self%size_ = self%size_ - 1
    if (self%size_ == 0) self%head_ = 1
    if (present(stat)) stat = CONTAINER_OK
  end subroutine deque_remove

  module subroutine deque_clear(self)
    class(deque_t), intent(inout) :: self
    integer                       :: i

    if (allocated(self%data_)) then
      do i = 1, self%size_
        call self%data_(deque_slot(self, i))%clear()
      end do
    end if
    self%head_ = 1
    self%size_ = 0
  end subroutine deque_clear

  module function deque_copy(self) result(res)
    class(deque_t), intent(in) :: self
    type(deque_t)              :: res
    integer                    :: i

    res%maxlen_ = self%maxlen_
    if (self%size_ <= 0) return
    allocate(res%data_(self%size_))
    do i = 1, self%size_
      res%data_(i) = self%data_(deque_slot(self, i))
    end do
    res%head_ = 1
    res%size_ = self%size_
  end function deque_copy

  module function deque_to_list(self) result(res)
    class(deque_t), intent(in) :: self
    type(list_t)               :: res
    integer                    :: i

    if (self%size_ <= 0) return
    call res%reserve(self%size_)
    do i = 1, self%size_
      call res%append(self%data_(deque_slot(self, i)))
    end do
  end function deque_to_list

  module function deque_to_tuple(self) result(res)
    class(deque_t), intent(in) :: self
    type(tuple_t)              :: res
    type(list_t)               :: tmp
    tmp = self%to_list()
    res = tmp%to_tuple()
  end function deque_to_tuple

  recursive subroutine deque_assign_impl(lhs, rhs)
    class(deque_t), intent(inout) :: lhs
    class(deque_t), intent(in)    :: rhs
    integer                       :: n, i

    n = rhs%size_
    lhs%maxlen_ = rhs%maxlen_
    if (n <= 0) then
      if (allocated(lhs%data_)) deallocate(lhs%data_)
      lhs%head_ = 1
      lhs%size_ = 0
    else if (.not. allocated(lhs%data_)) then
      allocate(lhs%data_(n))
      do i = 1, n
        lhs%data_(i) = rhs%data_(deque_slot(rhs, i))
      end do
      lhs%head_ = 1
      lhs%size_ = n
    else
      block
        type(any_t), allocatable :: tmp(:)
        allocate(tmp(n))
        do i = 1, n
          tmp(i) = rhs%data_(deque_slot(rhs, i))
        end do
        call move_alloc(tmp, lhs%data_)
        lhs%head_ = 1
        lhs%size_ = n
      end block
    end if
  end subroutine deque_assign_impl

  module recursive subroutine deque_assign_deque(lhs, rhs)
    class(deque_t), intent(inout) :: lhs
    class(deque_t), intent(in)    :: rhs
    call deque_assign_impl(lhs, rhs)
  end subroutine deque_assign_deque

  module recursive function deque_eq(lhs, rhs) result(eq)
    class(deque_t), intent(in) :: lhs, rhs
    logical                    :: eq
    integer                    :: i

    if (lhs%size_ /= rhs%size_) then
      eq = .false.
      return
    end if
    do i = 1, lhs%size_
      if (.not. (lhs%data_(deque_slot(lhs, i)) == rhs%data_(deque_slot(rhs, i)))) then
        eq = .false.
        return
      end if
    end do
    eq = .true.
  end function deque_eq

  module recursive function deque_ne(lhs, rhs) result(ne)
    class(deque_t), intent(in) :: lhs, rhs
    logical                    :: ne
    ne = .not. deque_eq(lhs, rhs)
  end function deque_ne

  module recursive subroutine deque_append_repr(self, buf)
    class(deque_t), intent(in)    :: self
    type(string_t), intent(inout) :: buf
    integer                       :: i
    character(len=32)             :: num_buf

    call buf%append('deque([')
    do i = 1, self%size_
      if (i > 1) call buf%append(', ')
      call any_append_repr(self%data_(deque_slot(self, i)), buf)
    end do
    if (self%maxlen_ >= 0) then
      write(num_buf, '(i0)') self%maxlen_
      call buf%append('], maxlen=')
      call buf%append(trim(num_buf))
      call buf%append(')')
    else
      call buf%append('])')
    end if
  end subroutine deque_append_repr

  module recursive function deque_repr(self) result(s)
    class(deque_t), intent(in) :: self
    type(string_t)             :: s
    s = ''
    call deque_append_repr(self, s)
  end function deque_repr

  module subroutine deque_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(deque_t), intent(in)      :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    txt = ''
    call deque_append_repr(dtv, txt)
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
  end subroutine deque_write_formatted

  !===========================================================================
  ! stack_t (LIFO)
  !===========================================================================

  module pure function stack_len(self) result(n)
    class(stack_t), intent(in) :: self
    integer                    :: n
    n = self%dq_%len()
  end function stack_len

  module pure function stack_is_empty(self) result(res)
    class(stack_t), intent(in) :: self
    logical                    :: res
    res = self%dq_%is_empty()
  end function stack_is_empty

  module subroutine stack_push(self, val)
    class(stack_t), intent(inout) :: self
    class(*), intent(in)          :: val
    call self%dq_%append(val)
  end subroutine stack_push

  module subroutine stack_pop(self, val, stat)
    class(stack_t), intent(inout)      :: self
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    call self%dq_%pop(val, stat)
  end subroutine stack_pop

  module function stack_top(self) result(item)
    class(stack_t), intent(in) :: self
    type(any_t)                :: item
    item = self%dq_%back()
  end function stack_top

  module subroutine stack_clear(self)
    class(stack_t), intent(inout) :: self
    call self%dq_%clear()
  end subroutine stack_clear

  module function stack_copy(self) result(res)
    class(stack_t), intent(in) :: self
    type(stack_t)              :: res
    res%dq_ = self%dq_%copy()
  end function stack_copy

  module function stack_to_list(self) result(res)
    class(stack_t), intent(in) :: self
    type(list_t)               :: res
    res = self%dq_%to_list()
  end function stack_to_list

  module recursive subroutine stack_assign_stack(lhs, rhs)
    class(stack_t), intent(inout) :: lhs
    class(stack_t), intent(in)    :: rhs
    lhs%dq_ = rhs%dq_
  end subroutine stack_assign_stack

  module recursive function stack_eq(lhs, rhs) result(eq)
    class(stack_t), intent(in) :: lhs, rhs
    logical                    :: eq
    eq = (lhs%dq_ == rhs%dq_)
  end function stack_eq

  module recursive function stack_ne(lhs, rhs) result(ne)
    class(stack_t), intent(in) :: lhs, rhs
    logical                    :: ne
    ne = .not. stack_eq(lhs, rhs)
  end function stack_ne

  module recursive subroutine stack_append_repr(self, buf)
    class(stack_t), intent(in)    :: self
    type(string_t), intent(inout) :: buf
    integer                       :: i

    call buf%append('stack([')
    do i = 1, self%dq_%size_
      if (i > 1) call buf%append(', ')
      call any_append_repr(self%dq_%data_(deque_slot(self%dq_, i)), buf)
    end do
    call buf%append('])')
  end subroutine stack_append_repr

  module recursive function stack_repr(self) result(s)
    class(stack_t), intent(in) :: self
    type(string_t)             :: s
    s = ''
    call stack_append_repr(self, s)
  end function stack_repr

  module subroutine stack_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(stack_t), intent(in)      :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    txt = ''
    call stack_append_repr(dtv, txt)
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
  end subroutine stack_write_formatted

  !===========================================================================
  ! queue_t (FIFO)
  !===========================================================================

  module pure function queue_len(self) result(n)
    class(queue_t), intent(in) :: self
    integer                    :: n
    n = self%dq_%len()
  end function queue_len

  module pure function queue_is_empty(self) result(res)
    class(queue_t), intent(in) :: self
    logical                    :: res
    res = self%dq_%is_empty()
  end function queue_is_empty

  module subroutine queue_push(self, val)
    class(queue_t), intent(inout) :: self
    class(*), intent(in)          :: val
    call self%dq_%append(val)
  end subroutine queue_push

  module subroutine queue_pop(self, val, stat)
    class(queue_t), intent(inout)      :: self
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    call self%dq_%pop_left(val, stat)
  end subroutine queue_pop

  module function queue_front(self) result(item)
    class(queue_t), intent(in) :: self
    type(any_t)                :: item
    item = self%dq_%front()
  end function queue_front

  module function queue_back(self) result(item)
    class(queue_t), intent(in) :: self
    type(any_t)                :: item
    item = self%dq_%back()
  end function queue_back

  module subroutine queue_clear(self)
    class(queue_t), intent(inout) :: self
    call self%dq_%clear()
  end subroutine queue_clear

  module function queue_copy(self) result(res)
    class(queue_t), intent(in) :: self
    type(queue_t)              :: res
    res%dq_ = self%dq_%copy()
  end function queue_copy

  module function queue_to_list(self) result(res)
    class(queue_t), intent(in) :: self
    type(list_t)               :: res
    res = self%dq_%to_list()
  end function queue_to_list

  module recursive subroutine queue_assign_queue(lhs, rhs)
    class(queue_t), intent(inout) :: lhs
    class(queue_t), intent(in)    :: rhs
    lhs%dq_ = rhs%dq_
  end subroutine queue_assign_queue

  module recursive function queue_eq(lhs, rhs) result(eq)
    class(queue_t), intent(in) :: lhs, rhs
    logical                    :: eq
    eq = (lhs%dq_ == rhs%dq_)
  end function queue_eq

  module recursive function queue_ne(lhs, rhs) result(ne)
    class(queue_t), intent(in) :: lhs, rhs
    logical                    :: ne
    ne = .not. queue_eq(lhs, rhs)
  end function queue_ne

  module recursive subroutine queue_append_repr(self, buf)
    class(queue_t), intent(in)    :: self
    type(string_t), intent(inout) :: buf
    integer                       :: i

    call buf%append('queue([')
    do i = 1, self%dq_%size_
      if (i > 1) call buf%append(', ')
      call any_append_repr(self%dq_%data_(deque_slot(self%dq_, i)), buf)
    end do
    call buf%append('])')
  end subroutine queue_append_repr

  module recursive function queue_repr(self) result(s)
    class(queue_t), intent(in) :: self
    type(string_t)             :: s
    s = ''
    call queue_append_repr(self, s)
  end function queue_repr

  module subroutine queue_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(queue_t), intent(in)      :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    txt = ''
    call queue_append_repr(dtv, txt)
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
  end subroutine queue_write_formatted

end submodule container_deque
