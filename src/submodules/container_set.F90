!> Submodule implementing Python-like insertion-ordered hash set `set_t`.
submodule (container_types) container_set
  use string, only: string_t_ifx_ => string_t
  implicit none

  integer, parameter :: SLOT_EMPTY = 0
  integer, parameter :: SLOT_DUMMY = -1

contains

  subroutine set_find_slot(self, val, h, slot, entry_idx)
    class(set_t), intent(in) :: self
    type(any_t), intent(in)  :: val
    integer(i8), intent(in)  :: h
    integer, intent(out)     :: slot, entry_idx
    integer                  :: cap, pos, first_dummy, step, idx
    integer(i8)              :: mask

    slot = 0
    entry_idx = 0
    if (.not. allocated(self%indices_)) return

    cap = size(self%indices_)
    mask = int(cap - 1, i8)
    pos = int(iand(h, mask)) + 1
    first_dummy = 0

    do step = 1, cap
      idx = self%indices_(pos)
      if (idx == SLOT_EMPTY) then
        if (first_dummy > 0) then
          slot = first_dummy
        else
          slot = pos
        end if
        entry_idx = 0
        return
      else if (idx == SLOT_DUMMY) then
        if (first_dummy == 0) first_dummy = pos
      else
        if (self%entries_(idx)%hash == h) then
          if (self%entries_(idx)%val == val) then
            slot = pos
            entry_idx = idx
            return
          end if
        end if
      end if
      pos = pos + 1
      if (pos > cap) pos = 1
    end do

    slot = first_dummy
    entry_idx = 0
  end subroutine set_find_slot

  subroutine set_rehash(self, min_cap)
    class(set_t), intent(inout)    :: self
    integer, intent(in)            :: min_cap
    integer                        :: new_cap, i, k, pos
    integer(i8)                    :: mask
    integer, allocatable           :: new_indices(:)
    type(set_entry_t), allocatable :: new_entries(:)

    new_cap = 8
    do while (new_cap < min_cap)
      new_cap = new_cap * 2
    end do

    allocate(new_indices(new_cap))
    new_indices = SLOT_EMPTY
    allocate(new_entries(new_cap))
    mask = int(new_cap - 1, i8)

    k = 0
    if (allocated(self%entries_)) then
      do i = 1, self%nentries_
        if (self%entries_(i)%alive) then
          k = k + 1
          new_entries(k)%val   = self%entries_(i)%val
          new_entries(k)%hash  = self%entries_(i)%hash
          new_entries(k)%alive = .true.

          pos = int(iand(new_entries(k)%hash, mask)) + 1
          do while (new_indices(pos) /= SLOT_EMPTY)
            pos = pos + 1
            if (pos > new_cap) pos = 1
          end do
          new_indices(pos) = k
        end if
      end do
    end if

    call move_alloc(new_indices, self%indices_)
    call move_alloc(new_entries, self%entries_)
    self%count_    = k
    self%nentries_ = k
    self%used_     = k
  end subroutine set_rehash

  subroutine set_ensure_capacity(self)
    class(set_t), intent(inout) :: self
    integer                     :: cap, target_cap

    if (.not. allocated(self%indices_)) then
      call set_rehash(self, 8)
      return
    end if

    cap = size(self%indices_)
    if ((self%used_ + 1) * 3 >= cap * 2 .or. self%nentries_ >= size(self%entries_)) then
      target_cap = max(8, self%count_ * 2 + 2)
      if (target_cap <= cap .and. (self%count_ + 1) * 3 >= cap * 2) then
        target_cap = cap * 2
      end if
      call set_rehash(self, target_cap)
    end if
  end subroutine set_ensure_capacity

  !--- Constructors ---

  module function set_empty() result(res)
    type(set_t) :: res
    res%count_    = 0
    res%nentries_ = 0
    res%used_     = 0
  end function set_empty

  module function set_from_any_arr(items) result(res)
    type(any_t), intent(in) :: items(:)
    type(set_t)             :: res
    integer                 :: i, st

    do i = 1, size(items)
      call res%add(items(i), st)
    end do
  end function set_from_any_arr

  module function set_from_list(lst) result(res)
    type(list_t), intent(in) :: lst
    type(set_t)              :: res
    integer                  :: i, st

    do i = 1, lst%len()
      call res%add(lst%at(i), st)
    end do
  end function set_from_list

  module function set_from_tuple(tup) result(res)
    type(tuple_t), intent(in) :: tup
    type(set_t)               :: res
    integer                   :: i, st

    do i = 1, tup%len()
      call res%add(tup%at(i), st)
    end do
  end function set_from_tuple

  module function set_from_i4_arr(arr) result(res)
    integer(i4), intent(in) :: arr(:)
    type(set_t)             :: res
    integer                 :: i, st

    do i = 1, size(arr)
      call res%add(arr(i), st)
    end do
  end function set_from_i4_arr

  module function set_from_i8_arr(arr) result(res)
    integer(i8), intent(in) :: arr(:)
    type(set_t)             :: res
    integer                 :: i, st

    do i = 1, size(arr)
      call res%add(arr(i), st)
    end do
  end function set_from_i8_arr

  module function set_from_str_arr(arr) result(res)
    type(string_t), intent(in) :: arr(:)
    type(set_t)                :: res
    integer                    :: i, st

    do i = 1, size(arr)
      call res%add(arr(i), st)
    end do
  end function set_from_str_arr

  module function set_of(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12) result(res)
    class(*), intent(in), optional :: a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12
    type(set_t)                    :: res
    integer                        :: st

    if (present(a1))  call res%add(a1, st)
    if (present(a2))  call res%add(a2, st)
    if (present(a3))  call res%add(a3, st)
    if (present(a4))  call res%add(a4, st)
    if (present(a5))  call res%add(a5, st)
    if (present(a6))  call res%add(a6, st)
    if (present(a7))  call res%add(a7, st)
    if (present(a8))  call res%add(a8, st)
    if (present(a9))  call res%add(a9, st)
    if (present(a10)) call res%add(a10, st)
    if (present(a11)) call res%add(a11, st)
    if (present(a12)) call res%add(a12, st)
  end function set_of

  !--- Inspection ---

  module pure function set_len(self) result(n)
    class(set_t), intent(in) :: self
    integer                  :: n
    n = self%count_
  end function set_len

  module pure function set_is_empty(self) result(res)
    class(set_t), intent(in) :: self
    logical                  :: res
    res = (self%count_ == 0)
  end function set_is_empty

  module function set_contains(self, val) result(found)
    class(set_t), intent(in) :: self
    class(*), intent(in)     :: val
    logical                  :: found
    type(any_t)              :: v
    integer(i8)              :: h
    integer                  :: st, slot, eidx

    found = .false.
    if (self%count_ == 0) return
    v = any(val)
    h = v%hash(st)
    if (st /= CONTAINER_OK) return
    call set_find_slot(self, v, h, slot, eidx)
    found = (eidx > 0)
  end function set_contains

  !--- Mutators ---

  module subroutine set_add(self, val, stat)
    class(set_t), intent(inout)    :: self
    class(*), intent(in)           :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: v
    integer(i8)                    :: h
    integer                        :: st, slot, eidx

    v = any(val)
    h = v%hash(st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if

    call set_ensure_capacity(self)
    call set_find_slot(self, v, h, slot, eidx)

    if (eidx == 0) then
      if (self%indices_(slot) == SLOT_EMPTY) self%used_ = self%used_ + 1
      self%nentries_ = self%nentries_ + 1
      self%entries_(self%nentries_)%val   = v
      self%entries_(self%nentries_)%hash  = h
      self%entries_(self%nentries_)%alive = .true.
      self%indices_(slot) = self%nentries_
      self%count_ = self%count_ + 1
    end if

    if (present(stat)) stat = CONTAINER_OK
  end subroutine set_add

  module subroutine set_remove(self, val, stat)
    class(set_t), intent(inout)    :: self
    class(*), intent(in)           :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: v
    integer(i8)                    :: h
    integer                        :: st, slot, eidx

    if (self%count_ == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if

    v = any(val)
    h = v%hash(st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if

    call set_find_slot(self, v, h, slot, eidx)
    if (eidx == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if

    call self%entries_(eidx)%val%clear()
    self%entries_(eidx)%alive = .false.
    self%indices_(slot) = SLOT_DUMMY
    self%count_ = self%count_ - 1
    if (present(stat)) stat = CONTAINER_OK
  end subroutine set_remove

  module subroutine set_discard(self, val)
    class(set_t), intent(inout) :: self
    class(*), intent(in)        :: val
    integer                     :: st
    call self%remove(val, st)
  end subroutine set_discard

  module subroutine set_pop(self, val, stat)
    class(set_t), intent(inout)        :: self
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    integer                            :: i, slot, eidx

    if (self%count_ == 0) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_EMPTY
      return
    end if

    do i = self%nentries_, 1, -1
      if (self%entries_(i)%alive) then
        call set_find_slot(self, self%entries_(i)%val, self%entries_(i)%hash, slot, eidx)
        if (present(val)) val = self%entries_(i)%val
        call self%entries_(i)%val%clear()
        self%entries_(i)%alive = .false.
        if (slot > 0) self%indices_(slot) = SLOT_DUMMY
        self%count_ = self%count_ - 1
        if (present(stat)) stat = CONTAINER_OK
        return
      end if
    end do

    if (present(stat)) stat = CONTAINER_ERR_EMPTY
  end subroutine set_pop

  module subroutine set_clear(self)
    class(set_t), intent(inout) :: self
    integer                     :: i

    if (allocated(self%entries_)) then
      do i = 1, self%nentries_
        if (self%entries_(i)%alive) then
          call self%entries_(i)%val%clear()
          self%entries_(i)%alive = .false.
        end if
      end do
    end if
    if (allocated(self%indices_)) self%indices_ = SLOT_EMPTY
    self%count_    = 0
    self%nentries_ = 0
    self%used_     = 0
  end subroutine set_clear

  module subroutine set_update(self, other)
    class(set_t), intent(inout) :: self
    type(set_t), intent(in)     :: other
    type(set_t)                 :: snap
    integer                     :: i, st

    if (other%count_ == 0) return
    snap = other%copy()
    do i = 1, snap%nentries_
      if (snap%entries_(i)%alive) then
        call self%add(snap%entries_(i)%val, st)
      end if
    end do
  end subroutine set_update

  !--- Set Algebra ---

  module function set_union(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    type(set_t)              :: res
    res = lhs%copy()
    call res%update(rhs)
  end function set_union

  module function set_intersection(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    type(set_t)              :: res
    integer                  :: i, slot, eidx, st

    if (lhs%count_ == 0 .or. rhs%count_ == 0) return
    do i = 1, lhs%nentries_
      if (lhs%entries_(i)%alive) then
        call set_find_slot(rhs, lhs%entries_(i)%val, lhs%entries_(i)%hash, slot, eidx)
        if (eidx > 0) call res%add(lhs%entries_(i)%val, st)
      end if
    end do
  end function set_intersection

  module function set_difference(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    type(set_t)              :: res
    integer                  :: i, slot, eidx, st

    if (lhs%count_ == 0) return
    do i = 1, lhs%nentries_
      if (lhs%entries_(i)%alive) then
        if (rhs%count_ == 0) then
          call res%add(lhs%entries_(i)%val, st)
        else
          call set_find_slot(rhs, lhs%entries_(i)%val, lhs%entries_(i)%hash, slot, eidx)
          if (eidx == 0) call res%add(lhs%entries_(i)%val, st)
        end if
      end if
    end do
  end function set_difference

  module function set_symmetric_difference(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    type(set_t)              :: res
    integer                  :: i, slot, eidx, st

    do i = 1, lhs%nentries_
      if (lhs%entries_(i)%alive) then
        call set_find_slot(rhs, lhs%entries_(i)%val, lhs%entries_(i)%hash, slot, eidx)
        if (eidx == 0) call res%add(lhs%entries_(i)%val, st)
      end if
    end do
    do i = 1, rhs%nentries_
      if (rhs%entries_(i)%alive) then
        call set_find_slot(lhs, rhs%entries_(i)%val, rhs%entries_(i)%hash, slot, eidx)
        if (eidx == 0) call res%add(rhs%entries_(i)%val, st)
      end if
    end do
  end function set_symmetric_difference

  module function set_is_subset(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    logical                  :: res
    integer                  :: i, slot, eidx

    if (lhs%count_ > rhs%count_) then
      res = .false.
      return
    end if
    if (lhs%count_ == 0) then
      res = .true.
      return
    end if
    do i = 1, lhs%nentries_
      if (lhs%entries_(i)%alive) then
        call set_find_slot(rhs, lhs%entries_(i)%val, lhs%entries_(i)%hash, slot, eidx)
        if (eidx == 0) then
          res = .false.
          return
        end if
      end if
    end do
    res = .true.
  end function set_is_subset

  module function set_is_proper_subset(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    logical                  :: res
    res = (lhs%count_ < rhs%count_ .and. set_is_subset(lhs, rhs))
  end function set_is_proper_subset

  module function set_is_superset(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    logical                  :: res
    res = set_is_subset(rhs, lhs)
  end function set_is_superset

  module function set_is_proper_superset(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    logical                  :: res
    res = (lhs%count_ > rhs%count_ .and. set_is_subset(rhs, lhs))
  end function set_is_proper_superset

  module function set_is_disjoint(lhs, rhs) result(res)
    class(set_t), intent(in) :: lhs, rhs
    logical                  :: res
    integer                  :: i, slot, eidx

    res = .true.
    if (lhs%count_ == 0 .or. rhs%count_ == 0) return
    do i = 1, lhs%nentries_
      if (lhs%entries_(i)%alive) then
        call set_find_slot(rhs, lhs%entries_(i)%val, lhs%entries_(i)%hash, slot, eidx)
        if (eidx > 0) then
          res = .false.
          return
        end if
      end if
    end do
  end function set_is_disjoint

  !--- Conversions, Copy & Formatting ---

  module function set_copy(self) result(res)
    class(set_t), intent(in) :: self
    type(set_t)              :: res
    integer                  :: i, st

    if (self%count_ == 0) return
    call set_rehash(res, max(8, self%count_ * 2))
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        call res%add(self%entries_(i)%val, st)
      end if
    end do
  end function set_copy

  module function set_to_list(self) result(res)
    class(set_t), intent(in) :: self
    type(list_t)             :: res
    integer                  :: i

    if (self%count_ == 0) return
    call res%reserve(self%count_)
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        call res%append(self%entries_(i)%val)
      end if
    end do
  end function set_to_list

  module function set_to_tuple(self) result(res)
    class(set_t), intent(in) :: self
    type(tuple_t)            :: res
    type(list_t)             :: tmp
    tmp = self%to_list()
    res = tmp%to_tuple()
  end function set_to_tuple

  module recursive subroutine set_append_repr(self, buf)
    class(set_t), intent(in)      :: self
    type(string_t), intent(inout) :: buf
    integer                       :: i
    logical                       :: first

    if (self%count_ == 0) then
      call buf%append('set()')
      return
    end if

    call buf%append('{')
    first = .true.
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        if (.not. first) call buf%append(', ')
        call any_append_repr(self%entries_(i)%val, buf)
        first = .false.
      end if
    end do
    call buf%append('}')
  end subroutine set_append_repr

  module recursive function set_repr(self) result(s)
    class(set_t), intent(in) :: self
    type(string_t)           :: s
    s = ''
    call set_append_repr(self, s)
  end function set_repr

  !--- Equality & Assignment ---

  recursive subroutine set_assign_impl(lhs, rhs)
    class(set_t), intent(inout) :: lhs
    class(set_t), intent(in)    :: rhs
    integer                     :: new_cap, i, k, pos
    integer(i8)                 :: mask

    if (rhs%count_ == 0) then
      if (allocated(lhs%entries_)) deallocate(lhs%entries_)
      if (allocated(lhs%indices_)) deallocate(lhs%indices_)
      lhs%count_    = 0
      lhs%nentries_ = 0
      lhs%used_     = 0
      return
    end if

    new_cap = 8
    do while (new_cap < rhs%count_ * 2)
      new_cap = new_cap * 2
    end do
    mask = int(new_cap - 1, i8)

    if (.not. allocated(lhs%entries_) .and. .not. allocated(lhs%indices_)) then
      allocate(lhs%indices_(new_cap))
      lhs%indices_ = SLOT_EMPTY
      allocate(lhs%entries_(new_cap))
      k = 0
      do i = 1, rhs%nentries_
        if (rhs%entries_(i)%alive) then
          k = k + 1
          lhs%entries_(k)%val   = rhs%entries_(i)%val
          lhs%entries_(k)%hash  = rhs%entries_(i)%hash
          lhs%entries_(k)%alive = .true.
          pos = int(iand(lhs%entries_(k)%hash, mask)) + 1
          do while (lhs%indices_(pos) /= SLOT_EMPTY)
            pos = pos + 1
            if (pos > new_cap) pos = 1
          end do
          lhs%indices_(pos) = k
        end if
      end do
      lhs%count_    = k
      lhs%nentries_ = k
      lhs%used_     = k
    else
      block
        integer, allocatable           :: new_indices(:)
        type(set_entry_t), allocatable :: new_entries(:)
        allocate(new_indices(new_cap))
        new_indices = SLOT_EMPTY
        allocate(new_entries(new_cap))
        k = 0
        do i = 1, rhs%nentries_
          if (rhs%entries_(i)%alive) then
            k = k + 1
            new_entries(k)%val   = rhs%entries_(i)%val
            new_entries(k)%hash  = rhs%entries_(i)%hash
            new_entries(k)%alive = .true.
            pos = int(iand(new_entries(k)%hash, mask)) + 1
            do while (new_indices(pos) /= SLOT_EMPTY)
              pos = pos + 1
              if (pos > new_cap) pos = 1
            end do
            new_indices(pos) = k
          end if
        end do
        call move_alloc(new_indices, lhs%indices_)
        call move_alloc(new_entries, lhs%entries_)
        lhs%count_    = k
        lhs%nentries_ = k
        lhs%used_     = k
      end block
    end if
  end subroutine set_assign_impl

  module recursive subroutine set_assign_set(lhs, rhs)
    class(set_t), intent(inout) :: lhs
    class(set_t), intent(in)    :: rhs
    call set_assign_impl(lhs, rhs)
  end subroutine set_assign_set

  module recursive function set_eq(lhs, rhs) result(eq)
    class(set_t), intent(in) :: lhs, rhs
    logical                  :: eq
    eq = (lhs%count_ == rhs%count_ .and. set_is_subset(lhs, rhs))
  end function set_eq

  module recursive function set_ne(lhs, rhs) result(ne)
    class(set_t), intent(in) :: lhs, rhs
    logical                  :: ne
    ne = .not. set_eq(lhs, rhs)
  end function set_ne

  !--- DTIO ---

  module subroutine set_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(set_t), intent(in)        :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    txt = ''
    call set_append_repr(dtv, txt)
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
  end subroutine set_write_formatted

end submodule container_set
