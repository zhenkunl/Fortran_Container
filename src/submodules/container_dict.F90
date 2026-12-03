!> Submodule implementing Python 3.7+ style insertion-ordered compact hash table `dict_t`.
submodule (container_types) container_dict
  implicit none

  integer, parameter :: SLOT_EMPTY = 0
  integer, parameter :: SLOT_DUMMY = -1

contains

  subroutine dict_find_slot(self, key, h, slot, entry_idx)
    class(dict_t), intent(in) :: self
    type(any_t), intent(in)   :: key
    integer(i8), intent(in)   :: h
    integer, intent(out)      :: slot, entry_idx
    integer                   :: cap, pos, first_dummy, step, idx
    integer(i8)               :: mask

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
          if (self%entries_(idx)%key == key) then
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
  end subroutine dict_find_slot

  subroutine dict_rehash(self, min_cap)
    class(dict_t), intent(inout)    :: self
    integer, intent(in)             :: min_cap
    integer                         :: new_cap, i, k, pos
    integer(i8)                     :: mask
    integer, allocatable            :: new_indices(:)
    type(dict_entry_t), allocatable :: new_entries(:)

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
          new_entries(k)%key   = self%entries_(i)%key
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
  end subroutine dict_rehash

  subroutine dict_ensure_capacity(self)
    class(dict_t), intent(inout) :: self
    integer                      :: cap, target_cap

    if (.not. allocated(self%indices_)) then
      call dict_rehash(self, 8)
      return
    end if

    cap = size(self%indices_)
    if ((self%used_ + 1) * 3 >= cap * 2 .or. self%nentries_ >= size(self%entries_)) then
      target_cap = max(8, self%count_ * 2 + 2)
      if (target_cap <= cap .and. (self%count_ + 1) * 3 >= cap * 2) then
        target_cap = cap * 2
      end if
      call dict_rehash(self, target_cap)
    end if
  end subroutine dict_ensure_capacity

  !--- Constructors ---

  module function dict_empty() result(res)
    type(dict_t) :: res
    res%count_    = 0
    res%nentries_ = 0
    res%used_     = 0
  end function dict_empty

  module function dict_get_int(self, key, default) result(val)
    class(dict_t), intent(in)         :: self
    class(*), intent(in)              :: key
    integer(i4), intent(in), optional :: default
    integer(i4)                       :: val
    type(any_t)                       :: item
    item = self%at(key)
    val = item%as_int(default)
  end function dict_get_int

  module function dict_get_int64(self, key, default) result(val)
    class(dict_t), intent(in)         :: self
    class(*), intent(in)              :: key
    integer(i8), intent(in), optional :: default
    integer(i8)                       :: val
    type(any_t)                       :: item
    item = self%at(key)
    val = item%as_int64(default)
  end function dict_get_int64

  module function dict_get_real(self, key, default) result(val)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    real(r4), intent(in), optional :: default
    real(r4)                       :: val
    type(any_t)                    :: item
    item = self%at(key)
    val = item%as_real(default)
  end function dict_get_real

  module function dict_get_real64(self, key, default) result(val)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    real(r8), intent(in), optional :: default
    real(r8)                       :: val
    type(any_t)                    :: item
    item = self%at(key)
    val = item%as_real64(default)
  end function dict_get_real64

  module function dict_get_logical_fn(self, key, default) result(val)
    class(dict_t), intent(in)     :: self
    class(*), intent(in)          :: key
    logical, intent(in), optional :: default
    logical                       :: val
    type(any_t)                   :: item
    item = self%at(key)
    val = item%as_logical(default)
  end function dict_get_logical_fn

  module function dict_get_str(self, key, default) result(val)
    class(dict_t), intent(in)              :: self
    class(*), intent(in)                   :: key
    character(len=*), intent(in), optional :: default
    type(string_t)                         :: val
    type(any_t)                            :: item
    item = self%at(key)
    val = item%as_string(default)
  end function dict_get_str

  module function dict_from_items(items, stat) result(res)
    type(list_t), intent(in)       :: items
    integer, intent(out), optional :: stat
    type(dict_t)                   :: res
    type(tuple_t)                  :: pair
    integer                        :: i, st

    if (present(stat)) stat = CONTAINER_OK
    do i = 1, items%len()
      call items%get(i, pair, st)
      if (st /= CONTAINER_OK .or. pair%len() /= 2) then
        if (present(stat)) stat = CONTAINER_ERR_VALUE
        return
      end if
      call res%set(pair%at(1), pair%at(2), st)
      if (st /= CONTAINER_OK) then
        if (present(stat)) stat = st
        return
      end if
    end do
  end function dict_from_items

  !--- Inspection ---

  module pure function dict_len(self) result(n)
    class(dict_t), intent(in) :: self
    integer                   :: n
    n = self%count_
  end function dict_len

  module pure function dict_is_empty(self) result(res)
    class(dict_t), intent(in) :: self
    logical                   :: res
    res = (self%count_ == 0)
  end function dict_is_empty

  module function dict_contains(self, key) result(found)
    class(dict_t), intent(in) :: self
    class(*), intent(in)      :: key
    logical                   :: found
    type(any_t)               :: k
    integer(i8)               :: h
    integer                   :: st, slot, eidx

    found = .false.
    if (self%count_ == 0) return
    k = any(key)
    h = k%hash(st)
    if (st /= CONTAINER_OK) return
    call dict_find_slot(self, k, h, slot, eidx)
    found = (eidx > 0)
  end function dict_contains

  module function dict_at(self, key, default) result(val)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    class(*), intent(in), optional :: default
    type(any_t)                    :: val
    type(any_t)                    :: k
    integer(i8)                    :: h
    integer                        :: st, slot, eidx

    if (self%count_ > 0) then
      k = any(key)
      h = k%hash(st)
      if (st == CONTAINER_OK) then
        call dict_find_slot(self, k, h, slot, eidx)
        if (eidx > 0) then
          val = self%entries_(eidx)%val
          return
        end if
      end if
    end if
    if (present(default)) val = any(default)
  end function dict_at

  module function dict_ref(self, key) result(ptr)
    class(dict_t), intent(in), target :: self
    class(*), intent(in)              :: key
    class(*), pointer                 :: ptr
    type(any_t)                       :: k
    integer(i8)                       :: h
    integer                           :: st, slot, eidx

    ptr => null()
    if (self%count_ == 0) return
    k = any(key)
    h = k%hash(st)
    if (st /= CONTAINER_OK) return
    call dict_find_slot(self, k, h, slot, eidx)
    if (eidx > 0) ptr => self%entries_(eidx)%val%ref()
  end function dict_ref

  module subroutine dict_get_raw(self, key, val, stat)
    class(dict_t), intent(in)          :: self
    class(*), intent(in)               :: key
    class(*), allocatable, intent(out) :: val
    integer, intent(out), optional     :: stat
    type(any_t)                        :: k
    integer(i8)                        :: h
    integer                            :: st, slot, eidx

    if (self%count_ == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if
    k = any(key)
    h = k%hash(st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call dict_find_slot(self, k, h, slot, eidx)
    if (eidx == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if
    call self%entries_(eidx)%val%get_raw(val, stat)
  end subroutine dict_get_raw

  !--- Typed getters ---

  module subroutine dict_get_i1(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    integer(i1), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = 0_i1
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_i1

  module subroutine dict_get_i2(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    integer(i2), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = 0_i2
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_i2

  module subroutine dict_get_i4(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    integer(i4), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = 0_i4
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_i4

  module subroutine dict_get_i8(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    integer(i8), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = 0_i8
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_i8

  module subroutine dict_get_r4(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    real(r4), intent(out)          :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = 0.0_r4
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_r4

  module subroutine dict_get_r8(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    real(r8), intent(out)          :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = 0.0_r8
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_r8

#ifdef FORTRAN_CONTAINER_HAS_REAL128
  module subroutine dict_get_r16(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    real(r16), intent(out)         :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = 0.0_r16
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_r16

  module subroutine dict_get_c16(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    complex(r16), intent(out)      :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = (0.0_r16, 0.0_r16)
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_c16
#endif

  module subroutine dict_get_c4(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    complex(r4), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = (0.0_r4, 0.0_r4)
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_c4

  module subroutine dict_get_c8(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    complex(r8), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = (0.0_r8, 0.0_r8)
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_c8

  module subroutine dict_get_logical(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    logical, intent(out)           :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = .false.
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_logical

  module subroutine dict_get_char(self, key, val, stat)
    class(dict_t), intent(in)                  :: self
    class(*), intent(in)                       :: key
    character(len=:), allocatable, intent(out) :: val
    integer, intent(out), optional             :: stat
    type(any_t)                                :: item
    integer                                    :: st

    val = ''
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_char

  module subroutine dict_get_string(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(string_t), intent(out)    :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    val = ''
    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_string

  module subroutine dict_get_any(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(any_t), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: k
    integer(i8)                    :: h
    integer                        :: st, slot, eidx

    if (self%count_ == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if
    k = any(key)
    h = k%hash(st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call dict_find_slot(self, k, h, slot, eidx)
    if (eidx == 0) then
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if
    val = self%entries_(eidx)%val
    if (present(stat)) stat = CONTAINER_OK
  end subroutine dict_get_any

  module subroutine dict_get_list(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(list_t), intent(out)      :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_list

  module subroutine dict_get_tuple(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(tuple_t), intent(out)     :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_tuple

  module subroutine dict_get_dict(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(dict_t), intent(out)      :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_dict

  module subroutine dict_get_set(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(set_t), intent(out)       :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_set

  module subroutine dict_get_deque(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(deque_t), intent(out)     :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_deque

  module subroutine dict_get_stack(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(stack_t), intent(out)     :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_stack

  module subroutine dict_get_queue(self, key, val, stat)
    class(dict_t), intent(in)      :: self
    class(*), intent(in)           :: key
    type(queue_t), intent(out)     :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: item
    integer                        :: st

    call dict_get_any(self, key, item, st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if
    call item%get(val, stat)
  end subroutine dict_get_queue

  !--- Mutators ---

  module subroutine dict_set(self, key, val, stat)
    class(dict_t), intent(inout)   :: self
    class(*), intent(in)           :: key
    class(*), intent(in)           :: val
    integer, intent(out), optional :: stat
    type(any_t)                    :: k, v
    integer(i8)                    :: h
    integer                        :: st, slot, eidx

    k = any(key)
    h = k%hash(st)
    if (st /= CONTAINER_OK) then
      if (present(stat)) stat = st
      return
    end if

    v = any(val)
    call dict_ensure_capacity(self)
    call dict_find_slot(self, k, h, slot, eidx)

    if (eidx > 0) then
      self%entries_(eidx)%val = v
    else
      if (self%indices_(slot) == SLOT_EMPTY) self%used_ = self%used_ + 1
      self%nentries_ = self%nentries_ + 1
      self%entries_(self%nentries_)%key   = k
      self%entries_(self%nentries_)%val   = v
      self%entries_(self%nentries_)%hash  = h
      self%entries_(self%nentries_)%alive = .true.
      self%indices_(slot) = self%nentries_
      self%count_ = self%count_ + 1
    end if

    if (present(stat)) stat = CONTAINER_OK
  end subroutine dict_set

  module subroutine dict_setdefault(self, key, default_val, val, stat)
    class(dict_t), intent(inout)       :: self
    class(*), intent(in)               :: key
    class(*), intent(in)               :: default_val
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    type(any_t)                        :: k
    integer(i8)                        :: h
    integer                            :: st, slot, eidx

    k = any(key)
    h = k%hash(st)
    if (st /= CONTAINER_OK) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = st
      return
    end if

    if (self%count_ > 0) then
      call dict_find_slot(self, k, h, slot, eidx)
      if (eidx > 0) then
        if (present(val)) val = self%entries_(eidx)%val
        if (present(stat)) stat = CONTAINER_OK
        return
      end if
    end if

    call self%set(k, default_val, st)
    if (present(val)) val = any(default_val)
    if (present(stat)) stat = st
  end subroutine dict_setdefault

  module subroutine dict_pop(self, key, val, stat)
    class(dict_t), intent(inout)       :: self
    class(*), intent(in)               :: key
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    type(any_t)                        :: k
    integer(i8)                        :: h
    integer                            :: st, slot, eidx

    if (self%count_ == 0) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if

    k = any(key)
    h = k%hash(st)
    if (st /= CONTAINER_OK) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = st
      return
    end if

    call dict_find_slot(self, k, h, slot, eidx)
    if (eidx == 0) then
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_KEY
      return
    end if

    if (present(val)) val = self%entries_(eidx)%val
    call self%entries_(eidx)%key%clear()
    call self%entries_(eidx)%val%clear()
    self%entries_(eidx)%alive = .false.
    self%indices_(slot) = SLOT_DUMMY
    self%count_ = self%count_ - 1
    if (present(stat)) stat = CONTAINER_OK
  end subroutine dict_pop

  module subroutine dict_popitem(self, key, val, stat)
    class(dict_t), intent(inout)       :: self
    type(any_t), intent(out), optional :: key
    type(any_t), intent(out), optional :: val
    integer, intent(out), optional     :: stat
    integer                            :: i, slot, eidx

    if (self%count_ == 0) then
      if (present(key)) key = none_val()
      if (present(val)) val = none_val()
      if (present(stat)) stat = CONTAINER_ERR_EMPTY
      return
    end if

    do i = self%nentries_, 1, -1
      if (self%entries_(i)%alive) then
        call dict_find_slot(self, self%entries_(i)%key, self%entries_(i)%hash, slot, eidx)
        if (present(key)) key = self%entries_(i)%key
        if (present(val)) val = self%entries_(i)%val
        call self%entries_(i)%key%clear()
        call self%entries_(i)%val%clear()
        self%entries_(i)%alive = .false.
        if (slot > 0) self%indices_(slot) = SLOT_DUMMY
        self%count_ = self%count_ - 1
        if (present(stat)) stat = CONTAINER_OK
        return
      end if
    end do

    if (present(stat)) stat = CONTAINER_ERR_EMPTY
  end subroutine dict_popitem

  module subroutine dict_erase(self, key, stat)
    class(dict_t), intent(inout)   :: self
    class(*), intent(in)           :: key
    integer, intent(out), optional :: stat
    call self%pop(key, stat=stat)
  end subroutine dict_erase

  module subroutine dict_clear(self)
    class(dict_t), intent(inout) :: self
    integer                      :: i

    if (allocated(self%entries_)) then
      do i = 1, self%nentries_
        if (self%entries_(i)%alive) then
          call self%entries_(i)%key%clear()
          call self%entries_(i)%val%clear()
          self%entries_(i)%alive = .false.
        end if
      end do
    end if
    if (allocated(self%indices_)) self%indices_ = SLOT_EMPTY
    self%count_    = 0
    self%nentries_ = 0
    self%used_     = 0
  end subroutine dict_clear

  module subroutine dict_update(self, other)
    class(dict_t), intent(inout) :: self
    type(dict_t), intent(in)     :: other
    type(dict_t)                 :: snap
    integer                      :: i, st

    if (other%count_ == 0) return
    ! Snapshot handles self-update safely
    snap = other%copy()
    do i = 1, snap%nentries_
      if (snap%entries_(i)%alive) then
        call self%set(snap%entries_(i)%key, snap%entries_(i)%val, st)
      end if
    end do
  end subroutine dict_update

  !--- Views, Copy & Formatting ---

  module function dict_keys(self) result(res)
    class(dict_t), intent(in) :: self
    type(list_t)              :: res
    integer                   :: i

    if (self%count_ == 0) return
    call res%reserve(self%count_)
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        call res%append(self%entries_(i)%key)
      end if
    end do
  end function dict_keys

  module function dict_values(self) result(res)
    class(dict_t), intent(in) :: self
    type(list_t)              :: res
    integer                   :: i

    if (self%count_ == 0) return
    call res%reserve(self%count_)
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        call res%append(self%entries_(i)%val)
      end if
    end do
  end function dict_values

  module function dict_items(self) result(res)
    class(dict_t), intent(in) :: self
    type(list_t)              :: res
    integer                   :: i

    if (self%count_ == 0) return
    call res%reserve(self%count_)
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        call res%append(tuple_of(self%entries_(i)%key, self%entries_(i)%val))
      end if
    end do
  end function dict_items

  module function dict_copy(self) result(res)
    class(dict_t), intent(in) :: self
    type(dict_t)              :: res
    integer                   :: i, st

    if (self%count_ == 0) return
    call dict_rehash(res, max(8, self%count_ * 2))
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        call res%set(self%entries_(i)%key, self%entries_(i)%val, st)
      end if
    end do
  end function dict_copy

  module recursive subroutine dict_append_repr(self, buf)
    class(dict_t), intent(in)     :: self
    type(string_t), intent(inout) :: buf
    integer                       :: i
    logical                       :: first

    call buf%append('{')
    first = .true.
    do i = 1, self%nentries_
      if (self%entries_(i)%alive) then
        if (.not. first) call buf%append(', ')
        call any_append_repr(self%entries_(i)%key, buf)
        call buf%append(': ')
        call any_append_repr(self%entries_(i)%val, buf)
        first = .false.
      end if
    end do
    call buf%append('}')
  end subroutine dict_append_repr

  module recursive function dict_repr(self) result(s)
    class(dict_t), intent(in) :: self
    type(string_t)            :: s
    s = ''
    call dict_append_repr(self, s)
  end function dict_repr

  !--- Operators ---

  recursive subroutine dict_assign_impl(lhs, rhs)
    class(dict_t), intent(inout) :: lhs
    class(dict_t), intent(in)    :: rhs
    integer                      :: new_cap, i, k, pos
    integer(i8)                  :: mask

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
          lhs%entries_(k)%key   = rhs%entries_(i)%key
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
        integer, allocatable            :: new_indices(:)
        type(dict_entry_t), allocatable :: new_entries(:)
        allocate(new_indices(new_cap))
        new_indices = SLOT_EMPTY
        allocate(new_entries(new_cap))
        k = 0
        do i = 1, rhs%nentries_
          if (rhs%entries_(i)%alive) then
            k = k + 1
            new_entries(k)%key   = rhs%entries_(i)%key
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
  end subroutine dict_assign_impl

  module recursive subroutine dict_assign_dict(lhs, rhs)
    class(dict_t), intent(inout) :: lhs
    class(dict_t), intent(in)    :: rhs
    call dict_assign_impl(lhs, rhs)
  end subroutine dict_assign_dict

  module function dict_merge(lhs, rhs) result(res)
    class(dict_t), intent(in) :: lhs, rhs
    type(dict_t)              :: res
    res = lhs%copy()
    call res%update(rhs)
  end function dict_merge

  module recursive function dict_eq(lhs, rhs) result(eq)
    class(dict_t), intent(in) :: lhs, rhs
    logical                   :: eq
    integer                   :: i, slot, eidx

    if (lhs%count_ /= rhs%count_) then
      eq = .false.
      return
    end if
    if (lhs%count_ == 0) then
      eq = .true.
      return
    end if

    do i = 1, lhs%nentries_
      if (lhs%entries_(i)%alive) then
        call dict_find_slot(rhs, lhs%entries_(i)%key, lhs%entries_(i)%hash, slot, eidx)
        if (eidx == 0) then
          eq = .false.
          return
        end if
        if (.not. (lhs%entries_(i)%val == rhs%entries_(eidx)%val)) then
          eq = .false.
          return
        end if
      end if
    end do
    eq = .true.
  end function dict_eq

  module recursive function dict_ne(lhs, rhs) result(ne)
    class(dict_t), intent(in) :: lhs, rhs
    logical                   :: ne
    ne = .not. dict_eq(lhs, rhs)
  end function dict_ne

  !--- DTIO ---

  module subroutine dict_write_formatted(dtv, unit, iotype, v_list, iostat, iomsg)
    class(dict_t), intent(in)       :: dtv
    integer, intent(in)             :: unit
    character(len=*), intent(in)    :: iotype
    integer, intent(in)             :: v_list(:)
    integer, intent(out)            :: iostat
    character(len=*), intent(inout) :: iomsg
    type(string_t)                  :: txt
    character(len=64)               :: fmt_str

    txt = ''
    call dict_append_repr(dtv, txt)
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
  end subroutine dict_write_formatted

end submodule container_dict
