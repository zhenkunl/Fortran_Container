!> Private helper utilities for indexing, slicing, overflow-safe 61-bit hashing,
!> geometric capacity sizing, and Python-style string quoting.
submodule (container_types) container_helpers
  use string_type, only: string_t_ifx_ => string_t
  implicit none

  integer(i8), parameter :: MASK30 = 1073741823_i8          ! 2^30 - 1
  integer(i8), parameter :: MASK61 = 2305843009213693951_i8 ! 2^61 - 1
  integer(i8), parameter :: MULT1  = 2654435761_i8          ! < 2^32
  integer(i8), parameter :: MULT2  = 2246822519_i8          ! < 2^32
  integer(i8), parameter :: GOLDEN = 1640531527_i8          ! < 2^31
  integer(i8), parameter :: FNV_SEED = 1469598103934665603_i8

contains

  module pure function normalize_index(idx, n) result(norm)
    integer, intent(in) :: idx, n
    integer             :: norm

    if (n <= 0) then
      norm = 0
      return
    end if

    if (idx < 0) then
      norm = n + 1 + idx
    else
      norm = idx
    end if

    if (norm < 1 .or. norm > n) then
      norm = 0
    end if
  end function normalize_index

  module pure subroutine compute_slice_bounds(n, start, end, step, s, e, st, count)
    integer, intent(in)           :: n
    integer, intent(in), optional :: start, end, step
    integer, intent(out)          :: s, e, st, count

    st = 1
    if (present(step)) st = step

    if (st == 0 .or. n <= 0) then
      s = 1
      e = 0
      count = 0
      return
    end if

    if (st > 0) then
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
      if (s > e .or. s > n .or. e < 1) then
        count = 0
      else
        count = (e - s) / st + 1
      end if
    else
      s = n
      e = 1
      if (present(start)) then
        s = start
        if (s < 0) s = n + 1 + s
        if (s > n) s = n
      end if
      if (present(end)) then
        e = end
        if (e < 0) e = n + 1 + e
        if (e < 1) e = 1
      end if
      if (s < e .or. s < 1 .or. e > n) then
        count = 0
      else
        count = (s - e) / (-st) + 1
      end if
    end if
  end subroutine compute_slice_bounds

  module pure function hash_mix_i8(x) result(h)
    integer(i8), intent(in) :: x
    integer(i8)             :: h
    integer(i8)             :: z, lo, hi

    z  = iand(ieor(x, ishft(x, -31)), MASK61)
    lo = iand(z, MASK30)
    hi = iand(ishft(z, -30), MASK30)
    z  = iand(ieor(lo * MULT1, ishft(hi * MULT2, 1)), MASK61)
    z  = iand(ieor(z, ishft(z, -29)), MASK61)
    lo = iand(z, MASK30)
    hi = iand(ishft(z, -30), MASK30)
    h  = iand(ieor(lo * MULT2, hi * MULT1), MASK61)
  end function hash_mix_i8

  module pure function hash_combine_i8(seed, val) result(h)
    integer(i8), intent(in) :: seed, val
    integer(i8)             :: h
    integer(i8)             :: s, v, mixed

    s = iand(seed, MASK61)
    v = iand(val, MASK61)
    mixed = v + GOLDEN + ishft(iand(s, MASK30), 6) + ishft(s, -2)
    h = hash_mix_i8(ieor(s, mixed))
  end function hash_combine_i8

  module pure function hash_bytes_char(s) result(h)
    character(len=*), intent(in) :: s
    integer(i8)                  :: h
    integer                      :: i, n
    integer(i8)                  :: b

    n = len(s)
    h = hash_mix_i8(ieor(FNV_SEED, int(n, i8)))
    do i = 1, n
      b = int(iachar(s(i:i)), i8)
      h = hash_combine_i8(h, b)
    end do
  end function hash_bytes_char

  module pure function next_capacity(current, required) result(cap)
    integer, intent(in) :: current, required
    integer             :: cap

    if (required <= current) then
      cap = current
      return
    end if

    cap = max(8, current)
    do while (cap < required)
      if (cap > huge(cap) / 2) then
        cap = required
        exit
      end if
      cap = cap * 2
    end do
  end function next_capacity

  module pure function quote_repr_string(s) result(out)
    character(len=*), intent(in)  :: s
    type(string_t)                :: out
    character(len=1), parameter   :: BS = achar(92)
    character(len=:), allocatable :: buf
    character(len=1)              :: ch
    integer                       :: i, n, extra, pos

    n = len(s)
    extra = 0
    do i = 1, n
      ch = s(i:i)
      if (ch == "'" .or. ch == BS .or. ch == achar(10) .or. &
          ch == achar(9) .or. ch == achar(13)) then
        extra = extra + 1
      end if
    end do

    allocate(character(len=n + extra + 2) :: buf)
    buf(1:1) = "'"
    pos = 2
    do i = 1, n
      ch = s(i:i)
      if (ch == "'") then
        buf(pos:pos + 1) = BS // "'"
        pos = pos + 2
      else if (ch == BS) then
        buf(pos:pos + 1) = BS // BS
        pos = pos + 2
      else if (ch == achar(10)) then
        buf(pos:pos + 1) = BS // 'n'
        pos = pos + 2
      else if (ch == achar(9)) then
        buf(pos:pos + 1) = BS // 't'
        pos = pos + 2
      else if (ch == achar(13)) then
        buf(pos:pos + 1) = BS // 'r'
        pos = pos + 2
      else
        buf(pos:pos) = ch
        pos = pos + 1
      end if
    end do
    buf(pos:pos) = "'"
    out = string_t(buf)
  end function quote_repr_string

end submodule container_helpers
