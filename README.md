# Fortran_Container

A modern, pure Fortran 2008 Python-like heterogeneous container library (`any_t`, `list_t`, `tuple_t`, `dict_t`, `set_t`, `deque_t`, `stack_t`, `queue_t`).

## Highlights

- **Truly Python-like heterogeneous containers**: Powered by an unlimited-polymorphic `any_t` value box (`class(*), allocatable`), a single container can hold mixed scalars (`int8..64`, `real32..128`, `complex32..128`, `logical`), strings (`character(*)` / `string_t`), nested containers (`list_t`, `tuple_t`, `dict_t`, `set_t`, `deque_t`, `stack_t`, `queue_t`), and arbitrary user-defined derived types.
- **Memory-safe value semantics by default**: Uninitialized containers are valid empty containers (`[]`, `()`, `{}`, `set()`, `deque([])`). All storage uses Fortran `allocatable` components with automatic recursive deallocation and deep-copy isolation.
- **Pythonic 1-based & negative indexing**: `at(idx)`, `get(idx, val)`, `get_int/get_real64/get_str(idx)`, `set(idx, val)`, and `slice(start, end, step)` support negative indices (`-1` = last element) and safe bounds checking without out-of-bounds crashes.
- **Full container suite**:
  - `any_t` & `hashable_t`: Dynamic value box + abstract interface enabling user derived types as `dict_t` keys and `set_t` elements.
  - `list_t`: Dynamically resizing array with `append`, `extend`, `insert`, `pop`, `remove`, `erase`, `slice`, `reverse`, stable merge `sort`, `//`, `*`, and lexicographical comparisons.
  - `tuple_t`: Immutable sequence with `unpack`, `slice`, recursive `hash`, and lexicographical comparisons (hashable when all elements are hashable, usable as `dict_t` keys).
  - `dict_t`: Python 3.7+ style insertion-ordered compact open-addressing hash table with automatic tombstone compaction, `setdefault`, `pop`, `popitem`, `keys`, `values`, `items`, `update`, `//` merge, and order-independent `==`.
  - `set_t`: Insertion-ordered hash set with set algebra (`union`/`+`, `intersection`/`*`, `difference`/`-`, `symmetric_difference`, `is_subset`/`<=`/`<`, `is_superset`/`>=`/`>`, `is_disjoint`).
  - `deque_t`, `stack_t`, `queue_t`: O(1) circular ring-buffer deque with optional `maxlen` ring semantics and `rotate(n)`, plus LIFO `stack_t` and FIFO `queue_t`.
- **Complete DTIO formatting**: `print '(dt)', container` renders clean Python-style `repr()` output (e.g., `[1, 'hello', (2, 3), {'a': {4, 5}}]`).
- **Cross-compiler Fortran 2008**: Modular `src/submodules/` layout verified in CI across `gfortran` (13/14/macOS), Intel `ifx`, and LLVM `flang`.

## Building & Testing

Requires CMake >= 3.12 and a Fortran 2008 compiler (`gfortran`, `ifx`, `ifort`, `nvfortran`, or `flang`).

```bash
git clone --recursive https://github.com/zhenkunl/Fortran_Container
cd Fortran_Container

# Configure and build (Debug with runtime checks)
cmake -B build -DCMAKE_BUILD_TYPE=Debug -DBUILD_TESTING=ON
cmake --build build -j

# Run test suite
ctest --test-dir build --output-on-failure

# Install
cmake --install build --prefix /usr/local
```

> CMake automatically checks `find_package(fortran_string 2.0)` first and falls back to the bundled `lib/Fortran_String` submodule. Tests similarly use `find_package(fortran_unittest 2.0)` or the bundled `lib/Fortran_UnitTest` submodule.

### Using in Your CMake Project

```cmake
find_package(fortran_container REQUIRED)
target_link_libraries(my_app PRIVATE fortran_container::fortran_container)
```

## Quick Start

```fortran
program demo
  use iso_fortran_env, only: r8 => real64
  use container, only: any_t, list_t, tuple_t, dict_t, set_t, deque_t, &
                       list_of, tuple_of, set_of
  implicit none

  type(list_t)  :: lst, rev
  type(tuple_t) :: coord
  type(dict_t)  :: cfg
  type(set_t)   :: s1, s2
  type(deque_t) :: dq
  type(any_t)   :: a, b
  integer       :: st

  ! Heterogeneous list with negative indexing & slicing
  lst = list_of(1, 'Fortran', 3.14_r8, .true.)
  call lst%append(tuple_of(10, 20))
  rev = lst%slice(step=-1)
  print '(dt)', lst               ! [1, 'Fortran', 3.14, True, (10, 20)]
  print *, lst%get_int(1), lst%get_real64(3)

  ! Immutable tuple & unpacking
  coord = tuple_of('grid', 42)
  call coord%unpack(a, b, stat=st)

  ! Insertion-ordered hash dict (supports string, integer, tuple & custom hashable keys)
  call cfg%set('solver', 'gmres')
  call cfg%set('tol', 1.0e-8_r8)
  call cfg%set(tuple_of(1, 2), lst)
  print '(dt)', cfg

  ! Hash set with set algebra operators
  s1 = set_of(1, 2, 3)
  s2 = set_of(3, 4, 5)
  print '(dt)', s1 + s2           ! union:        {1, 2, 3, 4, 5}
  print '(dt)', s1 * s2           ! intersection: {3}
  print '(dt)', s1 - s2           ! difference:   {1, 2}

  ! Bounded O(1) ring-buffer deque
  call dq%init(maxlen=3)
  call dq%append(1); call dq%append(2); call dq%append(3); call dq%append(4)
  print '(dt)', dq                ! deque([2, 3, 4], maxlen=3)
end program demo
```

## API Overview

| Type | Key Constructors & Procedures |
| :--- | :--- |
| **`any_t`** | `any(val)`, `none_val()`, `=`, `==`, `/=`, `<`, `<=`, `>`, `>=`, `is_none/int/real/complex/logical/string/list/tuple/dict/set/deque/stack/queue/hashable()`, `type_name()`, `get(val, [stat])`, `get_raw(val, [stat])`, `ref()`, `as_int/int64/real/real64/complex/complex64/logical/string/list/tuple/dict/set/deque/stack/queue()`, `hash([stat])`, `repr()`, `str()`, `clear()`, `write(formatted)` |
| **`hashable_t`** | Abstract base type with deferred `equals(other)`, `hash()`, `repr()` for custom `dict_t` keys and `set_t` elements |
| **`list_t`** | `list([arr/tuple])`, `list_of([a1..a12])`, `len()`, `capacity()`, `is_empty()`, `at(i)`, `front()`, `back()`, `get(i, val, [stat])`, `get_int/int64/real/real64/logical/str(i, [default])`, `ref(i)`, `get_raw(i, val, [stat])`, `contains(v)`, `index(v, [start], [end])`, `count(v)`, `append(v)`, `extend(...)`, `insert(i, v)`, `set(i, v, [stat])`, `pop([i], [val], [stat])`, `remove(v, [stat])`, `erase(s, [e], [stat])`, `clear()`, `reverse()`, `sort([reverse], [stat])`, `reserve(cap)`, `shrink_to_fit()`, `copy()`, `slice([s], [e], [st])`, `to_tuple()`, `//`, `*`, `==`, `/=`, `<`, `<=`, `>`, `>=`, `repr()`, `write(formatted)` |
| **`tuple_t`** | `tuple([arr/list])`, `tuple_of([a1..a12])`, `len()`, `is_empty()`, `at(i)`, `front()`, `back()`, `get(i, val, [stat])`, `get_int/int64/real/real64/logical/str(i, [default])`, `ref(i)`, `get_raw(i, val, [stat])`, `contains(v)`, `index(v, [start], [end])`, `count(v)`, `slice([s], [e], [st])`, `unpack(a1, [a2..a8], [stat])`, `to_list()`, `is_hashable()`, `hash([stat])`, `//`, `*`, `==`, `/=`, `<`, `<=`, `>`, `>=`, `repr()`, `write(formatted)` |
| **`dict_t`** | `dict([items_list])`, `len()`, `is_empty()`, `contains(k)`, `at(k, [default])`, `get(k, val, [stat])`, `get_int/int64/real/real64/logical/str(k, [default])`, `ref(k)`, `get_raw(k, val, [stat])`, `set(k, v, [stat])`, `setdefault(k, def, [val], [stat])`, `pop(k, [val], [stat])`, `popitem([key], [val], [stat])`, `erase(k, [stat])`, `clear()`, `update(other)`, `keys()`, `values()`, `items()`, `copy()`, `//` (merge), `==`, `/=`, `repr()`, `write(formatted)` |
| **`set_t`** | `set([arr/list/tuple])`, `set_of([a1..a12])`, `len()`, `is_empty()`, `contains(v)`, `add(v, [stat])`, `remove(v, [stat])`, `discard(v)`, `pop([val], [stat])`, `clear()`, `update(other)`, `union(o)` / `+`, `intersection(o)` / `*`, `difference(o)` / `-`, `symmetric_difference(o)`, `is_subset(o)` / `<=` / `<`, `is_superset(o)` / `>=` / `>`, `is_disjoint(o)`, `copy()`, `to_list()`, `to_tuple()`, `==`, `/=`, `repr()`, `write(formatted)` |
| **`deque_t`** | `deque([arr/list/tuple], [maxlen])`, `deque_of([a1..a12])`, `init([maxlen], [stat])`, `len()`, `maxlen()`, `is_empty()`, `is_full()`, `at(i)`, `front()`, `back()`, `ref(i)`, `get(i, val, [stat])`, `get_int/int64/real64/str(i, [default])`, `set(i, v, [stat])`, `append(v)`, `append_left(v)`, `extend(o)`, `extend_left(o)`, `pop([val], [stat])`, `pop_left([val], [stat])`, `rotate([n])`, `reverse()`, `contains(v)`, `count(v)`, `remove(v, [stat])`, `clear()`, `copy()`, `to_list()`, `to_tuple()`, `==`, `/=`, `repr()`, `write(formatted)` |
| **`stack_t`** | `len()`, `is_empty()`, `push(v)`, `pop([val], [stat])`, `top()` / `peek()`, `clear()`, `copy()`, `to_list()`, `==`, `/=`, `repr()`, `write(formatted)` |
| **`queue_t`** | `len()`, `is_empty()`, `push(v)` / `enqueue(v)`, `pop([val], [stat])` / `dequeue([val], [stat])`, `front()` / `peek()`, `back()`, `clear()`, `copy()`, `to_list()`, `==`, `/=`, `repr()`, `write(formatted)` |

## Error Status Codes

All fallible subroutines accept an optional `integer, intent(out), optional :: stat`:

| Constant | Meaning |
| :--- | :--- |
| `CONTAINER_OK` (`0`) | Operation succeeded |
| `CONTAINER_ERR_INDEX` (`1`) | Index out of bounds |
| `CONTAINER_ERR_KEY` (`2`) | Key or element not found |
| `CONTAINER_ERR_TYPE` (`3`) | Type mismatch or incomparable values |
| `CONTAINER_ERR_EMPTY` (`4`) | Operation on an empty container |
| `CONTAINER_ERR_UNHASHABLE` (`5`) | Attempted to hash a mutable or non-hashable value |
| `CONTAINER_ERR_UNPACK` (`6`) | Tuple unpack length mismatch |
| `CONTAINER_ERR_VALUE` (`7`) | Invalid argument value (e.g., negative `maxlen`) |

## Project Layout

```text
src/
├── container.F90                      # Public entry-point module (`use container`)
├── container_types.F90                # Type definitions, status codes & interfaces
└── submodules/
    ├── container_helpers.F90          # Indexing, slicing, overflow-safe 61-bit hash & quoting
    ├── container_any.F90              # `any_t` value box, equality, hashing & DTIO
    ├── container_list.F90             # Mutable dynamic sequence `list_t`
    ├── container_tuple.F90            # Immutable hashable sequence `tuple_t`
    ├── container_dict.F90             # Insertion-ordered compact hash table `dict_t`
    ├── container_set.F90              # Insertion-ordered hash set `set_t`
    └── container_deque.F90            # Ring-buffer `deque_t`, `stack_t` & `queue_t`
test/                                  # Fortran_UnitTest + CTest suite
```
