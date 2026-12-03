!> Public entry-point module for the Fortran_Container library.
!>
!> Re-exports all container types, constructors, and status constants while
!> keeping internal implementation details private.
module container
  use container_types, only: hashable_t, any_t, list_t, tuple_t, dict_t, set_t, &
                             deque_t, stack_t, queue_t, &
                             any, none_val, list, list_of, tuple, tuple_of, &
                             dict, set, set_of, deque, deque_of, &
                             CONTAINER_OK, CONTAINER_ERR_INDEX, CONTAINER_ERR_KEY, &
                             CONTAINER_ERR_TYPE, CONTAINER_ERR_EMPTY, &
                             CONTAINER_ERR_UNHASHABLE, CONTAINER_ERR_UNPACK, &
                             CONTAINER_ERR_VALUE
  implicit none
  private

  public :: hashable_t, any_t, list_t, tuple_t, dict_t, set_t, deque_t, stack_t, queue_t
  public :: any, none_val, list, list_of, tuple, tuple_of, dict, set, set_of, deque, deque_of
  public :: CONTAINER_OK, CONTAINER_ERR_INDEX, CONTAINER_ERR_KEY, &
            CONTAINER_ERR_TYPE, CONTAINER_ERR_EMPTY, CONTAINER_ERR_UNHASHABLE, &
            CONTAINER_ERR_UNPACK, CONTAINER_ERR_VALUE
end module container
