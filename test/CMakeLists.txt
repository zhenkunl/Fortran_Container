# Prefer installed fortran_unittest >= 2.0, otherwise build from bundled submodule
find_package(fortran_unittest 2.0 QUIET)
if(fortran_unittest_FOUND)
  set(UNITTEST_TARGET fortran_unittest::fortran_unittest)
elseif(EXISTS "${CMAKE_SOURCE_DIR}/lib/Fortran_UnitTest/src/unittest.F90")
  set(_ut_dir "${CMAKE_SOURCE_DIR}/lib/Fortran_UnitTest")
  set(_ut_mod_dir "${CMAKE_CURRENT_BINARY_DIR}/unittest_include")
  add_library(
    fortran_unittest_bundled STATIC
    "${_ut_dir}/src/unittest_types.F90"
    "${_ut_dir}/src/submodules/unittest_lifecycle.F90"
    "${_ut_dir}/src/submodules/unittest_assert_scalar.F90"
    "${_ut_dir}/src/submodules/unittest_assert_near.F90"
    "${_ut_dir}/src/submodules/unittest_assert_relational.F90"
    "${_ut_dir}/src/submodules/unittest_assert_string.F90"
    "${_ut_dir}/src/submodules/unittest_assert_array.F90"
    "${_ut_dir}/src/submodules/unittest_report.F90"
    "${_ut_dir}/src/submodules/unittest_cli.F90"
    "${_ut_dir}/src/unittest.F90"
  )
  set_target_properties(
    fortran_unittest_bundled
    PROPERTIES
    Fortran_MODULE_DIRECTORY "${_ut_mod_dir}"
  )
  if(FORTRAN_CONTAINER_HAS_REAL128)
    target_compile_definitions(fortran_unittest_bundled PUBLIC FORTRAN_UNITTEST_HAS_REAL128)
  endif()
  target_link_libraries(fortran_unittest_bundled PUBLIC fortran_string::fortran_string)
  target_include_directories(
    fortran_unittest_bundled
    INTERFACE
    "${_ut_mod_dir}"
    "${_ut_dir}/include"
  )
  set(UNITTEST_TARGET fortran_unittest_bundled)
else()
  message(FATAL_ERROR
    "fortran_unittest >= 2.0 not found. Install Fortran_UnitTest or run: "
    "git submodule update --init"
  )
endif()

set(
  test_names
  test_any
  test_list
  test_tuple
  test_dict
  test_set
  test_deque_stack_queue
  test_nested_and_custom
)

foreach(test_name IN LISTS test_names)
  add_executable(${test_name} "${CMAKE_CURRENT_SOURCE_DIR}/${test_name}.F90")
  target_link_libraries(${test_name} PRIVATE ${PROJECT_NAME} ${UNITTEST_TARGET})
  add_test(NAME ${test_name} COMMAND ${test_name})
endforeach()
