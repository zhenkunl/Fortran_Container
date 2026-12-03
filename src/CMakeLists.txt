set(dir "${CMAKE_CURRENT_SOURCE_DIR}")

set(
  srcs
  "${dir}/container_types.F90"
  "${dir}/submodules/container_helpers.F90"
  "${dir}/submodules/container_any.F90"
  "${dir}/submodules/container_list.F90"
  "${dir}/submodules/container_tuple.F90"
  "${dir}/submodules/container_dict.F90"
  "${dir}/submodules/container_set.F90"
  "${dir}/submodules/container_deque.F90"
  "${dir}/container.F90"
)

set(
  MODULE_OUTPUT_DIR
  "${CMAKE_CURRENT_BINARY_DIR}/include"
)

add_library(
  "${PROJECT_NAME}-lib"
  ${srcs}
)

if(APPLE)
  set(_relocatable_rpath "@loader_path")
else()
  set(_relocatable_rpath "$ORIGIN")
endif()

set_target_properties(
  "${PROJECT_NAME}-lib"
  PROPERTIES
  POSITION_INDEPENDENT_CODE TRUE
  OUTPUT_NAME "${PROJECT_NAME}"
  VERSION "${PROJECT_VERSION}"
  SOVERSION "${PROJECT_VERSION_MAJOR}"
  Fortran_MODULE_DIRECTORY "${MODULE_OUTPUT_DIR}"
  INSTALL_RPATH "${_relocatable_rpath}"
)

if(FORTRAN_CONTAINER_HAS_REAL128)
  target_compile_definitions(
    "${PROJECT_NAME}-lib"
    PUBLIC
    FORTRAN_CONTAINER_HAS_REAL128
  )
endif()

target_link_libraries(
  "${PROJECT_NAME}-lib"
  PUBLIC
  $<BUILD_INTERFACE:fortran_string::fortran_string>
)

target_include_directories(
  "${PROJECT_NAME}-lib"
  INTERFACE
  $<BUILD_INTERFACE:${MODULE_OUTPUT_DIR}>
  $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>
)

if(INSTALL_PROJECT)
  install(
    TARGETS
    "${PROJECT_NAME}-lib"
    EXPORT
    "${PROJECT_NAME}-targets"
    LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}"
    ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}"
  )
  install(
    FILES
    "${MODULE_OUTPUT_DIR}/container.mod"
    "${MODULE_OUTPUT_DIR}/container_types.mod"
    DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
  )
endif()
