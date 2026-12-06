project(ABLA07 Fortran C CXX)

# Option to use the global random-number generator
cmake_dependent_option(INCL_DEEXCITATION_ABLA07_USER_RNG "If ON, ABLA07 will use a user-supplied random-number generator. The user must provide ABLA07 with a real*4 Fortran function called abla07userrng." ON "INCL_DEEXCITATION_ABLA07" ON)

if(INCL_DEEXCITATION_ABLA07)
  # Make the include directories available to the top level
  set_property(DIRECTORY ../.. APPEND
    PROPERTY INCLUDE_DIRECTORIES
    ${CMAKE_CURRENT_SOURCE_DIR}/interface/include
  )
  include_directories(interface/include)

  # User-provided random-number generator
  if(INCL_DEEXCITATION_ABLA07_USER_RNG)
    set_property(DIRECTORY ../.. APPEND PROPERTY COMPILE_DEFINITIONS ABLA07_USE_USER_RNG)
    add_definitions(-DABLA07_USE_USER_RNG)
  endif(INCL_DEEXCITATION_ABLA07_USER_RNG)

  # ABLA07 library and interface
  file(GLOB ABLA07_SRC upstream/src/*.f upstream/src/*.for upstream/src/*.F)
  file(GLOB ABLA07_INTERFACE_SRC interface/src/*.cc)
  if(BUILD_SHARED_LIBRARY)
  add_library(ABLA07 SHARED ${ABLA07_SRC} ${ABLA07_INTERFACE_SRC})
  else(BUILD_SHARED_LIBRARY)
  add_library(ABLA07 ${ABLA07_SRC} ${ABLA07_INTERFACE_SRC})
  endif(BUILD_SHARED_LIBRARY)
  target_link_libraries(ABLA07 DeExcitation)

endif(INCL_DEEXCITATION_ABLA07)
if(BUILD_SHARED_LIBRARY)
install(TARGETS ABLA07 DESTINATION lib)
install(DIRECTORY upstream/tables/ DESTINATION share/de-excitation/abla07/upstream/tables)
endif(BUILD_SHARED_LIBRARY)
