project(SMM Fortran C CXX)

# Option to use the global random-number generator
cmake_dependent_option(INCL_DEEXCITATION_SMM_USER_RNG "If ON, SMM will use a user-supplied random-number generator. The user must provide SMM with a real*4 Fortran function called SMMuserrng." ON "INCL_DEEXCITATION_SMM" ON)

if(INCL_DEEXCITATION_SMM)
  # Make the include directories available to the top level
  set_property(DIRECTORY ../.. APPEND
    PROPERTY INCLUDE_DIRECTORIES
    ${CMAKE_CURRENT_SOURCE_DIR}/interface/include
  )
  include_directories(interface/include)

  # User-provided random-number generator
  if(INCL_DEEXCITATION_SMM_USER_RNG)
    set_property(DIRECTORY ../.. APPEND PROPERTY COMPILE_DEFINITIONS SMM_USE_USER_RNG)
    add_definitions(-DSMM_USE_USER_RNG)
  endif(INCL_DEEXCITATION_SMM_USER_RNG)

  # SMM library and interface
  file(GLOB SMM_SRC upstream/src/*.F)
  file(GLOB SMM_INTERFACE_SRC interface/src/*.cc)
  if(BUILD_SHARED_LIBRARY)
  add_library(SMM SHARED ${SMM_SRC} ${SMM_INTERFACE_SRC})
  else(BUILD_SHARED_LIBRARY)
  add_library(SMM ${SMM_SRC} ${SMM_INTERFACE_SRC})
  endif(BUILD_SHARED_LIBRARY)
  target_link_libraries(SMM DeExcitation)

endif(INCL_DEEXCITATION_SMM)
if(BUILD_SHARED_LIBRARY)
install(TARGETS SMM DESTINATION lib)
endif(BUILD_SHARED_LIBRARY)
