project(ABLAXX LANGUAGES C CXX)
cmake_minimum_required(VERSION 3.11 FATAL_ERROR)

# Option to use the global random-number generator
cmake_dependent_option(INCL_DEEXCITATION_ABLAXX_USER_RNG "If ON, ABLAXX will use a user-supplied random-number generator. The user must provide ABLA++ with an external function returning a double called ablaxxuserrng." ON "INCL_DEEXCITATION_ABLAXX" ON)

if(INCL_DEEXCITATION_ABLAXX)

  # Make the include directories available to the top level
  set_property(DIRECTORY ../.. APPEND
    PROPERTY INCLUDE_DIRECTORIES
    ${CMAKE_CURRENT_SOURCE_DIR}/interface/include
    ${CMAKE_CURRENT_SOURCE_DIR}/upstream/include
  )
  include_directories(interface/include upstream/include)

  # ABLAXX library
  file (GLOB ABLAXX_SRC upstream/src/*.cc interface/src/*.cc)
  if(BUILD_SHARED_LIBRARY)
  add_library(ABLAXX SHARED ${ABLAXX_SRC})
  else(BUILD_SHARED_LIBRARY)
  add_library(ABLAXX ${ABLAXX_SRC})
  endif(BUILD_SHARED_LIBRARY)
  target_link_libraries(ABLAXX DeExcitation)

endif(INCL_DEEXCITATION_ABLAXX)
if(BUILD_SHARED_LIBRARY)
install(TARGETS ABLAXX DESTINATION lib)
endif(BUILD_SHARED_LIBRARY)
