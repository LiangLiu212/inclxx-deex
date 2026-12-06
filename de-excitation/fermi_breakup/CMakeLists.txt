project(FERMI_BREAKUP CXX)

if(INCL_DEEXCITATION_FERMI_BREAKUP)
  # Make the include directories available to the top level
  set_property(DIRECTORY ../.. APPEND
    PROPERTY INCLUDE_DIRECTORIES
    ${CMAKE_CURRENT_SOURCE_DIR}/upstream/include
    ${CMAKE_CURRENT_SOURCE_DIR}/interface/include
  )
  set_property(DIRECTORY .. APPEND
    PROPERTY INCLUDE_DIRECTORIES
    ${CMAKE_CURRENT_SOURCE_DIR}/interface/include
  )
  include_directories(upstream/include/ interface/include/)

  # FERMI_BREAKUP library and interface
  file(GLOB FERMI_BREAKUP_SRC upstream/src/*.cc)
  file(GLOB FERMI_BREAKUP_INTERFACE_SRC interface/src/*.cc)
  if(BUILD_SHARED_LIBRARY)
  add_library(FERMI_BREAKUP SHARED ${FERMI_BREAKUP_SRC} ${FERMI_BREAKUP_INTERFACE_SRC})
  else(BUILD_SHARED_LIBRARY)
  add_library(FERMI_BREAKUP ${FERMI_BREAKUP_SRC} ${FERMI_BREAKUP_INTERFACE_SRC})
  endif(BUILD_SHARED_LIBRARY)

endif(INCL_DEEXCITATION_FERMI_BREAKUP)
if(BUILD_SHARED_LIBRARY)
install(TARGETS FERMI_BREAKUP DESTINATION lib)
endif(BUILD_SHARED_LIBRARY)
