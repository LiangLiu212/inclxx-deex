project(GEMINIXX CXX)

# Option to use the global random-number generator
cmake_dependent_option(INCL_DEEXCITATION_GEMINIXX_USER_RNG "If ON, GEMINI++ will use a user-supplied random-number generator. The user must provide GEMINI++ with an external function returning a double called geminixxuserrng." ON "INCL_DEEXCITATION_GEMINIXX" ON)

if(INCL_DEEXCITATION_GEMINIXX)
  # Make the include directories available to the top level
  set_property(DIRECTORY ../.. APPEND
    PROPERTY INCLUDE_DIRECTORIES
    ${CMAKE_CURRENT_SOURCE_DIR}/interface/include
    ${CMAKE_CURRENT_SOURCE_DIR}/upstream
  )
  include_directories(interface/include upstream)

  # User-provided random-number generator
  if(INCL_DEEXCITATION_GEMINIXX_USER_RNG)
    set_property(DIRECTORY ../.. APPEND PROPERTY COMPILE_DEFINITIONS GEMINIXX_USE_USER_RNG)
    add_definitions(-DGEMINIXX_USE_USER_RNG)
  endif(INCL_DEEXCITATION_GEMINIXX_USER_RNG)

  # GEMINIXX library and interface
  file(GLOB GEMINIXX_SRC upstream/*.cpp)
  # Clean up the list a bit
  list(REMOVE_ITEM GEMINIXX_SRC
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/gemini.cpp
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/Run.cpp
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/RunThick.cpp
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/testFusion.cpp
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/testDecay.cpp
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/testDecayROOT.cpp
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/testTheWidth.cpp
        ${CMAKE_CURRENT_SOURCE_DIR}/upstream/Fus.cpp
        )
  file(GLOB GEMINIXX_INTERFACE_SRC interface/src/*.cc)
  if(BUILD_SHARED_LIBRARY)
  add_library(GEMINIXX SHARED ${GEMINIXX_SRC} ${GEMINIXX_INTERFACE_SRC})
  else(BUILD_SHARED_LIBRARY)
  add_library(GEMINIXX ${GEMINIXX_SRC} ${GEMINIXX_INTERFACE_SRC})
  endif(BUILD_SHARED_LIBRARY)
  target_link_libraries(GEMINIXX DeExcitation)

endif(INCL_DEEXCITATION_GEMINIXX)
if(BUILD_SHARED_LIBRARY)
install(TARGETS GEMINIXX DESTINATION lib)
install(DIRECTORY upstream/ DESTINATION share/de-excitation/geminixx/upstream)
endif(BUILD_SHARED_LIBRARY)
