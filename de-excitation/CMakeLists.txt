project(DeExcitation Fortran C CXX)
include(CMakeDependentOption)

# Function to generate the name of the model from the subdirectory
function(get_model_name_from_subdirectory VAR SUBDIRECTORY)
  # Get the model name
  get_filename_component(RELATIVE_SUBDIRECTORY ${SUBDIRECTORY} NAME)
  string(TOUPPER ${RELATIVE_SUBDIRECTORY} MODEL)
  set(${VAR} "${MODEL}" PARENT_SCOPE)
endfunction(get_model_name_from_subdirectory VAR SUBDIRECTORY)

# Function to add definitions for a generic de-excitation model
function(add_defs_deexcitation_model SUBDIRECTORY)
  get_model_name_from_subdirectory(MODEL "${SUBDIRECTORY}")

  get_filename_component(RELATIVE_SUBDIRECTORY ${SUBDIRECTORY} NAME)
  message(STATUS "Adding definitions for the de-excitation subdirectory ${RELATIVE_SUBDIRECTORY} (model name ${MODEL})...")
  set(OPTION_NAME INCL_DEEXCITATION_${MODEL})
  set(ACTIVATE_FILE "${SUBDIRECTORY}/.activate")
  if(EXISTS "${ACTIVATE_FILE}" OR MODEL STREQUAL FERMI_BREAKUP)
    set(DEFAULT_VALUE "ON")
  else(EXISTS "${ACTIVATE_FILE}" OR MODEL STREQUAL FERMI_BREAKUP)
    set(DEFAULT_VALUE "OFF")
  endif(EXISTS "${ACTIVATE_FILE}" OR MODEL STREQUAL FERMI_BREAKUP)
  cmake_dependent_option(${OPTION_NAME} "Support for the ${MODEL} de-excitation code (must be obtained separately)" ${DEFAULT_VALUE} "INCL_DEEXCITATION_USE" OFF)

  if(INCL_DEEXCITATION_${MODEL})
    # Set the compile definitions for the top level
    set(DEEXCITATION_LINK_LIBRARIES ${MODEL} ${DEEXCITATION_LINK_LIBRARIES} CACHE INTERNAL "")
    set_property(DIRECTORY .. APPEND PROPERTY COMPILE_DEFINITIONS INCL_DEEXCITATION_${MODEL})
    add_definitions(-DINCL_DEEXCITATION_${MODEL})
    # Add the model directory to the directories to be exported by `make
    # dist'
    file(RELATIVE_PATH RELATIVE_PROJECT_SUBDIRECTORY "${CMAKE_SOURCE_DIR}" "${SUBDIRECTORY}")
    set(DEEXCITATION_SOURCE_DIRECTORIES "${RELATIVE_PROJECT_SUBDIRECTORY}" ${DEEXCITATION_SOURCE_DIRECTORIES} CACHE INTERNAL "")
  endif(INCL_DEEXCITATION_${MODEL})

endfunction(add_defs_deexcitation_model SUBDIRECTORY)

# Function to add a generic de-excitation model
function(add_deexcitation_model SUBDIRECTORY)
  get_model_name_from_subdirectory(MODEL "${SUBDIRECTORY}")

  get_filename_component(RELATIVE_SUBDIRECTORY ${SUBDIRECTORY} NAME)
  message(STATUS "Adding de-excitation subdirectory ${RELATIVE_SUBDIRECTORY} (model name ${MODEL})...")
  # Add the thing
  add_subdirectory(${RELATIVE_SUBDIRECTORY})

  # Set the build directory and the dependencies
  if(INCL_DEEXCITATION_${MODEL})
    set_target_properties(${MODEL} PROPERTIES ARCHIVE_OUTPUT_DIRECTORY build/)
  endif(INCL_DEEXCITATION_${MODEL})

endfunction(add_deexcitation_model SUBDIRECTORY)

# Add Fermi break-up definitions
add_defs_deexcitation_model("${CMAKE_CURRENT_SOURCE_DIR}/fermi_breakup")

# Add definitions for all the other existing subdirectories
file(GLOB SUBDIRECTORIES *)
list(REMOVE_ITEM SUBDIRECTORIES "${CMAKE_CURRENT_SOURCE_DIR}/CMakeFiles")
list(REMOVE_ITEM SUBDIRECTORIES "${CMAKE_CURRENT_SOURCE_DIR}/include")
list(REMOVE_ITEM SUBDIRECTORIES "${CMAKE_CURRENT_SOURCE_DIR}/src")
list(REMOVE_ITEM SUBDIRECTORIES "${CMAKE_CURRENT_SOURCE_DIR}/fermi_breakup")
foreach(SUBDIRECTORY ${SUBDIRECTORIES})
  if(IS_DIRECTORY ${SUBDIRECTORY})
    add_defs_deexcitation_model("${SUBDIRECTORY}")
  endif(IS_DIRECTORY ${SUBDIRECTORY})
endforeach(SUBDIRECTORY)

# Add Fermi break-up
add_deexcitation_model("${CMAKE_CURRENT_SOURCE_DIR}/fermi_breakup")

# Add the de-excitation mini-library
file(GLOB DEEXCITATION_SRC src/*)
if(BUILD_SHARED_LIBRARY)
add_library(DeExcitation SHARED ${DEEXCITATION_SRC})
else(BUILD_SHARED_LIBRARY)
add_library(DeExcitation STATIC ${DEEXCITATION_SRC})
endif(BUILD_SHARED_LIBRARY)
if(INCL_DEEXCITATION_FERMI_BREAKUP)
  target_link_libraries(DeExcitation FERMI_BREAKUP)
endif(INCL_DEEXCITATION_FERMI_BREAKUP)
if(BUILD_SHARED_LIBRARY)
install(TARGETS DeExcitation DESTINATION lib)
endif(BUILD_SHARED_LIBRARY)

# Add all the other existing subdirectories
foreach(SUBDIRECTORY ${SUBDIRECTORIES})
  if(IS_DIRECTORY ${SUBDIRECTORY})
    add_deexcitation_model("${SUBDIRECTORY}")
  endif(IS_DIRECTORY ${SUBDIRECTORY})
endforeach(SUBDIRECTORY)
if(BUILD_SHARED_LIBRARY)
install(TARGETS ${MODEL} DESTINATION lib)
endif(BUILD_SHARED_LIBRARY)
