project (ABLA07Utils Fortran)
cmake_minimum_required(VERSION 2.6)

####################
### Source files ###
####################

set(ABLA07_TABLES_DIR "${CMAKE_SOURCE_DIR}/tables/" CACHE FILEPATH "Path to the ABLA07 tables dir")
set(TABLES_HELPER_IN "${CMAKE_SOURCE_DIR}/utils/tables_helper.f.in" CACHE FILEPATH "Path to the tables-helper file to be configured")
set(TABLES_HELPER_OUT "${CMAKE_BINARY_DIR}/tables_helper.f" CACHE FILEPATH "Path to the tables-helper source file")
set(USER_RNG "${CMAKE_SOURCE_DIR}/utils/user_rng.f" CACHE FILEPATH "Path to the random-number generator file")

# Sources
file (GLOB ABLA07_SRC src/*.f src/*.for src/*.F)



### Configure the tables helper
configure_file("${TABLES_HELPER_IN}"
      "${TABLES_HELPER_OUT}"
      @ONLY)

add_definitions(-DABLA07_USE_USER_RNG)

################
### Programs ###
################
if(BUILD_SHARED_LIBRARY)
add_library(ABLA07 SHARED EXCLUDE_FROM_ALL ${ABLA07_SRC} ${TABLES_HELPER_OUT} ${USER_RNG})
else(BUILD_SHARED_LIBRARY)
add_library(ABLA07 STATIC EXCLUDE_FROM_ALL ${ABLA07_SRC} ${TABLES_HELPER_OUT} ${USER_RNG})
endif(BUILD_SHARED_LIBRARY)

# utils
add_executable(costs utils/costs.f90)
target_link_libraries(costs ABLA07)

add_executable(fisbar utils/fisbar.f90)
target_link_libraries(fisbar ABLA07)

