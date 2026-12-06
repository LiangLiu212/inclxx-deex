# INCLXXDeEx -- the de-excitation codes of the INCL++ standalone distribution (ABLA++, ABLA07,
# GEMINI++, SMM, Fermi break-up) as one library that works with the INCL++ inside Geant4.
#
# The codes are in de-excitation/ and data/: an unmodified copy of those directories of INCL++
# (which version: UPSTREAM_VERSION; sync_from_inclxx.sh refreshes the copy). They are compiled as
# they are. To build from another INCL++ source tree instead, pass -DINCLXX_SOURCE_DIR=<tree>.
#
#   cmake -S . -B build -DGeant4_DIR=/path/to/geant4/lib/cmake/Geant4 -DCMAKE_INSTALL_PREFIX=/path/to/install
#   cmake --build build -j && ctest --test-dir build --output-on-failure && cmake --install build
cmake_minimum_required(VERSION 3.16...3.31)
project(INCLXXDeEx VERSION 0.1.0 LANGUAGES CXX)

# The INCL++ standalone recipe builds with RelWithDebInfo (-O2 -g -DNDEBUG, Fortran -O2 -g);
# use the same unless told otherwise, so the codes are compiled the way they were validated.
if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE RelWithDebInfo CACHE STRING "Build type" FORCE)
endif()
include(GNUInstallDirs)
set(CMAKE_INSTALL_LIBDIR lib CACHE PATH "library directory" FORCE)   # lib, not lib64: what inclxx-deex-config prints

# ---------------------------------------------------------------------------------------
# Inputs: the INCL++ de-excitation sources, Geant4 (with its INCL++), ROOT headers (ABLA++ uses TMath.h)
# ---------------------------------------------------------------------------------------
set(INCLXX_SOURCE_DIR "" CACHE PATH "INCL++ source tree to take de-excitation/ and data/ from; empty: the copy inside this package")
if(NOT INCLXX_SOURCE_DIR)
  set(INCLXX_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}")   # the bundled copy
endif()
get_filename_component(INCLXX_SOURCE_DIR "${INCLXX_SOURCE_DIR}" ABSOLUTE)
set(DEEX "${INCLXX_SOURCE_DIR}/de-excitation")
foreach(_f include/G4INCLIDeExcitation.hh src/G4INCLIDeExcitation.cc fermi_breakup/interface/include/G4INCLFermiBreakUpInterface.hh)
  if(NOT EXISTS "${DEEX}/${_f}")
    message(FATAL_ERROR "${DEEX}/${_f} not found: no INCL++ de-excitation codes under ${INCLXX_SOURCE_DIR}. "
                        "Restore the copy in this package with sync_from_inclxx.sh, or pass -DINCLXX_SOURCE_DIR=<INCL++ source tree>.")
  endif()
endforeach()

find_package(Geant4 REQUIRED)
if(NOT EXISTS "${Geant4_INCLUDE_DIR}/G4INCLConfig.hh")
  message(FATAL_ERROR "No INCL++ headers (G4INCLConfig.hh) in ${Geant4_INCLUDE_DIR}")
endif()
if(TARGET Geant4::G4processes_hadronic)
  set(INCLXXDEEX_G4_TARGET Geant4::G4processes_hadronic)   # the library that holds Geant4's INCL++ (Geant4 >= 11.4)
else()
  set(INCLXXDEEX_G4_TARGET Geant4::G4processes)
endif()

set(CMAKE_CXX_STANDARD ${Geant4_CXX_STANDARD})   # same language standard as the Geant4 headers were built with
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)
# Deliberately NOT applying Geant4_CXX_FLAGS: it carries -ftls-model=initial-exec, which makes a
# library fragile when it is loaded with dlopen (ROOT, python). The default model is always valid.

# ---------------------------------------------------------------------------------------
# Which codes to build (default: every code present in the source tree)
# ---------------------------------------------------------------------------------------
set(_codes ABLAXX ABLA07 GEMINIXX SMM)
set(INCLXXDEEX_MODELS "")
foreach(_c ${_codes})
  string(TOLOWER ${_c} _d)
  if(EXISTS "${DEEX}/${_d}/interface/src")
    set(_default ON)
  else()
    set(_default OFF)
  endif()
  option(INCLXXDEEX_${_c} "Build the ${_c} de-excitation code" ${_default})
  if(INCLXXDEEX_${_c})
    if(NOT EXISTS "${DEEX}/${_d}/interface/src")
      message(FATAL_ERROR "INCLXXDEEX_${_c}=ON but ${DEEX}/${_d} is not in the source tree")
    endif()
    set(INCLXXDEEX_HAVE_${_c} 1)
    list(APPEND INCLXXDEEX_MODELS ${_c})
  endif()
endforeach()
if(INCLXXDEEX_ABLA07 OR INCLXXDEEX_SMM)
  enable_language(Fortran)
endif()
if(INCLXXDEEX_ABLAXX)
  find_package(ROOT REQUIRED)   # header-only use of TMath.h; no ROOT library is linked
endif()

# ---------------------------------------------------------------------------------------
# Sources: exactly the files the INCL++ standalone CMake files (de-excitation/*/CMakeLists.txt,
# kept in the copy for reference, not used by this build) select
# ---------------------------------------------------------------------------------------
file(GLOB _src_base CONFIGURE_DEPENDS "${DEEX}/src/*.cc")
file(GLOB _src_fbu CONFIGURE_DEPENDS "${DEEX}/fermi_breakup/upstream/src/*.cc" "${DEEX}/fermi_breakup/interface/src/*.cc")
set(UPSTREAM_CXX ${_src_base} ${_src_fbu})
set(UPSTREAM_FORTRAN "")
set(UPSTREAM_INCLUDES "${DEEX}/include" "${DEEX}/fermi_breakup/upstream/include" "${DEEX}/fermi_breakup/interface/include")
if(INCLXXDEEX_ABLAXX)
  file(GLOB _s CONFIGURE_DEPENDS "${DEEX}/ablaxx/upstream/src/*.cc" "${DEEX}/ablaxx/interface/src/*.cc")
  list(APPEND UPSTREAM_CXX ${_s})
  list(APPEND UPSTREAM_INCLUDES "${DEEX}/ablaxx/interface/include" "${DEEX}/ablaxx/upstream/include")
endif()
if(INCLXXDEEX_ABLA07)
  file(GLOB _s CONFIGURE_DEPENDS "${DEEX}/abla07/interface/src/*.cc")
  list(APPEND UPSTREAM_CXX ${_s})
  file(GLOB _f CONFIGURE_DEPENDS "${DEEX}/abla07/upstream/src/*.f" "${DEEX}/abla07/upstream/src/*.for" "${DEEX}/abla07/upstream/src/*.F")
  list(APPEND UPSTREAM_FORTRAN ${_f})
  list(APPEND UPSTREAM_INCLUDES "${DEEX}/abla07/interface/include")
endif()
if(INCLXXDEEX_GEMINIXX)
  file(GLOB _s CONFIGURE_DEPENDS "${DEEX}/geminixx/upstream/*.cpp")
  foreach(_x gemini Run RunThick testFusion testDecay testDecayROOT testTheWidth Fus)   # not part of the library (as in INCL++)
    list(REMOVE_ITEM _s "${DEEX}/geminixx/upstream/${_x}.cpp")
  endforeach()
  file(GLOB _i CONFIGURE_DEPENDS "${DEEX}/geminixx/interface/src/*.cc")
  list(APPEND UPSTREAM_CXX ${_s} ${_i})
  list(APPEND UPSTREAM_INCLUDES "${DEEX}/geminixx/interface/include" "${DEEX}/geminixx/upstream")
endif()
if(INCLXXDEEX_SMM)
  file(GLOB _s CONFIGURE_DEPENDS "${DEEX}/smm/interface/src/*.cc")
  list(APPEND UPSTREAM_CXX ${_s})
  file(GLOB _f CONFIGURE_DEPENDS "${DEEX}/smm/upstream/src/*.F")
  list(APPEND UPSTREAM_FORTRAN ${_f})
  list(APPEND UPSTREAM_INCLUDES "${DEEX}/smm/interface/include")
endif()

# Identify the INCL++ sources (recorded in the library and printed by inclxx-deex-config).
# The copy inside this package says where it came from in the first line of UPSTREAM_VERSION
# (written by sync_from_inclxx.sh); a full INCL++ source tree is identified by its git commit.
set(INCLXXDEEX_SOURCE_ID "unknown")
if(EXISTS "${INCLXX_SOURCE_DIR}/UPSTREAM_VERSION")
  file(STRINGS "${INCLXX_SOURCE_DIR}/UPSTREAM_VERSION" _id LIMIT_COUNT 1)
  string(REGEX REPLACE "[\"\\$`]" "" _id "${_id}")   # it ends up inside a C string and a shell string
  if(_id)
    set(INCLXXDEEX_SOURCE_ID "${_id}")
  endif()
else()
  find_package(Git QUIET)
  if(GIT_FOUND AND EXISTS "${INCLXX_SOURCE_DIR}/.git")
    execute_process(COMMAND ${GIT_EXECUTABLE} -C "${INCLXX_SOURCE_DIR}" rev-parse HEAD
                    OUTPUT_VARIABLE _hash OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE _rc)
    if(_rc EQUAL 0)
      set(INCLXXDEEX_SOURCE_ID "git ${_hash}")
    endif()
  endif()
endif()

# ---------------------------------------------------------------------------------------
# Generated files
# ---------------------------------------------------------------------------------------
set(GEN "${CMAKE_CURRENT_BINARY_DIR}/generated")
file(MAKE_DIRECTORY "${GEN}")

# (a) the forced-include prelude: every Geant4 INCL++ header that mentions "Config" or a build
#     switch must be parsed before the de-excitation sources remap "Config"
set(_pre G4INCLConfigEnums.hh G4INCLConfig.hh)
file(GLOB _g4incl CONFIGURE_DEPENDS "${Geant4_INCLUDE_DIR}/G4INCL*.hh")
list(SORT _g4incl)
foreach(_h ${_g4incl})
  get_filename_component(_n "${_h}" NAME)
  if(_n MATCHES "^G4INCLXX")   # Geant4's hadronic-process interface to INCL++: not INCL++ itself, not needed
    continue()
  endif()
  file(STRINGS "${_h}" _hit REGEX "(^|[^A-Za-z0-9_])Config([^A-Za-z0-9_]|$)|INCL_DEEXCITATION_|INCL_ROOT_USE" LIMIT_COUNT 1)
  if(_hit)
    list(APPEND _pre ${_n})
  endif()
endforeach()
foreach(_n G4INCLEventInfo.hh G4INCLGlobalInfo.hh G4INCLGeant4Compat.hh G4INCLGlobals.hh G4INCLLogger.hh G4INCLRandom.hh
           G4INCLThreeVector.hh G4INCLParticleSpecies.hh G4INCLParticleTable.hh G4INCLParticle.hh G4INCLKinematicsUtils.hh
           G4INCLCluster.hh)
  if(EXISTS "${Geant4_INCLUDE_DIR}/${_n}")
    list(APPEND _pre ${_n})
  endif()
endforeach()
list(REMOVE_DUPLICATES _pre)
set(INCLXXDEEX_PREINCLUDES "")
foreach(_n ${_pre})
  string(APPEND INCLXXDEEX_PREINCLUDES "#include \"${_n}\"\n")
endforeach()
configure_file(cmake/deex_prelude.hh.in "${GEN}/deex_prelude.hh" @ONLY)
configure_file(cmake/INCLXXDeExBuildInfo.hh.in "${GEN}/INCLXXDeExBuildInfo.hh" @ONLY)

# (b) the linker version script. Geant4 has its own ABLA with the same global class names
#     (G4Abla, G4AblaDataFile, ...) but a different revision. Every class, struct and namespace
#     declared in the ABLA++ headers is made local to this library, so neither copy can ever
#     be called in place of the other.
set(INCLXXDEEX_VERSION_SCRIPT "")
if(INCLXXDEEX_ABLAXX)
  set(_names "")
  file(GLOB _abla_hdrs CONFIGURE_DEPENDS "${DEEX}/ablaxx/upstream/include/*.hh" "${DEEX}/ablaxx/upstream/include/*.h")
  foreach(_h ${_abla_hdrs})
    file(READ "${_h}" _content)
    string(REGEX MATCHALL "(^|\n)[ \t]*(class|struct|namespace)[ \t]+[A-Za-z_][A-Za-z0-9_]*" _decls "${_content}")
    foreach(_d ${_decls})
      string(REGEX REPLACE "^[\n \t]*(class|struct|namespace)[ \t]+" "" _name "${_d}")
      if(NOT _name STREQUAL "G4INCL" AND NOT _name STREQUAL "std")
        list(APPEND _names "${_name}")
      endif()
    endforeach()
  endforeach()
  list(REMOVE_DUPLICATES _names)
  list(SORT _names)
  set(_map "# GENERATED: keeps the ABLA++ classes of INCL++ standalone private to this library\n{\n  local:\n")
  foreach(_name ${_names})
    string(LENGTH "${_name}" _len)
    set(_m "${_len}${_name}")
    string(APPEND _map "    _ZN${_m}*; _ZNK${_m}*; _ZT?${_m}; _ZZN${_m}*; _ZZNK${_m}*; _ZGVZN${_m}*; _ZGVZNK${_m}*;\n")
  endforeach()
  string(APPEND _map "};\n")
  set(INCLXXDEEX_VERSION_SCRIPT "${GEN}/hide_ablaxx.map")
  file(WRITE "${INCLXXDEEX_VERSION_SCRIPT}" "${_map}")
  list(LENGTH _names _n)
  message(STATUS "INCLXXDeEx: ${_n} ABLA++ class/namespace names kept private (${INCLXXDEEX_VERSION_SCRIPT})")
endif()

# ---------------------------------------------------------------------------------------
# The library
# ---------------------------------------------------------------------------------------
# INCL++ de-excitation C++ sources, unmodified, behind the forced-include prelude. Their own
# include directories come first: Geant4 installs headers with the same file names as ABLA++.
add_library(inclxxdeex_upstream OBJECT ${UPSTREAM_CXX})
target_include_directories(inclxxdeex_upstream BEFORE PRIVATE
  ${UPSTREAM_INCLUDES} "${GEN}" "${CMAKE_CURRENT_SOURCE_DIR}/src" "${CMAKE_CURRENT_SOURCE_DIR}/include")
target_link_libraries(inclxxdeex_upstream PRIVATE ${INCLXXDEEX_G4_TARGET})   # Geant4 include dirs and definitions
if(INCLXXDEEX_ABLAXX)
  target_include_directories(inclxxdeex_upstream SYSTEM PRIVATE ${ROOT_INCLUDE_DIRS})
endif()
target_compile_options(inclxxdeex_upstream PRIVATE -include "${GEN}/deex_prelude.hh" -w)   # -w: third-party sources

set(_objects $<TARGET_OBJECTS:inclxxdeex_upstream>)
if(UPSTREAM_FORTRAN)
  add_library(inclxxdeex_fortran OBJECT ${UPSTREAM_FORTRAN})
  target_compile_definitions(inclxxdeex_fortran PRIVATE ABLA07_USE_USER_RNG SMM_USE_USER_RNG)
  target_compile_options(inclxxdeex_fortran PRIVATE -w)
  set_target_properties(inclxxdeex_fortran PROPERTIES Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/fortran_modules")
  list(APPEND _objects $<TARGET_OBJECTS:inclxxdeex_fortran>)
endif()

add_library(INCLXXDeEx SHARED src/DeExcitation.cc ${_objects})
target_include_directories(INCLXXDeEx BEFORE PRIVATE ${UPSTREAM_INCLUDES} "${GEN}" "${CMAKE_CURRENT_SOURCE_DIR}/src")
target_include_directories(INCLXXDeEx PUBLIC $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/include> $<INSTALL_INTERFACE:include>)
if(INCLXXDEEX_ABLAXX)
  target_include_directories(INCLXXDeEx SYSTEM PRIVATE ${ROOT_INCLUDE_DIRS})
endif()
target_link_libraries(INCLXXDeEx PUBLIC ${INCLXXDEEX_G4_TARGET})
target_link_options(INCLXXDeEx PRIVATE "LINKER:--no-undefined")
if(INCLXXDEEX_VERSION_SCRIPT)
  target_link_options(INCLXXDeEx PRIVATE "LINKER:--version-script=${INCLXXDEEX_VERSION_SCRIPT}")
  set_property(TARGET INCLXXDeEx APPEND PROPERTY LINK_DEPENDS "${INCLXXDEEX_VERSION_SCRIPT}")
endif()
set_target_properties(INCLXXDeEx PROPERTIES VERSION ${PROJECT_VERSION} SOVERSION ${PROJECT_VERSION_MAJOR})

# ---------------------------------------------------------------------------------------
# Install: library, the one public header, tables, helper scripts
# ---------------------------------------------------------------------------------------
install(TARGETS INCLXXDeEx LIBRARY DESTINATION lib)
install(DIRECTORY include/INCLXXDeEx DESTINATION include)

# Tables, in the layout the INCL++ standalone install uses under share/ (so existing GENIE
# configurations that point at ${INCLXX_DATA_DIR}/de-excitation/... keep working).
set(INCLXXDEEX_DATADIR "${CMAKE_INSTALL_PREFIX}/share")
if(INCLXXDEEX_ABLAXX)
  # the tables ABLA++ opens (G4AblaDataFile.cc); keep in step with the list in sync_from_inclxx.sh
  foreach(_f flalpha.dat frldm.dat mmfrldm.dat vgsld.dat rms.dat defo.dat mass2020.dat mass2016.dat mass2003.dat)
    if(EXISTS "${INCLXX_SOURCE_DIR}/data/${_f}")
      install(FILES "${INCLXX_SOURCE_DIR}/data/${_f}" DESTINATION share/de-excitation/ablaxx/upstream/data/G4ABLA3.0)
    endif()
  endforeach()
endif()
if(INCLXXDEEX_ABLA07)
  install(DIRECTORY "${DEEX}/abla07/upstream/tables/" DESTINATION share/de-excitation/abla07/upstream/tables)
endif()
if(INCLXXDEEX_GEMINIXX)
  install(DIRECTORY "${DEEX}/geminixx/upstream/tbl" "${DEEX}/geminixx/upstream/tl" DESTINATION share/de-excitation/geminixx/upstream)
endif()

string(REPLACE ";" " " INCLXXDEEX_MODELS_STR "${INCLXXDEEX_MODELS}")
get_filename_component(INCLXXDEEX_GEANT4_PREFIX "${Geant4_INCLUDE_DIR}/../.." ABSOLUTE)
configure_file(cmake/inclxx-deex-config.in "${GEN}/inclxx-deex-config" @ONLY)
configure_file(cmake/thisinclxxdeex.sh.in "${GEN}/thisinclxxdeex.sh" @ONLY)
install(PROGRAMS "${GEN}/inclxx-deex-config" DESTINATION bin)
install(FILES "${GEN}/thisinclxxdeex.sh" DESTINATION bin)

# ---------------------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------------------
include(CTest)
if(BUILD_TESTING)
  add_subdirectory(test)
endif()

message(STATUS "INCLXXDeEx ${PROJECT_VERSION}: codes [${INCLXXDEEX_MODELS_STR}] + Fermi break-up, from ${INCLXX_SOURCE_DIR} (${INCLXXDEEX_SOURCE_ID})")
message(STATUS "INCLXXDeEx: Geant4 ${Geant4_VERSION} at ${INCLXXDEEX_GEANT4_PREFIX}, C++${Geant4_CXX_STANDARD}, build type ${CMAKE_BUILD_TYPE}")
