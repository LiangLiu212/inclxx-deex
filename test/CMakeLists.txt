# Tests run from the build tree: tables are read straight from the INCL++ sources in use (by
# default the copy inside this package), and the
# Geant4 data sets are found through the environment variables Geant4's CMake package reports.
set(_env "")
foreach(_ds ${Geant4_DATASETS})
  list(APPEND _env "${Geant4_DATASET_${_ds}_ENVVAR}=${Geant4_DATASET_${_ds}_PATH}")
endforeach()

# 1. every code runs and conserves A and Z (also the usage example)
add_executable(deex_smoke deex_smoke.cc)
target_link_libraries(deex_smoke PRIVATE INCLXXDeEx Geant4::G4particles)
add_test(NAME smoke
         COMMAND deex_smoke --ablaxx "${INCLXX_SOURCE_DIR}/data/" --abla07 "${DEEX}/abla07/upstream/tables/"
                            --geminixx "${DEEX}/geminixx/upstream/" --events 2000)
set_tests_properties(smoke PROPERTIES ENVIRONMENT "${_env}" FAIL_REGULAR_EXPRESSION "FAILED")

# 2. no strongly defined symbol is shared with a Geant4 library
add_test(NAME no_symbol_collisions_with_geant4
         COMMAND sh "${CMAKE_CURRENT_SOURCE_DIR}/check_symbols.sh" $<TARGET_FILE:INCLXXDeEx> $<TARGET_FILE_DIR:Geant4::G4global>)

# 3. this library's ABLA++ and Geant4's own ABLA work side by side in one process
if(INCLXXDEEX_ABLAXX)
  add_executable(deex_coexist coexist_g4abla.cc)
  target_link_libraries(deex_coexist PRIVATE INCLXXDeEx ${INCLXXDEEX_G4_TARGET} Geant4::G4particles)
  add_test(NAME coexists_with_geant4_abla COMMAND deex_coexist "${INCLXX_SOURCE_DIR}/data/" 5000)
  set_tests_properties(coexists_with_geant4_abla PROPERTIES ENVIRONMENT "${_env}" FAIL_REGULAR_EXPRESSION "FAILED")
endif()
