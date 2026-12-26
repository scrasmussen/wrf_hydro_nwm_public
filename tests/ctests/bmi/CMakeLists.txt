# WRF-Hydro BMI ctests; see README.md in this directory.
#
# Run them with `ctest -L bmi` from the build directory. Each check runs in a
# fresh copy of the Croton NY case (Gridded, or another variant) in
# ${CMAKE_CURRENT_BINARY_DIR}/rundirs/<test name>, so `ctest -j` is safe. The
# tests labelled mpi run on several MPI processes, and are skipped where
# mpiexec cannot start them.
#
# A check registered with KNOWN_BUGS reproduces bugs listed in PLAN.md. It is
# marked WILL_FAIL and labelled xfail and with the bug ids, so it passes while
# the bug is there. When a fix makes the check pass, ctest reports it as
# failed: remove the KNOWN_BUGS entry then.

set(bmi_case_dir ${CMAKE_BINARY_DIR}/Run/example_case/Gridded)
set(bmi_tables_dir ${CMAKE_BINARY_DIR}/Run)
set(bmi_rundirs ${CMAKE_CURRENT_BINARY_DIR}/rundirs)
set(bmi_rundir_script ${CMAKE_CURRENT_SOURCE_DIR}/bmi_rundir.sh)

# --- test programs ---
# with BMI_RUNTIME_CHECKS: runtime checks and warnings, see the top-level CMakeLists.txt
bmi_show_warnings()
add_library(bmi_test_utils STATIC bmi_test_utils.f90)
target_link_libraries(bmi_test_utils PUBLIC bmi_wrf_hydro_nwm)
target_compile_options(bmi_test_utils PRIVATE ${BMI_RUNTIME_CHECK_FLAGS})

foreach(program control time model_info var_info get_set errors grid parallel)
  add_executable(bmi_test_${program} bmi_test_${program}.f90)
  target_link_libraries(bmi_test_${program} bmi_test_utils bmi_wrf_hydro_nwm)
  target_compile_options(bmi_test_${program} PRIVATE ${BMI_RUNTIME_CHECK_FLAGS})
endforeach()

# the C binding is opened with dlopen, so a missing symbol fails one check
add_executable(bmi_test_c_api bmi_test_c_api.c)
target_link_libraries(bmi_test_c_api ${CMAKE_DL_LIBS} m)
add_dependencies(bmi_test_c_api bmi_wrf_hydro_nwm_bind_c)

# --- the Croton NY case, downloaded or reused once for all BMI tests ---
add_test(NAME bmi.setup.croton
  COMMAND bash ${PROJECT_SOURCE_DIR}/tests/ctests/setup_cmake_testcase.sh
          bmi ${CMAKE_BINARY_DIR} --fetch-only)
set_tests_properties(bmi.setup.croton PROPERTIES
  FIXTURES_SETUP bmi_croton
  LABELS bmi)

# add_bmi_check(<program> <check> [<argument>...]
#               [NAME <name>] [CASE <case>] [RUN_HOURS <hours>]
#               [NOAH_TIMESTEP <seconds>] [SET_HYDRO <option> <value>...]
#               [FROM_PARENT] [PROCS <n>] [KNOWN_BUGS <id>...] [LABELS <label>...])
#
# Adds the test bmi.<program>.<name>, which runs
# `bmi_test_<program> <check> <argument>...` in its own run directory.
# <name> defaults to <check>, followed by .<first argument> if there is one.
# The run uses the Croton NY case Gridded, or another of its variants, such as
# Reach, given by CASE; the name then ends in .<case> in lower case. It lasts
# RUN_HOURS (default 6) with a land model step of NOAH_TIMESTEP seconds
# (default 3600); the test sees both as BMI_TEST_RUN_HOURS and
# BMI_TEST_NOAH_TIMESTEP. SET_HYDRO sets options of hydro.namelist, in pairs
# of name and value. With FROM_PARENT the check runs in the parent of its run
# directory, which it finds in BMI_TEST_RUN_DIR (see bmi_rundir.sh). With
# PROCS it runs on <n> MPI processes (bmi_mpiexec.sh): its name then starts
# with bmi.mpi, and it is labelled mpi.
function(add_bmi_check program check)
  cmake_parse_arguments(PARSE_ARGV 2 opt "FROM_PARENT" "NAME;CASE;RUN_HOURS;NOAH_TIMESTEP;PROCS" "SET_HYDRO;KNOWN_BUGS;LABELS")
  set(arguments ${opt_UNPARSED_ARGUMENTS})
  set(prefix bmi)
  if (opt_PROCS)
    set(prefix bmi.mpi)
  endif()
  if (opt_NAME)
    set(name ${prefix}.${program}.${opt_NAME})
  elseif (arguments)
    list(GET arguments 0 first_argument)
    set(name ${prefix}.${program}.${check}.${first_argument})
  else()
    set(name ${prefix}.${program}.${check})
  endif()
  set(case_dir ${bmi_case_dir})
  if (opt_CASE)
    set(case_dir ${CMAKE_BINARY_DIR}/Run/example_case/${opt_CASE})
    string(TOLOWER ${opt_CASE} case_suffix)
    string(APPEND name .${case_suffix})
  endif()
  if (NOT opt_RUN_HOURS)
    set(opt_RUN_HOURS 6)
  endif()
  if (NOT opt_NOAH_TIMESTEP)
    set(opt_NOAH_TIMESTEP 3600)
  endif()
  set(hydro_settings "")
  list(LENGTH opt_SET_HYDRO n_settings)
  if (n_settings GREATER 0)
    math(EXPR last "${n_settings} - 1")
    foreach(k RANGE 0 ${last} 2)
      math(EXPR v "${k} + 1")
      list(GET opt_SET_HYDRO ${k} option)
      list(GET opt_SET_HYDRO ${v} value)
      list(APPEND hydro_settings --set-hydro ${option} ${value})
    endforeach()
  endif()
  if (opt_FROM_PARENT)
    list(APPEND hydro_settings --from-parent)
  endif()
  if (program STREQUAL "c_api")
    set(command $<TARGET_FILE:bmi_test_c_api> $<TARGET_FILE:bmi_wrf_hydro_nwm_bind_c>)
  else()
    set(command $<TARGET_FILE:bmi_test_${program}>)
  endif()
  if (opt_PROCS)
    set(command ${bmi_mpiexec} --procs ${opt_PROCS} ${command})
  endif()

  add_test(NAME ${name}
    COMMAND bash ${bmi_rundir_script}
            --case ${case_dir} --tables ${bmi_tables_dir} --dir ${bmi_rundirs}/${name}
            --run-hours ${opt_RUN_HOURS} --noah-timestep ${opt_NOAH_TIMESTEP} ${hydro_settings}
            -- ${command} ${check} ${arguments})
  set(labels bmi ${opt_LABELS})
  if (opt_PROCS)
    list(APPEND labels mpi)
  endif()
  if (opt_KNOWN_BUGS)
    list(APPEND labels xfail ${opt_KNOWN_BUGS})
  endif()
  set_tests_properties(${name} PROPERTIES
    FIXTURES_REQUIRED bmi_croton
    PASS_REGULAR_EXPRESSION "BMI TEST PASSED"
    ENVIRONMENT "BMI_TEST_RUN_HOURS=${opt_RUN_HOURS};BMI_TEST_NOAH_TIMESTEP=${opt_NOAH_TIMESTEP}"
    LABELS "${labels}")
  if (opt_PROCS)
    # Only process 0 prints the pass line, but bmi_mpiexec.sh prints the fail
    # line when any process fails.
    set_tests_properties(${name} PROPERTIES
      FAIL_REGULAR_EXPRESSION "BMI TEST FAILED"
      ${bmi_mpi_test_properties} PROCESSORS ${opt_PROCS})
  endif()
  if (opt_KNOWN_BUGS)
    set_tests_properties(${name} PROPERTIES WILL_FAIL TRUE)
  endif()
endfunction()

# --- several MPI processes ---
# bmi_mpiexec.sh starts a test on several processes with the mpiexec that
# CMake found for the MPI that WRF-Hydro is built with, after checking that
# it can (see bmi_mpiexec.sh). Where it cannot, the test is skipped: exit
# status 77. A hang ends at the TIMEOUT.
set(bmi_mpi_test_properties SKIP_RETURN_CODE 77 TIMEOUT 300)
if (MPIEXEC_EXECUTABLE)
  set(bmi_mpiexec bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_mpiexec.sh
      --mpiexec ${MPIEXEC_EXECUTABLE} --numproc-flag ${MPIEXEC_NUMPROC_FLAG})
  # MPIEXEC_PREFLAGS can be a list or a string of flags
  string(REPLACE ";" " " bmi_preflags "${MPIEXEC_PREFLAGS}")
  separate_arguments(bmi_preflags UNIX_COMMAND "${bmi_preflags}")
  foreach(flag ${bmi_preflags})
    list(APPEND bmi_mpiexec --preflag ${flag})
  endforeach()
  list(APPEND bmi_mpiexec --probe $<TARGET_FILE:bmi_test_parallel>)
else()
  message(STATUS "BMI ctests: CMake found no mpiexec (MPIEXEC_EXECUTABLE), "
                 "so the tests on several MPI processes are left out")
endif()

# --- control: initialize, update, finalize ---
add_bmi_check(control initialize)
add_bmi_check(control update)
add_bmi_check(control finalize_returns)
add_bmi_check(control initialize_twice_fails)
add_bmi_check(control update_after_finalize_fails)
add_bmi_check(control stdout_unchanged)
# config_file: the run directory, namelist.hrldas in it, or a file of settings
add_bmi_check(control config_directory FROM_PARENT)
add_bmi_check(control config_namelist FROM_PARENT)
add_bmi_check(control config_settings_diag_files FROM_PARENT)
add_bmi_check(control config_bad_settings_fails FROM_PARENT)
add_bmi_check(control config_missing_fails FROM_PARENT)
add_bmi_check(control config_without_namelists_fails FROM_PARENT)

# --- time ---
add_bmi_check(time start_time)
add_bmi_check(time time_units NAME time_units s)
add_bmi_check(time time_step)
add_bmi_check(time end_time)
add_bmi_check(time update)
add_bmi_check(time update_until)
add_bmi_check(time update_until_end)
add_bmi_check(time update_until_fraction_fails)
add_bmi_check(time update_until_past_fails)
add_bmi_check(time update_until_after_end_fails)
add_bmi_check(time update_after_end_fails)
# with a 30-minute land model step
add_bmi_check(time time_step NAME time_step.dt1800 NOAH_TIMESTEP 1800)
add_bmi_check(time end_time NAME end_time.dt1800 NOAH_TIMESTEP 1800)
add_bmi_check(time update NAME update.dt1800 NOAH_TIMESTEP 1800)
add_bmi_check(time update_until_end NAME update_until_end.dt1800 NOAH_TIMESTEP 1800)

# --- model information: component name, input and output names ---
add_bmi_check(model_info component_name)
add_bmi_check(model_info item_counts)
add_bmi_check(model_info names_unique)
add_bmi_check(model_info input_names_have_grids)
add_bmi_check(model_info output_names_have_grids)
add_bmi_check(model_info exposed_vars_listed)
add_bmi_check(model_info inputs_settable)
add_bmi_check(model_info outputs_readable)
add_bmi_check(model_info outputs_read_only)

# The variables of the Croton case, with their types. GLACT is registered
# too, but only allocated when Crocus is on, which Croton does not use.
set(bmi_inputs IVGTYP:integer ISLTYP:integer moddrain:real)
set(bmi_outputs soldrain:real streamflow:real)

# --- variable information ---
foreach(entry ${bmi_inputs} ${bmi_outputs})
  string(REPLACE ":" ";" entry ${entry})
  list(GET entry 0 var)
  add_bmi_check(var_info type ${var})
  add_bmi_check(var_info sizes ${var})
  add_bmi_check(var_info grid ${var})
endforeach()
# land cover and soil categories have no units
add_bmi_check(var_info units IVGTYP none)
add_bmi_check(var_info units ISLTYP none)
add_bmi_check(var_info units soldrain mm)
add_bmi_check(var_info units moddrain "m h-1")
add_bmi_check(var_info units streamflow "m3 s-1")
add_bmi_check(var_info location)
add_bmi_check(var_info grid_ids)
add_bmi_check(var_info not_registered GLACT)
# qlink1 is the old name of streamflow, kept for one release; qlink2 is gone
add_bmi_check(var_info alias qlink1 streamflow)
add_bmi_check(var_info not_registered qlink2)

# --- getting and setting values ---
foreach(entry ${bmi_inputs})
  string(REPLACE ":" ";" entry ${entry})
  list(GET entry 0 var)
  list(GET entry 1 type)
  foreach(check get_value get_value_at_indices set_value set_value_at_indices value_ptr)
    add_bmi_check(get_set ${check} ${var} ${type})
  endforeach()
endforeach()
# update computes the outputs, so they cannot be set
foreach(entry ${bmi_outputs})
  string(REPLACE ":" ";" entry ${entry})
  list(GET entry 0 var)
  list(GET entry 1 type)
  foreach(check get_value get_value_at_indices set_value_refused value_ptr)
    add_bmi_check(get_set ${check} ${var} ${type})
  endforeach()
endforeach()
add_bmi_check(get_set alias qlink1 real streamflow)

# bmi.get_set.affects_update.<input>: an input set before update changes the
# outputs that update computes (bmi_input_affects_update.sh)
foreach(entry ${bmi_inputs})
  string(REPLACE ":" ";" entry ${entry})
  list(GET entry 0 var)
  list(GET entry 1 type)
  set(name bmi.get_set.affects_update.${var})
  add_test(NAME ${name}
    COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_input_affects_update.sh
            ${bmi_rundir_script} ${bmi_case_dir} ${bmi_tables_dir} ${bmi_rundirs}/${name}
            $<TARGET_FILE:bmi_test_get_set> ${var} ${type} 6)
  set_tests_properties(${name} PROPERTIES
    FIXTURES_REQUIRED bmi_croton
    LABELS bmi)
endforeach()

# --- bad arguments ---
add_bmi_check(errors calls_before_initialize_fail)
add_bmi_check(errors unknown_var_metadata)
add_bmi_check(errors unknown_var_get_value)
add_bmi_check(errors unknown_var_set_value)
add_bmi_check(errors unknown_grid)
add_bmi_check(errors get_value_short_dest)
add_bmi_check(errors set_value_short_src)
add_bmi_check(errors get_value_at_indices_bad_index)
add_bmi_check(errors get_value_at_indices_size_mismatch)
add_bmi_check(errors set_value_at_indices_bad_index)
add_bmi_check(errors grid_functions_outputs_on_failure)
add_bmi_check(errors grid_buffer_wrong_size)
add_bmi_check(errors type_mismatch)

# --- grids ---
# Croton NY values, from the case's files: the land grid has 16 x 15 cells of
# 1 km (GEOGRID_LDASOUT_Spatial_Metadata.nc gives the coordinates). The
# channel network has 446 channel cells and 428 edges with gridded routing
# (Fulldom_hires.nc), and, with reach routing, 68 reaches and 55 edges (Reach),
# 74 and 59 (ReachLakes) or 185 and 164 (NWM, with user-defined mapping) in
# Route_Link.nc. With lakes, the model sends a reach that flows into a lake to
# the lake's outlet reach, and so do the edges.
add_bmi_check(grid structured IVGTYP 16 15)
add_bmi_check(grid spacing IVGTYP 1000 1000)
add_bmi_check(grid origin IVGTYP 421500.8125 1842499.625)
add_bmi_check(grid x_y IVGTYP 16 15 421500.8125 1842499.625 1000 1000)
add_bmi_check(grid node_count IVGTYP 240)
add_bmi_check(grid not_applicable IVGTYP)
add_bmi_check(grid unstructured streamflow 446 428)
add_bmi_check(grid edges streamflow)
add_bmi_check(grid node_count streamflow 446)
add_bmi_check(grid lon_lat streamflow 446 41.3 41.7 -74.0 -73.5)
add_bmi_check(grid not_applicable streamflow)
# without a usable spatial metadata file the land grid has no coordinates
add_bmi_check(grid no_coordinates IVGTYP 1000 1000
  SET_HYDRO LAND_SPATIAL_META_FLNM [["./DOMAIN/no_such_file.nc"]])
# reach routing: a node per reach, not per channel cell of the routing grid
add_bmi_check(grid unstructured streamflow 68 55 CASE Reach)
add_bmi_check(grid edges streamflow CASE Reach)
add_bmi_check(grid lon_lat streamflow 68 41.3 41.7 -74.0 -73.5 CASE Reach)
add_bmi_check(get_set get_value streamflow real CASE Reach)
add_bmi_check(grid unstructured streamflow 74 59 CASE ReachLakes)
add_bmi_check(grid edges streamflow CASE ReachLakes)
add_bmi_check(grid unstructured streamflow 185 164 CASE NWM)
add_bmi_check(grid edges streamflow CASE NWM)

# --- a host program that owns MPI ---
# on one process, without mpiexec
add_bmi_check(parallel host_comm)
add_bmi_check(parallel default_comm)
add_bmi_check(parallel finalize_keeps_mpi)
add_bmi_check(parallel parallel_initialize_after_initialize_fails)
add_bmi_check(parallel parallel_initialize_null_comm_fails)
add_bmi_check(parallel parallel_initialize_without_mpi_fails)
add_bmi_check(parallel partition_functions_unsupported)
if (MPIEXEC_EXECUTABLE)
  # on 2 processes, and WRF-Hydro on 2 of 3
  add_bmi_check(parallel host_comm PROCS 2)
  add_bmi_check(parallel default_comm PROCS 2)
  add_bmi_check(parallel finalize_keeps_mpi PROCS 2)
  add_bmi_check(parallel sub_comm PROCS 3)

  # bmi.mpi.partition[.<case>]: on 2 processes, each has a part of each grid
  # of a run on one process (bmi_mpi_partition.sh). Each land cell is on one
  # process. With gridded routing a process also has the channel cells of its
  # halo, which are on two processes. With reach routing each reach is on one
  # process, and the edges between processes are missing.
  foreach(case Gridded Reach ReachLakes NWM)
    if (case STREQUAL "Gridded")
      set(name bmi.mpi.partition)
      set(channel halo all)
    else()
      string(TOLOWER ${case} case_suffix)
      set(name bmi.mpi.partition.${case_suffix})
      set(channel once within)
    endif()
    add_test(NAME ${name}
      COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_mpi_partition.sh
              ${bmi_rundir_script} ${CMAKE_BINARY_DIR}/Run/example_case/${case} ${bmi_tables_dir}
              ${bmi_rundirs}/${name} $<TARGET_FILE:bmi_test_parallel> ${channel}
              -- ${bmi_mpiexec} --procs 2)
    set_tests_properties(${name} PROPERTIES
      FIXTURES_REQUIRED bmi_croton
      LABELS "bmi;mpi"
      ${bmi_mpi_test_properties} PROCESSORS 2)
  endforeach()
endif()

# --- the C binding ---
add_bmi_check(c_api component_name LABELS c)
add_bmi_check(c_api initialize_update LABELS c)
add_bmi_check(c_api time_step LABELS c)
add_bmi_check(c_api update_until LABELS c)
add_bmi_check(c_api get_grid_x_exported LABELS c)
add_bmi_check(c_api input_var_names LABELS c)
add_bmi_check(c_api output_var_names LABELS c)
add_bmi_check(c_api get_value_int LABELS c)
add_bmi_check(c_api get_value_float LABELS c)
add_bmi_check(c_api get_value_at_indices_standard LABELS c KNOWN_BUGS C5)
add_bmi_check(c_api var_location LABELS c)
add_bmi_check(c_api short_names LABELS c)
add_bmi_check(c_api finalize_returns LABELS c)
add_bmi_check(c_api config_file FROM_PARENT LABELS c)

# --- the whole run: wrf_hydro_bmi must write exactly what wrf_hydro writes ---
add_test(NAME bmi.regression_vs_standalone
  COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_regression_vs_standalone.sh
          ${bmi_rundir_script} ${bmi_case_dir} ${bmi_tables_dir}
          ${bmi_rundirs}/bmi.regression_vs_standalone
          ${CMAKE_BINARY_DIR}/Run/wrf_hydro $<TARGET_FILE:wrf_hydro_bmi>)
set_tests_properties(bmi.regression_vs_standalone PROPERTIES
  FIXTURES_REQUIRED bmi_croton
  LABELS "bmi;regression")
# and on 2 MPI processes
if (MPIEXEC_EXECUTABLE)
  add_test(NAME bmi.mpi.regression_vs_standalone
    COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_regression_vs_standalone.sh
            ${bmi_rundir_script} ${bmi_case_dir} ${bmi_tables_dir}
            ${bmi_rundirs}/bmi.mpi.regression_vs_standalone
            ${CMAKE_BINARY_DIR}/Run/wrf_hydro $<TARGET_FILE:wrf_hydro_bmi>
            -- ${bmi_mpiexec} --procs 2)
  set_tests_properties(bmi.mpi.regression_vs_standalone PROPERTIES
    FIXTURES_REQUIRED bmi_croton
    LABELS "bmi;mpi;regression"
    ${bmi_mpi_test_properties} PROCESSORS 2)
endif()
