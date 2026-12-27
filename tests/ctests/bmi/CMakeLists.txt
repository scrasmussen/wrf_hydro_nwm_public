# WRF-Hydro BMI ctests; see README.md in this directory.
#
# Run them with `ctest -L bmi` from the build directory. Each check runs in a
# fresh copy of the Croton NY case (Gridded, or another variant) in
# ${CMAKE_CURRENT_BINARY_DIR}/rundirs/<test name>, so `ctest -j` is safe. The
# tests labelled mpi run on several MPI processes, and are skipped where
# mpiexec cannot start them.
#
# A check registered with KNOWN_BUGS <id>... reproduces known bugs, which the
# ids name. It is marked WILL_FAIL and labelled xfail and with the ids, so it
# passes while the bug is there. When a fix makes the check pass, ctest
# reports it as failed: remove the KNOWN_BUGS entry then.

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

foreach(program control time model_info var_info get_set errors grid parallel forcing)
  add_executable(bmi_test_${program} bmi_test_${program}.f90)
  target_link_libraries(bmi_test_${program} bmi_test_utils bmi_wrf_hydro_nwm)
  target_compile_options(bmi_test_${program} PRIVATE ${BMI_RUNTIME_CHECK_FLAGS})
endforeach()

# The C binding is opened with dlopen, so a missing symbol fails one check.
# The test takes its prototypes from the binding's header.
add_executable(bmi_test_c_api bmi_test_c_api.c)
target_include_directories(bmi_test_c_api PRIVATE ${PROJECT_SOURCE_DIR}/src/CPL/BMI_cpl)
target_link_libraries(bmi_test_c_api ${CMAKE_DL_LIBS} m)
add_dependencies(bmi_test_c_api bmi_wrf_hydro_nwm_bind_c)

# --- the Croton NY case, downloaded or reused once for all BMI tests ---
add_test(NAME bmi.setup.croton
  COMMAND bash ${PROJECT_SOURCE_DIR}/tests/ctests/setup_cmake_testcase.sh
          bmi ${CMAKE_BINARY_DIR} --fetch-only)
set_tests_properties(bmi.setup.croton PROPERTIES
  FIXTURES_SETUP bmi_croton
  LABELS bmi)

# --- the specification, src/CPL/BMI_cpl/bmi.f90, is upstream's ---
# It must stay an unmodified copy of bmi.f90 of csdms/bmi-fortran v2.0.3
# (https://github.com/csdms/bmi-fortran/blob/v2.0.3/bmi.f90), so that a host
# written against upstream's module bmif_2_0 can use WRF-Hydro's type. To move
# to a newer release, copy its bmi.f90 and put its SHA-256 here.
set(bmi_upstream_sha256 bea01b2a83b79404bd8067c2f8fa2e9a77d6238b9e3db9b8f4d7e629f0b8dcd7)
add_test(NAME bmi.spec.matches_upstream
  COMMAND ${CMAKE_COMMAND} -E sha256sum ${PROJECT_SOURCE_DIR}/src/CPL/BMI_cpl/bmi.f90)
set_tests_properties(bmi.spec.matches_upstream PROPERTIES
  PASS_REGULAR_EXPRESSION "^${bmi_upstream_sha256} "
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
# with bmi.mpi, and it is labelled mpi. The program python is
# bmi_test_python.py, run by Python3_EXECUTABLE: it exits with status 77,
# which skips the test, when that Python lacks a package it needs.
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
  set(environment BMI_TEST_RUN_HOURS=${opt_RUN_HOURS} BMI_TEST_NOAH_TIMESTEP=${opt_NOAH_TIMESTEP})
  if (program STREQUAL "c_api")
    set(command $<TARGET_FILE:bmi_test_c_api> $<TARGET_FILE:bmi_wrf_hydro_nwm_bind_c>)
  elseif (program STREQUAL "python")
    set(command ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/bmi_test_python.py)
    list(APPEND environment WRF_HYDRO_BMI_LIB=$<TARGET_FILE:bmi_wrf_hydro_nwm_bind_c>
                            PYTHONDONTWRITEBYTECODE=1)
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
    ENVIRONMENT "${environment}"
    LABELS "${labels}")
  if (program STREQUAL "python")
    set_tests_properties(${name} PROPERTIES SKIP_RETURN_CODE 77)
  endif()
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
# config_file: the run directory, namelist.hrldas in it, or a file of settings.
# The model runs in the run directory, wherever the host is.
add_bmi_check(control config_directory FROM_PARENT)
add_bmi_check(control config_host_moves FROM_PARENT)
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

# The variables of the Croton case Gridded, with their types: the inputs,
# which include the variables that are inputs and outputs, and the outputs
# that are not inputs. GLACT is registered too, but only allocated when
# Crocus is on, which Croton does not use; velocity only with
# Muskingum-Cunge routing (Reach); the forcing only in the forcing mode.
set(bmi_inputs IVGTYP:integer ISLTYP:integer moddrain:real sfcheadrt:real
               SMOIS:real SH2O:real TSLB:real)
set(bmi_outputs soldrain:real infxsrt:real SNEQV:real SNOWH:real SFCRUNOFF:real
                UDRUNOFF:real ACCPRCP:real sfcheadsubrt:real zwattablrt:real
                streamflow:real HLINK:real QLateral:real "RESHT:double precision"
                QLAKEI:real QLAKEO:real z_gwsubbas:real qout_gwsubbas:real)
# The soil variables are stored with the layers between x and y, so
# get_value_ptr cannot show them in the BMI's order
set(bmi_reordered SMOIS SH2O TSLB)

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
add_bmi_check(var_info units infxsrt mm)
add_bmi_check(var_info units sfcheadrt mm)
add_bmi_check(var_info units SNEQV mm)
add_bmi_check(var_info units SNOWH m)
add_bmi_check(var_info units SFCRUNOFF mm)
add_bmi_check(var_info units UDRUNOFF mm)
add_bmi_check(var_info units ACCPRCP mm)
add_bmi_check(var_info units SMOIS "m3 m-3")
add_bmi_check(var_info units SH2O "m3 m-3")
add_bmi_check(var_info units TSLB K)
add_bmi_check(var_info units sfcheadsubrt mm)
add_bmi_check(var_info units zwattablrt m)
add_bmi_check(var_info units streamflow "m3 s-1")
add_bmi_check(var_info units HLINK m)
add_bmi_check(var_info units QLateral "m3 s-1")
add_bmi_check(var_info units RESHT m)
add_bmi_check(var_info units QLAKEI "m3 s-1")
add_bmi_check(var_info units QLAKEO "m3 s-1")
add_bmi_check(var_info units z_gwsubbas mm)
add_bmi_check(var_info units qout_gwsubbas "m3 s-1")
# the buckets of user-defined mapping hold metres of water, the others mm
add_bmi_check(var_info units z_gwsubbas m CASE NWM)
add_bmi_check(var_info location)
# the BMI's grids (0 to 5); arguments: the grids the run does not have (4:
# lakes, without lake_option; 5: buckets, without GWBASESWCRT)
add_bmi_check(var_info grid_ids)
add_bmi_check(var_info grid_ids 4 NAME grid_ids CASE Gridded_no_lakes)
add_bmi_check(var_info grid_ids 5 NAME grid_ids.no_buckets SET_HYDRO GWBASESWCRT 0)
add_bmi_check(var_info grid_ids 4 NAME grid_ids CASE Reach)
add_bmi_check(var_info grid_ids CASE ReachLakes)
add_bmi_check(var_info grid_ids CASE NWM)
add_bmi_check(var_info not_registered GLACT)
# velocity: only with Muskingum-Cunge routing (Reach), not diffusive wave
add_bmi_check(var_info not_registered velocity)
add_bmi_check(var_info units velocity "m s-1" CASE Reach)
# the forcing: only in the forcing mode
foreach(var T2D Q2D U2D V2D PSFC LWDOWN SWDOWN RAINRATE)
  add_bmi_check(var_info not_registered ${var})
endforeach()
# qlink1 is the old name of streamflow, kept for one release; qlink2 is gone
add_bmi_check(var_info alias qlink1 streamflow)
add_bmi_check(var_info not_registered qlink2)

# --- getting and setting values ---
foreach(entry ${bmi_inputs})
  string(REPLACE ":" ";" entry ${entry})
  list(GET entry 0 var)
  list(GET entry 1 type)
  if (var IN_LIST bmi_reordered)
    set(ptr_check value_ptr_refused)
  else()
    set(ptr_check value_ptr)
  endif()
  foreach(check get_value get_value_at_indices set_value set_value_at_indices ${ptr_check})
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
foreach(check get_value get_value_at_indices set_value_refused value_ptr)
  add_bmi_check(get_set ${check} velocity real CASE Reach)
endforeach()

# bmi.get_set.matches_file.<variable>: after initialize, a variable has the
# values of the restart file that the run starts from, in the places of its
# grid. The land model's restart file stores a soil variable with the layers
# between x and y, the BMI with the layers varying slowest. The accumulated
# runoffs and precipitation start from 0 with RSTRT_SWC = 1, Croton's
# setting, so they are compared with RSTRT_SWC = 0. With gridded routing the
# restart file holds the channel in the order of the whole domain's links,
# which the model maps to its own (map_l2g), so the channel is compared with
# reach routing, whose files and model hold the reaches in one order.
set(bmi_land_restart RESTART/RESTART.2011082600_DOMAIN1)
set(bmi_hydro_restart RESTART/HYDRO_RST.2011-08-26_00:00_DOMAIN1)
foreach(entry SMOIS:SMC SH2O:SH2O TSLB:SOIL_T SNEQV:SNEQV SNOWH:SNOWH)
  string(REPLACE ":" ";" entry ${entry})
  list(GET entry 0 var)
  list(GET entry 1 file_var)
  add_bmi_check(get_set matches_file ${var} real ${bmi_land_restart} ${file_var})
endforeach()
foreach(var SFCRUNOFF UDRUNOFF ACCPRCP)
  add_bmi_check(get_set matches_file ${var} real ${bmi_land_restart} ${var} SET_HYDRO RSTRT_SWC 0)
endforeach()
foreach(entry infxsrt:infxsrt sfcheadrt:sfcheadrt sfcheadsubrt:sfcheadsubrt
              QLAKEI:qlakei QLAKEO:qlakeo z_gwsubbas:z_gwsubbas)
  string(REPLACE ":" ";" entry ${entry})
  list(GET entry 0 var)
  list(GET entry 1 file_var)
  add_bmi_check(get_set matches_file ${var} real ${bmi_hydro_restart} ${file_var})
endforeach()
add_bmi_check(get_set matches_file RESHT "double precision" ${bmi_hydro_restart} resht)
add_bmi_check(get_set matches_file HLINK real ${bmi_hydro_restart} hlink CASE Reach)
add_bmi_check(get_set matches_file streamflow real ${bmi_hydro_restart} qlink1 CASE Reach)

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

# --- the forcing mode (setting forcing_from_bmi) ---
# bmi_test_forcing writes its settings file in the run directory, and starts
# the model with it. On one process.
add_bmi_check(forcing listed LABELS forcing)
add_bmi_check(forcing update_needs_forcing LABELS forcing)
# bmi.forcing.affects_update.<variable>: with the forcing of the LDASIN files,
# a change of one forcing variable changes the outputs. Over 6 hours, but a
# day for SWDOWN: the run starts at 8 pm local time, and the land model
# takes no shortwave radiation while the sun is down.
foreach(var T2D Q2D U2D V2D PSFC LWDOWN SWDOWN RAINRATE)
  set(name bmi.forcing.affects_update.${var})
  if (var STREQUAL "SWDOWN")
    set(hours 24)
  else()
    set(hours 6)
  endif()
  add_test(NAME ${name}
    COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_input_affects_update.sh
            ${bmi_rundir_script} ${bmi_case_dir} ${bmi_tables_dir} ${bmi_rundirs}/${name}
            $<TARGET_FILE:bmi_test_forcing> ${var} real ${hours})
  set_tests_properties(${name} PROPERTIES
    FIXTURES_REQUIRED bmi_croton
    LABELS "bmi;forcing")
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
# the soil grid: 4 layers 0.1, 0.3, 0.6 and 1 m thick (namelist.hrldas),
# whose middles are 0.05, 0.25, 0.7 and 1.5 m down
add_bmi_check(grid rectilinear SMOIS 4 16 15)
add_bmi_check(grid soil_axes SMOIS IVGTYP -0.05 -0.25 -0.7 -1.5)
add_bmi_check(grid node_count SMOIS 960)
add_bmi_check(grid not_applicable SMOIS)
# the routing grid: 64 x 60 cells of 250 m (AGGFACTRT 4), which cover the
# land grid's cells exactly
add_bmi_check(grid structured sfcheadsubrt 64 60)
add_bmi_check(grid spacing sfcheadsubrt 250 250)
add_bmi_check(grid origin sfcheadsubrt 421125.8125 1842124.625)
add_bmi_check(grid x_y sfcheadsubrt 64 60 421125.8125 1842124.625 250 250)
add_bmi_check(grid not_applicable sfcheadsubrt)
add_bmi_check(grid unstructured streamflow 446 428)
add_bmi_check(grid edges streamflow)
add_bmi_check(grid node_count streamflow 446)
add_bmi_check(grid lon_lat streamflow 446 41.3 41.7 -74.0 -73.5)
add_bmi_check(grid not_applicable streamflow)
# the lake, at 41.42033 N, 73.7066 W in LAKEPARM.nc, and the 64 buckets of
# GWBUCKPARM.nc: nodes without edges
add_bmi_check(grid unstructured RESHT 1 0)
add_bmi_check(grid lon_lat RESHT 1 41.4203 41.4204 -73.7067 -73.7065)
add_bmi_check(grid not_applicable RESHT)
add_bmi_check(grid unstructured z_gwsubbas 64 0)
add_bmi_check(grid lon_lat z_gwsubbas 64 41.3 41.7 -74.0 -73.5)
add_bmi_check(grid not_applicable z_gwsubbas)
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
add_bmi_check(grid unstructured RESHT 1 0 CASE ReachLakes)
add_bmi_check(grid lon_lat RESHT 1 41.4203 41.4204 -73.7067 -73.7065 CASE ReachLakes)
add_bmi_check(grid unstructured streamflow 185 164 CASE NWM)
add_bmi_check(grid edges streamflow CASE NWM)
# with user-defined mapping, a bucket per reach, located as the reach; the
# lake of LAKEPARM.nc is at 41.42455 N, 73.70292 W
add_bmi_check(grid unstructured z_gwsubbas 185 0 CASE NWM)
add_bmi_check(grid lon_lat z_gwsubbas 185 41.3 41.7 -74.0 -73.5 CASE NWM)
add_bmi_check(grid unstructured RESHT 1 0 CASE NWM)
add_bmi_check(grid lon_lat RESHT 1 41.4245 41.4246 -73.7030 -73.7028 CASE NWM)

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

# --- the C binding (bmi_wrf_hydro_nwm.h) ---
add_bmi_check(c_api component_name LABELS c)
add_bmi_check(c_api exports LABELS c)
add_bmi_check(c_api initialize_update LABELS c)
add_bmi_check(c_api time_step LABELS c)
add_bmi_check(c_api update_until LABELS c)
add_bmi_check(c_api input_var_names LABELS c)
add_bmi_check(c_api output_var_names LABELS c)
add_bmi_check(c_api var_type LABELS c)
add_bmi_check(c_api var_location LABELS c)
add_bmi_check(c_api get_value_int LABELS c)
add_bmi_check(c_api get_value_float LABELS c)
add_bmi_check(c_api get_value LABELS c)
add_bmi_check(c_api get_value_ptr LABELS c)
add_bmi_check(c_api get_value_at_indices_standard LABELS c)
add_bmi_check(c_api set_value_at_indices LABELS c)
add_bmi_check(c_api set_value LABELS c)
# the Croton NY values of the grid checks above
add_bmi_check(c_api grid_land 16 15 421500.8125 1842499.625 1000 1000 NAME grid_land LABELS c)
add_bmi_check(c_api grid_soil 4 16 15 -0.05 -0.25 -0.7 -1.5 NAME grid_soil LABELS c)
add_bmi_check(c_api grid_channel 446 428 41.3 41.7 -74.0 -73.5 NAME grid_channel LABELS c)
add_bmi_check(c_api errors LABELS c)
add_bmi_check(c_api short_names LABELS c)
add_bmi_check(c_api finalize_returns LABELS c)
add_bmi_check(c_api fp_mode LABELS c)
add_bmi_check(c_api config_file FROM_PARENT LABELS c)

# --- the Python package (src/CPL/BMI_cpl/bmi_wrf_hydro_nwm) ---
# The Python tests run with the Python 3 that CMake finds, or the one given
# with -DPython3_EXECUTABLE=<python>. They need numpy, and some of them bmipy
# or bmi-tester: without these, they are skipped.
find_package(Python3 COMPONENTS Interpreter)
if (Python3_Interpreter_FOUND)
  foreach(check bmipy_class component_name var_names var_info time get_value get_value_ptr
                at_indices set_value errors finalize)
    add_bmi_check(python ${check} LABELS python)
  endforeach()
  add_bmi_check(python grid_land 16 15 421500.8125 1842499.625 1000 1000 NAME grid_land LABELS python)
  add_bmi_check(python grid_soil 4 16 15 -0.05 -0.25 -0.7 -1.5 NAME grid_soil LABELS python)
  add_bmi_check(python grid_channel 446 428 41.3 41.7 -74.0 -73.5 NAME grid_channel LABELS python)
  add_bmi_check(python config_file FROM_PARENT LABELS python)
  # bmi-tester, through a model it can initialize as often as it likes
  # (bmi_tester_adapter.py)
  add_bmi_check(python bmi_tester LABELS python)
else()
  message(STATUS "BMI ctests: CMake found no Python 3, so the Python tests are left out")
endif()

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
# and in the forcing mode, with a host that sets the forcing that the LDASIN
# files give: on the files it renames, out of the model's reach
add_test(NAME bmi.forcing.replay_vs_standalone
  COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_regression_vs_standalone.sh
          ${bmi_rundir_script} ${bmi_case_dir} ${bmi_tables_dir}
          ${bmi_rundirs}/bmi.forcing.replay_vs_standalone
          ${CMAKE_BINARY_DIR}/Run/wrf_hydro $<TARGET_FILE:bmi_test_forcing>)
set_tests_properties(bmi.forcing.replay_vs_standalone PROPERTIES
  FIXTURES_REQUIRED bmi_croton
  ENVIRONMENT "BMI_TEST_ARGS=replay"
  LABELS "bmi;forcing;regression")
# and through the Python package, with the Python driver
if (Python3_Interpreter_FOUND)
  add_test(NAME bmi.python.regression_vs_standalone
    COMMAND bash ${CMAKE_CURRENT_SOURCE_DIR}/bmi_regression_vs_standalone.sh
            ${bmi_rundir_script} ${bmi_case_dir} ${bmi_tables_dir}
            ${bmi_rundirs}/bmi.python.regression_vs_standalone
            ${CMAKE_BINARY_DIR}/Run/wrf_hydro ${PROJECT_SOURCE_DIR}/src/CPL/BMI_cpl/wrf_hydro_nwm_bmi_driver.py)
  set_tests_properties(bmi.python.regression_vs_standalone PROPERTIES
    FIXTURES_REQUIRED bmi_croton
    ENVIRONMENT "BMI_TEST_PYTHON=${Python3_EXECUTABLE};WRF_HYDRO_BMI_LIB=$<TARGET_FILE:bmi_wrf_hydro_nwm_bind_c>;PYTHONDONTWRITEBYTECODE=1"
    SKIP_RETURN_CODE 77
    LABELS "bmi;python;regression")
endif()

# --- the MODFLOW 6 wrapper (src/CPL/MODFLOW_cpl), in builds with MODFLOW ---
# bmi_test_modflow runs MODFLOW on the small model in modflow_model, copied to
# its own run directory, on one MPI process.
if (TARGET bmi_modflow)
  add_executable(bmi_test_modflow bmi_test_modflow.f90)
  target_link_libraries(bmi_test_modflow bmi_test_utils bmi_modflow)
  target_compile_options(bmi_test_modflow PRIVATE ${BMI_RUNTIME_CHECK_FLAGS})
  set(bmi_modflow_rundir ${bmi_rundirs}/bmi.modflow)
  add_test(NAME bmi.modflow.setup
    COMMAND ${CMAKE_COMMAND} -E copy_directory
            ${CMAKE_CURRENT_SOURCE_DIR}/modflow_model ${bmi_modflow_rundir})
  set_tests_properties(bmi.modflow.setup PROPERTIES
    FIXTURES_SETUP bmi_modflow_model
    LABELS "bmi;modflow")
  foreach(check grid time)
    add_test(NAME bmi.modflow.${check}
      COMMAND bmi_test_modflow ${check}
      WORKING_DIRECTORY ${bmi_modflow_rundir})
    set_tests_properties(bmi.modflow.${check} PROPERTIES
      FIXTURES_REQUIRED bmi_modflow_model
      RESOURCE_LOCK bmi_modflow_rundir
      LABELS "bmi;modflow")
  endforeach()
endif()
