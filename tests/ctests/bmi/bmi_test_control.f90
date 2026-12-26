! BMI ctests: the control functions initialize, update and finalize.
! usage: bmi_test_control <check>
!
! The config_* checks start in the parent of the run directory (FROM_PARENT in
! CMakeLists.txt) and pass initialize the run directory, or a file in it, as
! config_file. BMI_TEST_RUN_DIR names the run directory.
program bmi_test_control
  use, intrinsic :: iso_fortran_env, only: output_unit
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m

  call start_test()
  select case (check_name)
  case ("initialize")
     call check_initialize()
  case ("update")
     call check_update()
  case ("finalize_returns")
     call check_finalize_returns()
  case ("initialize_twice_fails")
     call check_initialize_twice_fails()
  case ("update_after_finalize_fails")
     call check_update_after_finalize_fails()
  case ("stdout_unchanged")
     call check_stdout_unchanged()
  case ("config_directory")
     call check_config_directory()
  case ("config_namelist")
     call check_config_namelist()
  case ("config_settings_diag_files")
     call check_config_settings_diag_files()
  case ("config_bad_settings_fails")
     call check_config_bad_settings_fails()
  case ("config_missing_fails")
     call check_config_missing_fails()
  case ("config_without_namelists_fails")
     call check_config_without_namelists_fails()
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  ! initialize succeeds and the model clock starts at the start time
  subroutine check_initialize()
    double precision :: t_start, t_now
    call assert_success(m%initialize(CONFIG_FILE), "initialize")
    call assert_success(m%get_start_time(t_start), "get_start_time")
    call assert_success(m%get_current_time(t_now), "get_current_time")
    call assert_close(t_now, t_start, 0d0, "current time after initialize")
  end subroutine check_initialize

  ! one update advances the clock by one time step
  subroutine check_update()
    double precision :: t_start, t_now, dt
    call initialize_model(m)
    call assert_success(m%get_start_time(t_start), "get_start_time")
    call assert_success(m%get_time_step(dt), "get_time_step")
    call assert_success(m%update(), "update")
    call assert_success(m%get_current_time(t_now), "get_current_time")
    call assert_close(t_now, t_start + dt, 1d-9 * abs(dt), "current time after one update")
  end subroutine check_update

  ! finalize tears the model down and returns control to the caller
  subroutine check_finalize_returns()
    call initialize_model(m)
    call assert_success(m%update(), "update")
    call test_note("calling finalize")
    call assert_success(m%finalize(), "finalize")
    call test_note("finalize returned to the caller")
  end subroutine check_finalize_returns

  ! the model holds global state, so a second initialize must be refused
  subroutine check_initialize_twice_fails()
    call initialize_model(m)
    call assert_failure(m%initialize(CONFIG_FILE), "second initialize")
  end subroutine check_initialize_twice_fails

  subroutine check_update_after_finalize_fails()
    call initialize_model(m)
    call assert_success(m%finalize(), "finalize")
    call assert_failure(m%update(), "update after finalize")
  end subroutine check_update_after_finalize_fails

  ! initialize must leave the host's standard output (unit 6) where it was
  subroutine check_stdout_unchanged()
    character(len=1024) :: before, after
    logical :: named_before, named_after
    before = ""
    after = ""
    inquire(unit=output_unit, named=named_before, name=before)
    call initialize_model(m)
    inquire(unit=output_unit, named=named_after, name=after)
    if (.not. named_before) before = "(unnamed)"
    if (.not. named_after) after = "(unnamed)"
    call assert_true(after == before, "standard output (unit " // to_str(output_unit) // &
         ") was '" // trim(before) // "' before initialize and '" // trim(after) // "' after it")
  end subroutine check_stdout_unchanged

  ! config_file names the run directory: initialize goes there
  subroutine check_config_directory()
    call expect_outside_run_directory("before initialize")
    call assert_success(m%initialize(run_dir()), "initialize('" // run_dir() // "')")
    call assert_true(in_run_directory(), "after initialize, the current directory is not the run directory")
    call assert_success(m%update(), "update")
  end subroutine check_config_directory

  ! config_file names namelist.hrldas in the run directory
  subroutine check_config_namelist()
    character(len=:), allocatable :: config
    config = run_dir() // "/namelist.hrldas"
    call expect_outside_run_directory("before initialize")
    call assert_success(m%initialize(config), "initialize('" // config // "')")
    call assert_true(in_run_directory(), "after initialize, the current directory is not the run directory")
    call assert_success(m%update(), "update")
  end subroutine check_config_namelist

  ! a file of BMI settings in the run directory asks for the diag_hydro files:
  ! then unit 6 goes to diag_hydro.00000, as in standalone runs
  subroutine check_config_settings_diag_files()
    character(len=:), allocatable :: config
    character(len=1024) :: name
    logical :: named
    config = run_dir() // "/bmi_settings.nml"
    call write_settings(config, "diag_files = .true.")
    call assert_success(m%initialize(config), "initialize('" // config // "')")
    call assert_true(in_run_directory(), "after initialize, the current directory is not the run directory")
    name = ""
    inquire(unit=output_unit, named=named, name=name)
    call assert_true(named .and. index(name, "diag_hydro.00000") > 0, &
         "with diag_files = .true., unit " // to_str(output_unit) // " is '" // trim(name) // &
         "', not diag_hydro.00000")
  end subroutine check_config_settings_diag_files

  ! a setting initialize does not know fails, and changes nothing: a second
  ! initialize, with a good config_file, works
  subroutine check_config_bad_settings_fails()
    character(len=:), allocatable :: config
    config = run_dir() // "/bmi_settings.nml"
    call write_settings(config, "no_such_setting = 1")
    call assert_failure(m%initialize(config), "initialize with an unknown setting")
    call expect_outside_run_directory("after the failed initialize")
    call assert_success(m%initialize(run_dir()), "initialize after the failed one")
  end subroutine check_config_bad_settings_fails

  ! a config_file that does not exist fails, and changes nothing
  subroutine check_config_missing_fails()
    call assert_failure(m%initialize("no_such_directory"), "initialize('no_such_directory')")
    call assert_failure(m%initialize(run_dir() // "/no_such_file"), &
         "initialize('" // run_dir() // "/no_such_file')")
    call expect_outside_run_directory("after the failed initialize")
    call assert_success(m%initialize(run_dir()), "initialize after the failed ones")
  end subroutine check_config_missing_fails

  ! a directory without the namelists fails, instead of WRF-Hydro stopping the
  ! process, and initialize returns to the directory it started in
  subroutine check_config_without_namelists_fails()
    call expect_outside_run_directory("before initialize")
    call assert_failure(m%initialize("."), "initialize('.') in a directory without namelists")
    call assert_failure(m%initialize(""), "initialize('') in a directory without namelists")
    call expect_outside_run_directory("after the failed initialize")
    call assert_success(m%initialize(run_dir()), "initialize after the failed ones")
  end subroutine check_config_without_namelists_fails

  ! the run directory, relative to where the check runs
  function run_dir() result(dir)
    character(len=:), allocatable :: dir
    dir = test_env_str("BMI_TEST_RUN_DIR")
  end function run_dir

  ! whether the current directory is a run directory: it has the namelists
  logical function in_run_directory()
    logical :: hrldas, hydro
    inquire(file="namelist.hrldas", exist=hrldas)
    inquire(file="hydro.namelist", exist=hydro)
    in_run_directory = hrldas .and. hydro
  end function in_run_directory

  subroutine expect_outside_run_directory(when)
    character(len=*), intent(in) :: when
    call assert_true(.not. in_run_directory(), when // ", the current directory has the namelists; " // &
         "the check must run in the parent of the run directory")
  end subroutine expect_outside_run_directory

  ! write a file of BMI settings: the namelist group &wrf_hydro_bmi
  subroutine write_settings(file, settings)
    character(len=*), intent(in) :: file, settings
    integer :: unit
    open(newunit=unit, file=file, status="replace", action="write")
    write(unit, '(a)') "&wrf_hydro_bmi", "  " // settings, "/"
    close(unit)
  end subroutine write_settings

end program bmi_test_control
