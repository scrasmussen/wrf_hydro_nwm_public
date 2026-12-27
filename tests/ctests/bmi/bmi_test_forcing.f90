! BMI ctests: the forcing mode, where the host sets
! the land model's forcing through the BMI instead of the model reading the
! LDASIN files. Each check writes the BMI settings file bmi_forcing.nml, with
! forcing_from_bmi = .true., and initializes with it as config_file.
! usage: bmi_test_forcing <check> [arguments]
!   listed                the forcing variables are inputs of the land grid,
!                         with their types and units, and not outputs
!   update_needs_forcing  update fails until every value of every forcing
!                         variable is set; then it runs, and the forcing keeps
!                         its values for the next update
!   replay                run to the end, setting the forcing before each
!                         update from the LDASIN files as the model reads them
!                         (FORC_TYP 1): bmi_regression_vs_standalone.sh then
!                         compares the outputs with standalone wrf_hydro's
!   affects_update <variable> real <mode> <file>
!                         as replay, with the forcing variable changed before
!                         each update if <mode> is "perturbed", writing every
!                         output after every update to <file>, for
!                         bmi_input_affects_update.sh
!
! replay and affects_update first rename the run directory's FORCING to
! FORCING.replay, and read the files there: a model that read its forcing
! from the files would then stop, without them.
program bmi_test_forcing
  use bmif_2_0, only: BMI_MAX_TYPE_NAME, BMI_MAX_UNITS_NAME, BMI_MAX_VAR_NAME
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  character(len=*), parameter :: SETTINGS_FILE = "bmi_forcing.nml"
  character(len=*), parameter :: FORCING_DIR = "FORCING", REPLAY_DIR = "FORCING.replay"
  ! plausible forcing, in the order of FORCING_VARS: 290 K, 0.01 kg/kg, 2
  ! and 1 m/s, 1e5 Pa, 350 and 200 W/m2, no rain
  real, parameter :: PLAUSIBLE(8) = [290.0, 0.01, 2.0, 1.0, 1.0e5, 350.0, 200.0, 0.0]
  integer :: nx, ny

  call start_test()
  select case (check_name)
  case ("listed")
     call initialize_forcing_mode()
     call check_listed()
  case ("update_needs_forcing")
     call initialize_forcing_mode()
     call check_update_needs_forcing()
  case ("replay")
     call hide_forcing_files()
     call initialize_forcing_mode()
     call replay("", "", "")
  case ("affects_update")
     call assert_true(test_arg(2) == "real", "the forcing is real, not " // test_arg(2))
     call assert_true(in_list(test_arg(1), FORCING_VARS), "'" // test_arg(1) // "' is not a forcing variable")
     call hide_forcing_files()
     call initialize_forcing_mode()
     call replay(test_arg(1), test_arg(3), test_arg(4))
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  ! Initialize in the forcing mode, and find the land grid's shape
  subroutine initialize_forcing_mode()
    integer :: unit, grid
    integer :: grid_shape(2)
    open(newunit=unit, file=SETTINGS_FILE, status="replace", action="write")
    write(unit, '(a)') "&wrf_hydro_bmi"
    write(unit, '(a)') "  forcing_from_bmi = .true."
    write(unit, '(a)') "/"
    close(unit)
    call assert_success(m%initialize(SETTINGS_FILE), "initialize('" // SETTINGS_FILE // "')")
    call assert_success(m%get_var_grid("IVGTYP", grid), "get_var_grid('IVGTYP')")
    call assert_success(m%get_grid_shape(grid, grid_shape), "get_grid_shape(" // to_str(grid) // ")")
    ny = grid_shape(1)
    nx = grid_shape(2)
  end subroutine initialize_forcing_mode

  subroutine hide_forcing_files()
    integer :: status
    call execute_command_line("mv " // FORCING_DIR // " " // REPLAY_DIR, exitstat=status)
    call assert_equal(status, 0, "renaming " // FORCING_DIR // " to " // REPLAY_DIR)
  end subroutine hide_forcing_files

  subroutine check_listed()
    character(len=BMI_MAX_VAR_NAME), pointer :: inputs(:), outputs(:)
    character(len=BMI_MAX_TYPE_NAME) :: text
    character(len=BMI_MAX_UNITS_NAME) :: units
    ! not an associate name: see write_outputs in bmi_test_utils.f90
    character(len=:), allocatable :: name
    integer :: k, grid, land
    inputs => null()
    outputs => null()
    call assert_success(m%get_input_var_names(inputs), "get_input_var_names")
    call assert_success(m%get_output_var_names(outputs), "get_output_var_names")
    call assert_success(m%get_var_grid("IVGTYP", land), "get_var_grid('IVGTYP')")
    do k = 1, size(FORCING_VARS)
       name = trim(FORCING_VARS(k))
       call assert_true(in_list(name, inputs), "'" // name // "' is not an input")
       call assert_true(.not. in_list(name, outputs), "'" // name // "' is an output")
       call assert_success(m%get_var_grid(name, grid), "get_var_grid('" // name // "')")
       call assert_equal(grid, land, "get_var_grid('" // name // "'), the land grid")
       call assert_success(m%get_var_type(name, text), "get_var_type('" // name // "')")
       call assert_equal(text, "real", "get_var_type('" // name // "')")
       call assert_success(m%get_var_units(name, units), "get_var_units('" // name // "')")
       call assert_equal(units, trim(FORCING_UNITS(k)), "get_var_units('" // name // "')")
       call assert_success(m%get_var_location(name, text), "get_var_location('" // name // "')")
       call assert_equal(text, "node", "get_var_location('" // name // "')")
    end do
    call test_note(to_str(size(inputs)) // " inputs, " // to_str(size(outputs)) // " outputs")
  end subroutine check_listed

  ! Until the host sets them, the forcing variables hold no value, and
  ! update fails, at every step. One node left unset is enough.
  subroutine check_update_needs_forcing()
    real, allocatable :: values(:), back(:)
    double precision :: time, time_before
    integer :: k, n
    n = nx * ny
    call assert_success(m%get_current_time(time_before), "get_current_time")
    call assert_failure(m%update(), "update before the forcing is set")
    allocate(values(n))
    do k = 1, size(FORCING_VARS)
       values = PLAUSIBLE(k)
       if (FORCING_VARS(k) == "RAINRATE") cycle
       call assert_success(m%set_value(trim(FORCING_VARS(k)), values), "set_value('" // trim(FORCING_VARS(k)) // "')")
    end do
    call assert_failure(m%update(), "update without RAINRATE")
    call assert_success(m%set_value_at_indices("RAINRATE", [(k, k = 1, n - 1)], values(1:n-1)), &
         "set_value_at_indices('RAINRATE') but at the last node")
    call assert_failure(m%update(), "update without RAINRATE at the last node")
    call assert_success(m%get_current_time(time), "get_current_time")
    call assert_true(time == time_before, "a refused update moved the time from " // to_str(time_before) // &
         " to " // to_str(time))
    call assert_success(m%set_value_at_indices("RAINRATE", [n], values(n:n)), &
         "set_value_at_indices('RAINRATE') at the last node")
    call assert_success(m%update(), "update with all the forcing set")
    ! the forcing holds its values until the host sets it again
    allocate(back(n))
    do k = 1, size(FORCING_VARS)
       back = -1
       call assert_success(m%get_value(trim(FORCING_VARS(k)), back), "get_value('" // trim(FORCING_VARS(k)) // "')")
       call assert_true(all(back == PLAUSIBLE(k)), &
            "get_value('" // trim(FORCING_VARS(k)) // "') after update does not give the value set")
    end do
    call assert_success(m%update(), "a second update, with the same forcing")
  end subroutine check_update_needs_forcing

  ! Run to the end, giving the model before each update the forcing it reads
  ! in file mode: FORC_TYP 1 reads the LDASIN file of the end of the step
  ! (the date + FORCING_TIMESTEP), unpacks each variable with the model's own
  ! get_2d_netcdf, and keeps precipitation within [0, 0.138889] mm/s
  ! (read_hydro_forcing_mpp1 in module_lsm_forcing.F90). With a variable
  ! name and mode "perturbed", that variable gains 0.1 % + 0.001 at each
  ! step, and every output goes to file after every update.
  subroutine replay(perturbed_var, mode, file)
    use config_base, only: noah_lsm
    character(len=*), intent(in) :: perturbed_var, mode, file
    character(len=19) :: start_date
    character(len=:), allocatable :: changed
    double precision :: time, end_time
    integer :: unit, n_updates, n_outputs
    if (file /= "") then
       call assert_true(mode == "perturbed" .or. mode == "unperturbed", "unknown mode '" // mode // "'")
       open(newunit=unit, file=file, access="stream", form="unformatted", status="replace")
    end if
    write(start_date, '(i4.4, "-", i2.2, "-", i2.2, "_", i2.2, ":", i2.2, ":00")') noah_lsm%start_year, &
         noah_lsm%start_month, noah_lsm%start_day, noah_lsm%start_hour, noah_lsm%start_min
    changed = ""
    if (mode == "perturbed") changed = perturbed_var
    call assert_success(m%get_current_time(time), "get_current_time")
    call assert_success(m%get_end_time(end_time), "get_end_time")
    n_updates = 0
    do while (time < end_time)
       call set_forcing(start_date, nint(time) + noah_lsm%forcing_timestep, changed)
       call assert_success(m%update(), "update")
       n_updates = n_updates + 1
       if (file /= "") call write_outputs(m, unit, n_outputs)
       call assert_success(m%get_current_time(time), "get_current_time")
    end do
    if (file /= "") then
       close(unit)
       call test_note(mode // " run: wrote " // to_str(n_outputs) // " outputs after each of " // &
            to_str(n_updates) // " updates to " // file)
    else
       call test_note("ran " // to_str(n_updates) // " updates with the forcing of " // REPLAY_DIR)
    end if
    call assert_success(m%finalize(), "finalize")
  end subroutine replay

  ! Set the forcing from the LDASIN file of start_date + seconds
  subroutine set_forcing(start_date, seconds, perturbed_var)
    use netcdf, only: nf90_open, nf90_close, NF90_NOWRITE, NF90_NOERR
    use module_HYDRO_io, only: get_2d_netcdf
    use Module_Date_utilities_rt, only: geth_newdate
    character(len=*), intent(in) :: start_date, perturbed_var
    integer, intent(in) :: seconds
    character(len=19) :: date
    character(len=:), allocatable :: file
    ! not an associate name: see write_outputs in bmi_test_utils.f90
    character(len=:), allocatable :: name
    character(len=256) :: units
    real, allocatable :: values(:,:)
    integer :: ncid, k, ierr
    call geth_newdate(date, start_date, seconds)
    file = REPLAY_DIR // "/" // date(1:4) // date(6:7) // date(9:10) // date(12:13) // ".LDASIN_DOMAIN1"
    call assert_true(nf90_open(file, NF90_NOWRITE, ncid) == NF90_NOERR, "cannot open " // file)
    allocate(values(nx, ny))
    do k = 1, size(FORCING_VARS)
       name = trim(FORCING_VARS(k))
       call get_2d_netcdf(name, ncid, values, units, nx, ny, .false., ierr)
       call assert_equal(ierr, 0, "reading " // name // " from " // file)
       if (name == "RAINRATE") then
          where (values .lt. 0) values = 0
          where (values .gt. 0.138889) values = 0.138889
       end if
       if (name == perturbed_var) values = values * 1.001 + 0.001
       call assert_success(m%set_value(name, reshape(values, [nx * ny])), "set_value('" // name // "')")
    end do
    call assert_true(nf90_close(ncid) == NF90_NOERR, "cannot close " // file)
  end subroutine set_forcing

end program bmi_test_forcing
