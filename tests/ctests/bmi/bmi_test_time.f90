! BMI ctests: the time functions, update and update_until.
! usage: bmi_test_time <check> [<argument>]
!   time_units [<units>]  the units are a known time unit, and <units> if given
!
! The run directory's NOAH_TIMESTEP (seconds) and run length (hours) come from
! the environment variables BMI_TEST_NOAH_TIMESTEP and BMI_TEST_RUN_HOURS,
! which CMakeLists.txt sets to match the namelist it writes. Times are compared
! in the model's own units, so the checks hold whichever time unit the BMI
! reports, as long as the values are consistent with the namelist.
program bmi_test_time
  use bmif_2_0, only: BMI_MAX_UNITS_NAME
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  character(len=BMI_MAX_UNITS_NAME) :: units
  double precision :: t_start, t_end, dt, t_now, unit_seconds
  double precision :: noah_timestep, run_hours

  call start_test()
  noah_timestep = test_env_dble("BMI_TEST_NOAH_TIMESTEP")
  run_hours = test_env_dble("BMI_TEST_RUN_HOURS")
  call initialize_model(m)
  call assert_success(m%get_start_time(t_start), "get_start_time")
  call assert_success(m%get_end_time(t_end), "get_end_time")
  call assert_success(m%get_time_step(dt), "get_time_step")
  call assert_success(m%get_time_units(units), "get_time_units")
  call test_note("start " // to_str(t_start) // ", end " // to_str(t_end) // &
       ", step " // to_str(dt) // ", units '" // trim(units) // "'")
  call assert_true(dt > 0d0, "time step must be positive, got " // to_str(dt))

  select case (check_name)
  case ("start_time")
     call assert_success(m%get_current_time(t_now), "get_current_time")
     call assert_close(t_now, t_start, 0d0, "current time after initialize")
  case ("time_units")
     call assert_true(seconds_per_time_unit(units) > 0d0, &
          "time units '" // trim(units) // "' are not a known time unit")
     if (command_argument_count() >= 2) call assert_equal(trim(units), test_arg(1), "time units")
  case ("time_step")
     call check_time_step()
  case ("end_time")
     call check_end_time()
  case ("update")
     call assert_success(m%update(), "update")
     call expect_now(t_start + dt, "current time after one update")
  case ("update_until")
     call assert_success(m%update_until(t_start + 3 * dt), "update_until(start + 3 steps)")
     call expect_now(t_start + 3 * dt, "current time after update_until")
  case ("update_until_end")
     call assert_success(m%update_until(t_end), "update_until(end time)")
     call expect_now(t_end, "current time after update_until(end time)")
  case ("update_until_fraction_fails")
     ! the model cannot take part of a step, so the call must fail and not move
     call assert_success(m%update(), "update")
     call assert_failure(m%update_until(t_start + 1.5d0 * dt), "update_until(start + 1.5 steps)")
     call expect_now(t_start + dt, "current time after the refused update_until")
  case ("update_until_past_fails")
     call assert_success(m%update_until(t_start + 2 * dt), "update_until(start + 2 steps)")
     call assert_failure(m%update_until(t_start + dt), "update_until(a time already passed)")
     call expect_now(t_start + 2 * dt, "current time after the refused update_until")
  case ("update_until_after_end_fails")
     call assert_failure(m%update_until(t_end + dt), "update_until(end time + 1 step)")
     call expect_now(t_start, "current time after the refused update_until")
  case ("update_after_end_fails")
     call assert_success(m%update_until(t_end), "update_until(end time)")
     call assert_failure(m%update(), "update at the end time")
     call expect_now(t_end, "current time after the refused update")
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  ! the time step, converted to seconds, equals NOAH_TIMESTEP
  subroutine check_time_step()
    unit_seconds = seconds_per_time_unit(units)
    call assert_true(unit_seconds > 0d0, "time units '" // trim(units) // "' are not a known time unit")
    call assert_close(dt * unit_seconds, noah_timestep, 1d-6, &
         "time step in seconds (namelist NOAH_TIMESTEP)")
  end subroutine check_time_step

  ! the run length, converted to seconds, equals the namelist run length
  subroutine check_end_time()
    unit_seconds = seconds_per_time_unit(units)
    call assert_true(unit_seconds > 0d0, "time units '" // trim(units) // "' are not a known time unit")
    call assert_close((t_end - t_start) * unit_seconds, run_hours * 3600d0, 1d-6, &
         "end time - start time, in seconds (namelist run length)")
  end subroutine check_end_time

  subroutine expect_now(expected, what)
    double precision, intent(in) :: expected
    character(len=*), intent(in) :: what
    call assert_success(m%get_current_time(t_now), "get_current_time")
    call assert_close(t_now, expected, 1d-9 * max(1d0, abs(expected)), what)
  end subroutine expect_now

end program bmi_test_time
