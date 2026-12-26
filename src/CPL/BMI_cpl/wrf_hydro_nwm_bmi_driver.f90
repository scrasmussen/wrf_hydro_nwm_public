! Run WRF-Hydro through its BMI, from start to end.
! usage: wrf_hydro_bmi [<config file>]
!   <config file>  the run directory, or a file in it (see initialize in
!                  bmi_wrf_hydro_nwm.f90); without it, the current directory
program wrf_hydro_nwm_bmi_driver
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm, stat_check, BMI_SUCCESS, &
       BMI_MAX_COMPONENT_NAME
  implicit none
  class(bmi_wrf_hydro_nwm), allocatable :: wrf_hydro
  integer :: stat
  character(len=BMI_MAX_COMPONENT_NAME), pointer :: model_name
  double precision :: end_time, current_time
  character(len=4096) :: config_file

  stat = BMI_SUCCESS
  allocate(wrf_hydro)
  call stat_check(wrf_hydro%get_component_name(model_name), stat)
  print * , "--- Starting ", trim(model_name), " ---"

  config_file = ""
  if (command_argument_count() >= 1) call get_command_argument(1, config_file)
  ! stop here if initialize fails: there is no model to run
  call stat_check(wrf_hydro%initialize(trim(config_file)), stat, .false.)
  call stat_check(wrf_hydro%get_start_time(current_time), stat)
  call stat_check(wrf_hydro%get_end_time(end_time), stat)

  do while (current_time < end_time .and. stat == BMI_SUCCESS)
     call stat_check(wrf_hydro%update(), stat)
     call stat_check(wrf_hydro%get_current_time(current_time), stat)
  end do

  call stat_check(wrf_hydro%finalize(), stat)

  print *, "--- Finished running test driver ---"
  if (stat .ne. BMI_SUCCESS) then
     print *, "WRF-Hydro driver returned failure"
     error stop stat
  end if
end program wrf_hydro_nwm_bmi_driver
