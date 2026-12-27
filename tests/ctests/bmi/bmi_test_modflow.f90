! BMI ctests: the MODFLOW 6 wrapper of the coupling (src/CPL/MODFLOW_cpl),
! built only with MODFLOW. It runs MODFLOW on the model in modflow_model: one
! layer of 3 rows and 4 columns of 100 m cells, recharge of 0.001 m/h as an
! array, and drains at row 1 column 2 and row 3 column 4. It runs 3 hours, in
! steps of 1 hour.
! usage: bmi_test_modflow <check>
!   grid   the wrapper's grid functions: the caller allocates the arrays of
!          get_grid_shape (get_grid_rank values) and of get_grid_x and
!          get_grid_y (get_grid_xy_count values), arrays of another size fail
!          and are filled with -1, and get_grid_flipped puts the drains'
!          flows at their cells, rows reversed for WRF-Hydro.
!   time   the times are MODFLOW's, in its TIME_UNITS: h, from 0 to 3, in
!          steps of 1.
program bmi_test_modflow
  use mpi
  use bmif_2_0, only: BMI_SUCCESS, BMI_MAX_UNITS_NAME
  use bmi_modflow_mod, only: bmi_modflow, modflow6
  use bmi_test_utils
  implicit none
  integer, parameter :: NROW = 3, NCOL = 4
  type(bmi_modflow) :: mf
  integer :: ierr
  logical :: finalized

  call start_test()
  call MPI_Init(ierr)
  mf = modflow6()
  call assert_success(mf%parallel_initialize(MPI_COMM_WORLD), "parallel_initialize")
  call assert_success(mf%initialize(""), "initialize")
  select case (check_name)
  case ("grid")
     call check_shapes("X", NROW * NCOL)
     call check_shapes("RECHARGE", NROW * NCOL)
     call check_shapes("SIMVALS", 2)
     call check_x_y()
     call check_flipped()
  case ("time")
     call check_time()
  case default
     call test_fail("unknown check")
  end select
  call assert_success(mf%finalize(), "finalize")
  call MPI_Finalized(finalized, ierr)
  if (.not. finalized) call MPI_Finalize(ierr)
  call test_passed()

contains

  ! A variable's grid has the variable's shape and size
  subroutine check_shapes(var, n_values)
    character(len=*), intent(in) :: var
    integer, intent(in) :: n_values
    integer :: grid, rank, n
    integer, allocatable :: grid_shape(:)
    call assert_success(mf%get_var_grid(var, grid), "get_var_grid('" // var // "')")
    call assert_success(mf%get_grid_rank(grid, rank), "get_grid_rank(" // to_str(grid) // ")")
    allocate(grid_shape(rank), source=SENTINEL_INT)
    call assert_success(mf%get_grid_shape(grid, grid_shape), "get_grid_shape(" // to_str(grid) // ")")
    call assert_success(mf%get_grid_size(grid, n), "get_grid_size(" // to_str(grid) // ")")
    call test_note(var // ": grid " // to_str(grid) // ", rank " // to_str(rank) // ", shape [" // &
         to_str(grid_shape) // "], size " // to_str(n))
    call assert_equal(n, n_values, "get_grid_size(" // to_str(grid) // "), the grid of " // var)
    call assert_equal(product(grid_shape), n, "product of the shape of grid " // to_str(grid))
    deallocate(grid_shape)
    allocate(grid_shape(rank + 1), source=SENTINEL_INT)
    call assert_failure(mf%get_grid_shape(grid, grid_shape), "get_grid_shape(" // to_str(grid) // &
         ") into " // to_str(rank + 1) // " values, for rank " // to_str(rank))
    call assert_true(all(grid_shape == -1), "get_grid_shape failed without filling its output with -1")
  end subroutine check_shapes

  ! x and y are the cell edges: 0 to ncol, and nrow down to 0
  subroutine check_x_y()
    integer :: grid, x_count, y_count, i
    double precision, allocatable :: x(:), y(:)
    call assert_success(mf%get_var_grid("RECHARGE", grid), "get_var_grid('RECHARGE')")
    call assert_success(mf%get_grid_xy_count(grid, x_count, y_count), "get_grid_xy_count(" // to_str(grid) // ")")
    call assert_equal(x_count, NCOL + 1, "number of x values (the columns' edges)")
    call assert_equal(y_count, NROW + 1, "number of y values (the rows' edges)")
    allocate(x(x_count), source=SENTINEL_DBLE)
    allocate(y(y_count), source=SENTINEL_DBLE)
    call assert_success(mf%get_grid_x(grid, x), "get_grid_x(" // to_str(grid) // ")")
    call assert_success(mf%get_grid_y(grid, y), "get_grid_y(" // to_str(grid) // ")")
    call assert_true(all(x == [(dble(i), i = 0, NCOL)]), "get_grid_x: x is not 0 to " // to_str(NCOL))
    call assert_true(all(y == [(dble(i), i = NROW, 0, -1)]), "get_grid_y: y is not " // to_str(NROW) // " to 0")
    deallocate(x, y)
    allocate(x(x_count - 1), source=SENTINEL_DBLE)
    call assert_failure(mf%get_grid_x(grid, x), "get_grid_x(" // to_str(grid) // ") into one value too few")
    call assert_true(all(x == -1d0), "get_grid_x failed without filling its output with -1")
    allocate(y(y_count + 1), source=SENTINEL_DBLE)
    call assert_failure(mf%get_grid_y(grid, y), "get_grid_y(" // to_str(grid) // ") into one value too many")
    call assert_true(all(y == -1d0), "get_grid_y failed without filling its output with -1")
  end subroutine check_x_y

  ! After a step, all the recharge leaves through the drains: 0.001 m/h on
  ! 12 cells of 100 m x 100 m is 120 m3/h. Flipped for WRF-Hydro, whose rows
  ! run south to north, the drain at row 1 column 2 is value (3-1)*4+2 = 10,
  ! and the drain at row 3 column 4 is value 4.
  subroutine check_flipped()
    double precision, allocatable :: flows(:)
    call assert_success(mf%update(), "update")
    call assert_success(mf%get_grid_flipped("SIMVALS", flows), "get_grid_flipped('SIMVALS')")
    call assert_equal(size(flows), NROW * NCOL, "number of values from get_grid_flipped")
    call assert_true(flows(4) < 0 .and. flows(10) < 0, "get_grid_flipped: the drains are not at values 4 and 10")
    call assert_equal(count(flows /= 0d0), 2, "number of cells with a drain flow")
    call assert_close(sum(flows), -120d0, 1d-3, "sum of the drain flows (m3/h)")
  end subroutine check_flipped

  subroutine check_time()
    character(len=BMI_MAX_UNITS_NAME) :: units
    double precision :: time
    call assert_success(mf%get_time_units(units), "get_time_units")
    call assert_equal(trim(units), "h", "get_time_units, for TIME_UNITS hours")
    call assert_success(mf%get_start_time(time), "get_start_time")
    call assert_close(time, 0d0, 1d-9, "get_start_time")
    call assert_success(mf%get_end_time(time), "get_end_time")
    call assert_close(time, 3d0, 1d-9, "get_end_time")
    call assert_success(mf%update(), "update")
    call assert_success(mf%get_current_time(time), "get_current_time")
    call assert_close(time, 1d0, 1d-9, "get_current_time after one update")
    call assert_success(mf%get_time_step(time), "get_time_step")
    call assert_close(time, 1d0, 1d-9, "get_time_step")
  end subroutine check_time

end program bmi_test_modflow
