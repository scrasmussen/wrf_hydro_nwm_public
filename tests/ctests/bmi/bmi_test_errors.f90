! BMI ctests: bad arguments must give BMI_FAILURE, not a crash or a silent no-op.
! usage: bmi_test_errors <check>
!
! Buffers that are too short are slices of a longer buffer, so a function
! that writes or reads past the end touches only the test's spare elements.
program bmi_test_errors
  use bmif_2_0, only: BMI_MAX_TYPE_NAME, BMI_MAX_UNITS_NAME, BMI_MAX_VAR_NAME, BMI_SUCCESS
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  character(len=*), parameter :: UNKNOWN = "NOT_A_VARIABLE"
  character(len=*), parameter :: VAR = "IVGTYP"   ! integer variable on the 2-D land grid
  character(len=*), parameter :: NETWORK_VAR = "streamflow"   ! on the channel network
  integer, parameter :: SPARE = 8

  call start_test()
  if (check_name == "calls_before_initialize_fail") then
     call check_calls_before_initialize_fail()
     call test_passed()
     stop
  end if

  call initialize_model(m)
  select case (check_name)
  case ("unknown_var_metadata")
     call check_unknown_var_metadata()
  case ("unknown_var_get_value")
     call check_unknown_var_get_value()
  case ("unknown_var_set_value")
     call check_unknown_var_set_value()
  case ("unknown_grid")
     call check_unknown_grid(999)
     call check_unknown_grid(-1)
  case ("get_value_short_dest")
     call check_get_value_short_dest()
  case ("set_value_short_src")
     call check_set_value_short_src()
  case ("get_value_at_indices_bad_index")
     call check_get_value_at_indices_bad_index()
  case ("set_value_at_indices_bad_index")
     call check_set_value_at_indices_bad_index()
  case ("get_value_at_indices_size_mismatch")
     call check_get_value_at_indices_size_mismatch()
  case ("grid_functions_outputs_on_failure")
     call check_grid_functions_outputs_on_failure()
  case ("grid_buffer_wrong_size")
     call check_grid_buffer_wrong_size()
  case ("type_mismatch")
     call check_type_mismatch()
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  integer function var_size()
    integer :: grid
    call assert_success(m%get_var_grid(VAR, grid), "get_var_grid('" // VAR // "')")
    call assert_success(m%get_grid_size(grid, var_size), "get_grid_size(" // to_str(grid) // ")")
  end function var_size

  ! The variables, and so the name lists, depend on the configuration, which
  ! initialize reads.
  subroutine check_calls_before_initialize_fail()
    double precision :: time
    integer :: grid, n, values(1)
    character(len=BMI_MAX_VAR_NAME), pointer :: names(:)
    call assert_failure(m%get_current_time(time), "get_current_time before initialize")
    call assert_failure(m%get_end_time(time), "get_end_time before initialize")
    call assert_failure(m%get_time_step(time), "get_time_step before initialize")
    call assert_failure(m%get_input_item_count(n), "get_input_item_count before initialize")
    call assert_failure(m%get_output_item_count(n), "get_output_item_count before initialize")
    call assert_failure(m%get_input_var_names(names), "get_input_var_names before initialize")
    call assert_failure(m%get_output_var_names(names), "get_output_var_names before initialize")
    call assert_failure(m%get_var_grid(VAR, grid), "get_var_grid before initialize")
    call assert_failure(m%get_grid_size(0, n), "get_grid_size(0) before initialize")
    call assert_failure(m%get_value(VAR, values), "get_value before initialize")
    call assert_failure(m%update(), "update before initialize")
  end subroutine check_calls_before_initialize_fail

  subroutine check_unknown_var_metadata()
    character(len=BMI_MAX_TYPE_NAME) :: text
    character(len=BMI_MAX_UNITS_NAME) :: units
    integer :: value
    call assert_failure(m%get_var_grid(UNKNOWN, value), "get_var_grid('" // UNKNOWN // "')")
    call assert_failure(m%get_var_type(UNKNOWN, text), "get_var_type('" // UNKNOWN // "')")
    call assert_failure(m%get_var_units(UNKNOWN, units), "get_var_units('" // UNKNOWN // "')")
    call assert_failure(m%get_var_itemsize(UNKNOWN, value), "get_var_itemsize('" // UNKNOWN // "')")
    call assert_failure(m%get_var_nbytes(UNKNOWN, value), "get_var_nbytes('" // UNKNOWN // "')")
    call assert_failure(m%get_var_location(UNKNOWN, text), "get_var_location('" // UNKNOWN // "')")
  end subroutine check_unknown_var_metadata

  subroutine check_unknown_var_get_value()
    integer :: ibuf(4)
    real :: rbuf(4)
    double precision :: dbuf(4)
    ibuf = SENTINEL_INT
    rbuf = SENTINEL_REAL
    dbuf = SENTINEL_DBLE
    call assert_failure(m%get_value(UNKNOWN, ibuf), "get_value('" // UNKNOWN // "') into integers")
    call assert_failure(m%get_value(UNKNOWN, rbuf), "get_value('" // UNKNOWN // "') into reals")
    call assert_failure(m%get_value(UNKNOWN, dbuf), "get_value('" // UNKNOWN // "') into doubles")
  end subroutine check_unknown_var_get_value

  subroutine check_unknown_var_set_value()
    call assert_failure(m%set_value(UNKNOWN, [1, 2]), "set_value('" // UNKNOWN // "') from integers")
    call assert_failure(m%set_value(UNKNOWN, [1.0, 2.0]), "set_value('" // UNKNOWN // "') from reals")
    call assert_failure(m%set_value(UNKNOWN, [1d0, 2d0]), "set_value('" // UNKNOWN // "') from doubles")
  end subroutine check_unknown_var_set_value

  subroutine check_unknown_grid(grid)
    integer, intent(in) :: grid
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    integer :: value
    integer :: grid_shape(2 + SPARE)
    double precision :: coords(2 + SPARE)
    call assert_failure(m%get_grid_type(grid, gtype), "get_grid_type(" // to_str(grid) // ")")
    call assert_failure(m%get_grid_rank(grid, value), "get_grid_rank(" // to_str(grid) // ")")
    call assert_failure(m%get_grid_size(grid, value), "get_grid_size(" // to_str(grid) // ")")
    grid_shape = SENTINEL_INT
    call assert_failure(m%get_grid_shape(grid, grid_shape(1:2)), "get_grid_shape(" // to_str(grid) // ")")
    call expect_whole_int(grid_shape, 2, "get_grid_shape(" // to_str(grid) // ")")
    coords = SENTINEL_DBLE
    call assert_failure(m%get_grid_x(grid, coords(1:2)), "get_grid_x(" // to_str(grid) // ")")
    call expect_whole_dble(coords, 2, "get_grid_x(" // to_str(grid) // ")")
    coords = SENTINEL_DBLE
    call assert_failure(m%get_grid_y(grid, coords(1:2)), "get_grid_y(" // to_str(grid) // ")")
    call expect_whole_dble(coords, 2, "get_grid_y(" // to_str(grid) // ")")
  end subroutine check_unknown_grid

  subroutine check_get_value_short_dest()
    integer, allocatable :: buf(:)
    integer :: n
    n = var_size()
    allocate(buf(n + SPARE), source=SENTINEL_INT)
    call assert_failure(m%get_value(VAR, buf(1:n-1)), &
         "get_value('" // VAR // "') into " // to_str(n - 1) // " values (needs " // to_str(n) // ")")
    call assert_true(all(buf(n:) == SENTINEL_INT), "get_value wrote past the end of its buffer")
  end subroutine check_get_value_short_dest

  subroutine check_set_value_short_src()
    integer, allocatable :: buf(:)
    integer :: n
    n = var_size()
    allocate(buf(n + SPARE))
    call assert_success(m%get_value(VAR, buf(1:n)), "get_value('" // VAR // "')")
    buf(n+1:) = buf(n)
    call assert_failure(m%set_value(VAR, buf(1:n-1)), &
         "set_value('" // VAR // "') from " // to_str(n - 1) // " values (needs " // to_str(n) // ")")
  end subroutine check_set_value_short_src

  subroutine check_get_value_at_indices_bad_index()
    integer :: dest(1 + SPARE)
    integer :: n
    n = var_size()
    dest = SENTINEL_INT
    call assert_failure(m%get_value_at_indices(VAR, dest(1:1), [n + 1]), &
         "get_value_at_indices('" // VAR // "', [" // to_str(n + 1) // "]), past the last index " // to_str(n))
    call assert_failure(m%get_value_at_indices(VAR, dest(1:1), [0]), &
         "get_value_at_indices('" // VAR // "', [0]), before the first index 1")
  end subroutine check_get_value_at_indices_bad_index

  subroutine check_set_value_at_indices_bad_index()
    integer :: n
    n = var_size()
    call assert_failure(m%set_value_at_indices(VAR, [n + 1], [1]), &
         "set_value_at_indices('" // VAR // "', [" // to_str(n + 1) // "]), past the last index " // to_str(n))
  end subroutine check_set_value_at_indices_bad_index

  subroutine check_get_value_at_indices_size_mismatch()
    integer :: dest(2 + SPARE)
    dest = SENTINEL_INT
    call assert_failure(m%get_value_at_indices(VAR, dest(1:2), [1, 2, 3]), &
         "get_value_at_indices('" // VAR // "') with 3 indices and room for 2 values")
    call assert_true(all(dest(3:) == SENTINEL_INT), "get_value_at_indices wrote past the end of its buffer")
  end subroutine check_get_value_at_indices_size_mismatch

  ! A grid function that returns BMI_FAILURE leaves its output array as it
  ! was, or sets all of it to -1: never only part of it, and nothing past its
  ! end. (Fortran makes an intent(out) array undefined on entry, so both are
  ! fine.) None may crash when its buffer has a sensible size.
  subroutine check_grid_functions_outputs_on_failure()
    integer :: grid, rank
    double precision :: dvals(2 + SPARE)
    integer :: ivals(4 + SPARE)
    call assert_success(m%get_var_grid(VAR, grid), "get_var_grid('" // VAR // "')")
    call assert_success(m%get_grid_rank(grid, rank), "get_grid_rank(" // to_str(grid) // ")")
    call assert_equal(rank, 2, "rank of the grid of '" // VAR // "'")

    dvals = SENTINEL_DBLE
    if (m%get_grid_spacing(grid, dvals(1:2)) /= BMI_SUCCESS) call expect_whole_dble(dvals, 2, "get_grid_spacing")
    dvals = SENTINEL_DBLE
    if (m%get_grid_origin(grid, dvals(1:2)) /= BMI_SUCCESS) call expect_whole_dble(dvals, 2, "get_grid_origin")
    dvals = SENTINEL_DBLE
    if (m%get_grid_z(grid, dvals(1:2)) /= BMI_SUCCESS) call expect_whole_dble(dvals, 2, "get_grid_z")
    ivals = SENTINEL_INT
    if (m%get_grid_edge_nodes(grid, ivals(1:4)) /= BMI_SUCCESS) call expect_whole_int(ivals, 4, "get_grid_edge_nodes")
    ivals = SENTINEL_INT
    if (m%get_grid_face_edges(grid, ivals(1:4)) /= BMI_SUCCESS) call expect_whole_int(ivals, 4, "get_grid_face_edges")
    ivals = SENTINEL_INT
    if (m%get_grid_face_nodes(grid, ivals(1:4)) /= BMI_SUCCESS) call expect_whole_int(ivals, 4, "get_grid_face_nodes")
    ivals = SENTINEL_INT
    if (m%get_grid_nodes_per_face(grid, ivals(1:4)) /= BMI_SUCCESS) &
         call expect_whole_int(ivals, 4, "get_grid_nodes_per_face")
  end subroutine check_grid_functions_outputs_on_failure

  ! A grid function given a buffer of the wrong size fails, and writes no
  ! further than the buffer's end
  subroutine check_grid_buffer_wrong_size()
    integer :: grid, n_edges, n_nodes, grid_shape(2)
    double precision :: dvals(3 + SPARE)
    double precision, allocatable :: coords(:)
    integer, allocatable :: ivals(:)
    call assert_success(m%get_var_grid(VAR, grid), "get_var_grid('" // VAR // "')")
    ! the shape has get_grid_rank values, and x and y one per column and row
    allocate(ivals(3 + SPARE), source=SENTINEL_INT)
    call assert_failure(m%get_grid_shape(grid, ivals(1:3)), "get_grid_shape(" // to_str(grid) // &
         ") into 3 values, for a grid of rank 2")
    call expect_whole_int(ivals, 3, "get_grid_shape")
    call assert_success(m%get_grid_shape(grid, grid_shape), "get_grid_shape(" // to_str(grid) // ")")
    allocate(coords(grid_shape(2) + 1 + SPARE), source=SENTINEL_DBLE)
    call assert_failure(m%get_grid_x(grid, coords(1:grid_shape(2) - 1)), "get_grid_x(" // to_str(grid) // &
         ") into one value fewer than the " // to_str(grid_shape(2)) // " columns")
    call expect_whole_dble(coords, grid_shape(2) - 1, "get_grid_x")
    deallocate(coords)
    allocate(coords(grid_shape(1) + 1 + SPARE), source=SENTINEL_DBLE)
    call assert_failure(m%get_grid_y(grid, coords(1:grid_shape(1) + 1)), "get_grid_y(" // to_str(grid) // &
         ") into one value more than the " // to_str(grid_shape(1)) // " rows")
    call expect_whole_dble(coords, grid_shape(1) + 1, "get_grid_y")
    deallocate(ivals, coords)
    dvals = SENTINEL_DBLE
    call assert_failure(m%get_grid_spacing(grid, dvals(1:3)), "get_grid_spacing(" // to_str(grid) // &
         ") into 3 values, for a grid of rank 2")
    call expect_whole_dble(dvals, 3, "get_grid_spacing")
    dvals = SENTINEL_DBLE
    call assert_failure(m%get_grid_origin(grid, dvals(1:1)), "get_grid_origin(" // to_str(grid) // &
         ") into 1 value, for a grid of rank 2")
    call expect_whole_dble(dvals, 1, "get_grid_origin")

    call assert_success(m%get_var_grid(NETWORK_VAR, grid), "get_var_grid('" // NETWORK_VAR // "')")
    call assert_success(m%get_grid_edge_count(grid, n_edges), "get_grid_edge_count(" // to_str(grid) // ")")
    allocate(ivals(2 * n_edges - 1 + SPARE), source=SENTINEL_INT)
    call assert_failure(m%get_grid_edge_nodes(grid, ivals(1:2 * n_edges - 1)), "get_grid_edge_nodes(" // &
         to_str(grid) // ") into one value fewer than 2 per edge")
    call expect_whole_int(ivals, 2 * n_edges - 1, "get_grid_edge_nodes")
    ivals = SENTINEL_INT
    call assert_failure(m%get_grid_nodes_per_face(grid, ivals(1:1)), "get_grid_nodes_per_face(" // &
         to_str(grid) // ") into 1 value, for a grid without faces")
    call expect_whole_int(ivals, 1, "get_grid_nodes_per_face")
    ! the network's x and y have one value per node
    call assert_success(m%get_grid_node_count(grid, n_nodes), "get_grid_node_count(" // to_str(grid) // ")")
    allocate(coords(n_nodes + SPARE), source=SENTINEL_DBLE)
    call assert_failure(m%get_grid_x(grid, coords(1:n_nodes - 1)), "get_grid_x(" // to_str(grid) // &
         ") into one value fewer than the " // to_str(n_nodes) // " nodes")
    call expect_whole_dble(coords, n_nodes - 1, "get_grid_x")
    coords = SENTINEL_DBLE
    call assert_failure(m%get_grid_y(grid, coords(1:n_nodes - 1)), "get_grid_y(" // to_str(grid) // &
         ") into one value fewer than the " // to_str(n_nodes) // " nodes")
    call expect_whole_dble(coords, n_nodes - 1, "get_grid_y")
  end subroutine check_grid_buffer_wrong_size

  ! A buffer, index list or pointer of another type than the variable's fails
  ! and is left alone: get_value never converts.
  subroutine check_type_mismatch()
    character(len=*), parameter :: REAL_VAR = "soldrain"
    integer :: n, ibuf(2)
    real, allocatable :: rbuf(:)
    real :: rvals(2)
    integer, pointer :: iptr(:)
    n = var_size()
    allocate(rbuf(n), source=SENTINEL_REAL)
    call assert_failure(m%get_value(VAR, rbuf), "get_value('" // VAR // "'), an integer variable, into reals")
    call assert_true(all(rbuf == SENTINEL_REAL), "get_value('" // VAR // "') into reals wrote to the buffer")
    rbuf = 1.0
    call assert_failure(m%set_value(VAR, rbuf), "set_value('" // VAR // "'), an integer variable, from reals")
    rvals = SENTINEL_REAL
    call assert_failure(m%get_value_at_indices(VAR, rvals, [1, 2]), &
         "get_value_at_indices('" // VAR // "'), an integer variable, into reals")
    call assert_true(all(rvals == SENTINEL_REAL), "get_value_at_indices into reals wrote to the buffer")
    ibuf = SENTINEL_INT
    call assert_failure(m%get_value_at_indices(REAL_VAR, ibuf, [1, 2]), &
         "get_value_at_indices('" // REAL_VAR // "'), a real variable, into integers")
    call assert_true(all(ibuf == SENTINEL_INT), "get_value_at_indices into integers wrote to the buffer")
    iptr => null()
    call assert_failure(m%get_value_ptr(REAL_VAR, iptr), "get_value_ptr('" // REAL_VAR // "') to integers")
    call assert_true(.not. associated(iptr), "get_value_ptr('" // REAL_VAR // "') to integers set the pointer")
  end subroutine check_type_mismatch

  ! values(1:n) was the output of a call that failed
  subroutine expect_whole_dble(values, n, what)
    double precision, intent(in) :: values(:)
    integer, intent(in) :: n
    character(len=*), intent(in) :: what
    call assert_true(all(values(n+1:) == SENTINEL_DBLE), what // " failed and wrote past the end of its output")
    call assert_true(all(values(1:n) == SENTINEL_DBLE) .or. all(values(1:n) == -1d0), &
         what // " failed and set its output to something other than all -1")
  end subroutine expect_whole_dble

  ! values(1:n) was the output of a call that failed
  subroutine expect_whole_int(values, n, what)
    integer, intent(in) :: values(:)
    integer, intent(in) :: n
    character(len=*), intent(in) :: what
    call assert_true(all(values(n+1:) == SENTINEL_INT), what // " failed and wrote past the end of its output")
    call assert_true(all(values(1:n) == SENTINEL_INT) .or. all(values(1:n) == -1), &
         what // " failed and set its output to something other than all -1")
  end subroutine expect_whole_int

end program bmi_test_errors
