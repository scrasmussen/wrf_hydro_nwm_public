! BMI ctests: running inside a host program that owns MPI, on one process or
! on several.
! usage: bmi_test_parallel <check> [<argument>]
!   host_comm           the host initializes MPI and passes a communicator
!                       with parallel_initialize
!   default_comm        the host initializes MPI but does not call
!                       parallel_initialize; WRF-Hydro should use MPI_COMM_WORLD
!   finalize_keeps_mpi  after finalize, the host can still use MPI and
!                       finalize it itself
!   sub_comm            WRF-Hydro runs on every process but the last, which
!                       the host leaves out of the communicator it passes
!   parallel_initialize_after_initialize_fails
!   parallel_initialize_null_comm_fails
!   parallel_initialize_without_mpi_fails
!                       parallel_initialize refuses to run after initialize,
!                       with MPI_COMM_NULL, or before the host has initialized
!                       MPI; the model then runs as without the call
!   partition_functions_unsupported
!                       get_grid_partition_size is get_grid_size; the other
!                       partition functions fail and fill their outputs with -1
!   probe <n>           MPI_COMM_WORLD has n processes: bmi_mpiexec.sh runs
!                       this to see whether mpiexec works here
!   dump <steps>        after <steps> updates, each process writes its part of
!                       each grid to dump.<rank>.txt, for bmi_mpi_partition.sh
!
! The checks run on one process without mpiexec, or under mpiexec (the
! bmi.mpi tests in CMakeLists.txt). Only process 0 prints the pass line, once
! every process has finished the check.
program bmi_test_parallel
  use mpi
  use bmif_2_0, only: BMI_MAX_TYPE_NAME, BMI_SUCCESS
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  integer :: comm, ierr, world_rank, world_size

  call start_test()
  if (check_name == "parallel_initialize_without_mpi_fails") then
     call check_without_mpi()
     call test_passed()
     stop
  end if

  call MPI_Init(ierr)
  call assert_equal(ierr, MPI_SUCCESS, "MPI_Init")
  call MPI_Comm_rank(MPI_COMM_WORLD, world_rank, ierr)
  call MPI_Comm_size(MPI_COMM_WORLD, world_size, ierr)
  select case (check_name)
  case ("probe")
     call assert_equal(world_size, test_arg_int(1), "processes in MPI_COMM_WORLD")
  case ("host_comm")
     call MPI_Comm_dup(MPI_COMM_WORLD, comm, ierr)
     call assert_success(m%parallel_initialize(comm), "parallel_initialize")
     call initialize_model(m)
     call assert_success(m%update(), "update")
  case ("default_comm")
     call initialize_model(m)
     call assert_success(m%update(), "update")
  case ("finalize_keeps_mpi")
     call check_finalize_keeps_mpi()
  case ("sub_comm")
     call check_sub_comm()
  case ("parallel_initialize_after_initialize_fails")
     call initialize_model(m)
     call MPI_Comm_dup(MPI_COMM_WORLD, comm, ierr)
     call assert_failure(m%parallel_initialize(comm), "parallel_initialize after initialize")
     call assert_success(m%update(), "update")
  case ("parallel_initialize_null_comm_fails")
     call assert_failure(m%parallel_initialize(MPI_COMM_NULL), "parallel_initialize(MPI_COMM_NULL)")
     call initialize_model(m)
     call assert_success(m%update(), "update")
  case ("partition_functions_unsupported")
     call initialize_model(m)
     call check_partition_functions("IVGTYP")
     call check_partition_functions("streamflow")
  case ("dump")
     call check_dump(test_arg_int(1))
  case default
     call test_fail("unknown check")
  end select
  ! A process that fails stops with an error, and mpiexec then ends the
  ! others, so none of them gets past this barrier.
  call MPI_Barrier(MPI_COMM_WORLD, ierr)
  call MPI_Finalize(ierr)
  call assert_equal(ierr, MPI_SUCCESS, "MPI_Finalize by the host")
  if (world_rank == 0) call test_passed()

contains

  subroutine check_finalize_keeps_mpi()
    logical :: finalized
    integer :: one, total
    call MPI_Comm_dup(MPI_COMM_WORLD, comm, ierr)
    call assert_success(m%parallel_initialize(comm), "parallel_initialize")
    call initialize_model(m)
    call assert_success(m%update(), "update")
    call test_note("calling finalize")
    call assert_success(m%finalize(), "finalize")
    call MPI_Finalized(finalized, ierr)
    call assert_true(.not. finalized, "finalize called MPI_Finalize, but the host owns MPI")
    one = 1
    call MPI_Allreduce(one, total, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD, ierr)
    call assert_equal(ierr, MPI_SUCCESS, "MPI_Allreduce after finalize")
    call assert_equal(total, world_size, "sum of 1 over the processes after finalize")
  end subroutine check_finalize_keeps_mpi

  ! WRF-Hydro must keep to the communicator it is given. Had it used
  ! MPI_COMM_WORLD, it would have waited for the process left out, or split
  ! its grids for one process too many.
  subroutine check_sub_comm()
    integer :: color, one, total
    call assert_true(world_size >= 2, "sub_comm needs 2 processes or more, not " // to_str(world_size))
    color = merge(1, 0, world_rank == world_size - 1)
    call MPI_Comm_split(MPI_COMM_WORLD, color, world_rank, comm, ierr)
    call assert_equal(ierr, MPI_SUCCESS, "MPI_Comm_split")
    if (color == 0) then
       call assert_success(m%parallel_initialize(comm), "parallel_initialize")
       call initialize_model(m)
       call assert_success(m%update(), "update")
       call assert_success(m%update(), "update")
       call assert_success(m%finalize(), "finalize")
    else
       call test_note("process " // to_str(world_rank) // " is left out of WRF-Hydro's communicator")
    end if
    one = 1
    call MPI_Allreduce(one, total, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD, ierr)
    call assert_equal(total, world_size, "sum of 1 over MPI_COMM_WORLD after finalize")
    call MPI_Comm_free(comm, ierr)
  end subroutine check_sub_comm

  ! Without MPI_Init by the host, parallel_initialize refuses, and WRF-Hydro
  ! initializes MPI itself in initialize, and finalizes it in finalize.
  subroutine check_without_mpi()
    logical :: started, finished
    call assert_failure(m%parallel_initialize(MPI_COMM_WORLD), "parallel_initialize before MPI_Init")
    call MPI_Initialized(started, ierr)
    call assert_true(.not. started, "the refused parallel_initialize initialized MPI")
    call initialize_model(m)
    call assert_success(m%update(), "update")
    call assert_success(m%finalize(), "finalize")
    call MPI_Finalized(finished, ierr)
    call assert_true(finished, "finalize left the MPI that WRF-Hydro initialized running")
  end subroutine check_without_mpi

  subroutine check_partition_functions(var)
    character(len=*), intent(in) :: var
    integer :: grid, grid_size, part_size
    integer :: a(4), b(4)
    call assert_success(m%get_var_grid(var, grid), "get_var_grid('" // var // "')")
    call assert_success(m%get_grid_size(grid, grid_size), "get_grid_size")
    part_size = SENTINEL_INT
    call assert_success(m%get_grid_partition_size(grid, part_size), "get_grid_partition_size")
    call assert_equal(part_size, grid_size, "get_grid_partition_size, against get_grid_size")
    a = SENTINEL_INT
    b = SENTINEL_INT
    call assert_failure(m%get_grid_partition_range(grid, a, b), "get_grid_partition_range")
    call assert_unset(a, "get_grid_partition_range's start")
    call assert_unset(b, "get_grid_partition_range's end")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_global_node_nr(grid, a), "get_grid_global_node_nr")
    call assert_unset(a, "get_grid_global_node_nr")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_global_edge_nr(grid, a), "get_grid_global_edge_nr")
    call assert_unset(a, "get_grid_global_edge_nr")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_global_face_nr(grid, a), "get_grid_global_face_nr")
    call assert_unset(a, "get_grid_global_face_nr")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_node_partition(grid, a), "get_grid_node_partition")
    call assert_unset(a, "get_grid_node_partition")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_edge_partition(grid, a), "get_grid_edge_partition")
    call assert_unset(a, "get_grid_edge_partition")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_face_partition(grid, a), "get_grid_face_partition")
    call assert_unset(a, "get_grid_face_partition")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_partition_node_count(grid, a), "get_grid_partition_node_count")
    call assert_unset(a, "get_grid_partition_node_count")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_partition_edge_count(grid, a), "get_grid_partition_edge_count")
    call assert_unset(a, "get_grid_partition_edge_count")
    a = SENTINEL_INT
    call assert_failure(m%get_grid_partition_face_count(grid, a), "get_grid_partition_face_count")
    call assert_unset(a, "get_grid_partition_face_count")
  end subroutine check_partition_functions

  ! an unsupported function's output is filled with -1
  subroutine assert_unset(values, what)
    integer, intent(in) :: values(:)
    character(len=*), intent(in) :: what
    call assert_true(all(values == -1), what // ": got [" // to_str(values) // "], expected -1 throughout")
  end subroutine assert_unset

  ! After n_steps updates, write this process's part of each grid to
  ! dump.<rank>.txt, a line per land cell, soil cell, routing cell, channel
  ! node and edge, lake and bucket. Each is located by its coordinates and
  ! carries the variables' values there:
  !   land <x> <y> <IVGTYP> <ISLTYP> <soldrain>
  !   soil <x> <y> <z> <SMOIS> <TSLB>
  !   routing <x> <y> <sfcheadsubrt> <zwattablrt>
  !   node <longitude> <latitude> <streamflow>
  !   edge <longitude> <latitude> <longitude> <latitude>   (the upstream node first)
  !   lake <longitude> <latitude> <RESHT> <QLAKEO>
  !   bucket <longitude> <latitude> <z_gwsubbas> <qout_gwsubbas>
  ! A grid the run does not have gets no lines. Lines starting with #
  ! describe the part.
  subroutine check_dump(n_steps)
    integer, intent(in) :: n_steps
    integer :: unit, step
    call initialize_model(m)
    do step = 1, n_steps
       call assert_success(m%update(), "update")
    end do
    open(newunit=unit, file="dump." // to_str(world_rank) // ".txt", status="replace", action="write")
    write(unit, '(a)') "# process " // to_str(world_rank) // " of " // to_str(world_size) // &
         ", after " // to_str(n_steps) // " updates"
    call dump_land(unit)
    call dump_soil(unit)
    call dump_routing(unit)
    call dump_channel(unit)
    call dump_points(unit, "lake", "RESHT", "QLAKEO")
    call dump_points(unit, "bucket", "z_gwsubbas", "qout_gwsubbas")
    close(unit)
  end subroutine check_dump

  ! get_value of a real or double precision variable, as doubles
  function values_of(var, n) result(values)
    character(len=*), intent(in) :: var
    integer, intent(in) :: n
    double precision, allocatable :: values(:)
    character(len=BMI_MAX_TYPE_NAME) :: vtype
    integer :: status, n_untouched
    call assert_success(m%get_var_type(var, vtype), "get_var_type('" // var // "')")
    call get_typed(m, var, trim(vtype), n, values, status, n_untouched)
    call assert_success(status, "get_value('" // var // "')")
  end function values_of

  ! Whether the run has the variable (and so its grid); the BMI warns when it
  ! has not
  logical function has_var(var)
    character(len=*), intent(in) :: var
    integer :: grid
    has_var = m%get_var_grid(var, grid) == BMI_SUCCESS
  end function has_var

  subroutine dump_land(unit)
    integer, intent(in) :: unit
    integer :: grid, nx, ny, i, j, k
    integer, allocatable :: grid_shape(:), ivgtyp(:), isltyp(:)
    real, allocatable :: soldrain(:)
    double precision, allocatable :: x(:), y(:)
    call assert_success(m%get_var_grid("IVGTYP", grid), "get_var_grid('IVGTYP')")
    allocate(grid_shape(2))
    call assert_success(m%get_grid_shape(grid, grid_shape), "get_grid_shape (land)")
    ny = grid_shape(1)
    nx = grid_shape(2)
    allocate(x(nx), y(ny))
    call assert_success(m%get_grid_x(grid, x), "get_grid_x (land)")
    call assert_success(m%get_grid_y(grid, y), "get_grid_y (land)")
    allocate(ivgtyp(nx * ny), isltyp(nx * ny), soldrain(nx * ny))
    call assert_success(m%get_value_int("IVGTYP", ivgtyp), "get_value('IVGTYP')")
    call assert_success(m%get_value_int("ISLTYP", isltyp), "get_value('ISLTYP')")
    call assert_success(m%get_value_float("soldrain", soldrain), "get_value('soldrain')")
    write(unit, '(a)') "# land: " // to_str(ny) // " rows of " // to_str(nx) // " cells"
    do j = 1, ny
       do i = 1, nx
          k = (j - 1) * nx + i      ! x varies fastest
          write(unit, '(a, 2(1x, f0.4), 2(1x, i0), 1x, es15.8)') &
               "land", x(i), y(j), ivgtyp(k), isltyp(k), soldrain(k)
       end do
    end do
  end subroutine dump_land

  ! the soil grid: x and y of the land grid, z per layer; values x fastest,
  ! then y, then the layers
  subroutine dump_soil(unit)
    integer, intent(in) :: unit
    integer :: grid, nx, ny, nz, i, j, l, k
    integer :: grid_shape(3)
    double precision, allocatable :: x(:), y(:), z(:), smois(:), tslb(:)
    if (.not. has_var("SMOIS")) return
    call assert_success(m%get_var_grid("SMOIS", grid), "get_var_grid('SMOIS')")
    call assert_success(m%get_grid_shape(grid, grid_shape), "get_grid_shape (soil)")
    nz = grid_shape(1)
    ny = grid_shape(2)
    nx = grid_shape(3)
    allocate(x(nx), y(ny), z(nz))
    call assert_success(m%get_grid_x(grid, x), "get_grid_x (soil)")
    call assert_success(m%get_grid_y(grid, y), "get_grid_y (soil)")
    call assert_success(m%get_grid_z(grid, z), "get_grid_z (soil)")
    smois = values_of("SMOIS", nx * ny * nz)
    tslb = values_of("TSLB", nx * ny * nz)
    write(unit, '(a)') "# soil: " // to_str(nz) // " layers of " // to_str(ny) // " rows of " // to_str(nx) // " cells"
    do l = 1, nz
       do j = 1, ny
          do i = 1, nx
             k = i + nx * (j - 1) + nx * ny * (l - 1)
             write(unit, '(a, 3(1x, f0.4), 2(1x, es15.8))') "soil", x(i), y(j), z(l), smois(k), tslb(k)
          end do
       end do
    end do
  end subroutine dump_soil

  subroutine dump_routing(unit)
    integer, intent(in) :: unit
    integer :: grid, nx, ny, i, j, k
    integer :: grid_shape(2)
    double precision, allocatable :: x(:), y(:), head(:), table(:)
    if (.not. has_var("sfcheadsubrt")) return
    call assert_success(m%get_var_grid("sfcheadsubrt", grid), "get_var_grid('sfcheadsubrt')")
    call assert_success(m%get_grid_shape(grid, grid_shape), "get_grid_shape (routing)")
    ny = grid_shape(1)
    nx = grid_shape(2)
    allocate(x(nx), y(ny))
    call assert_success(m%get_grid_x(grid, x), "get_grid_x (routing)")
    call assert_success(m%get_grid_y(grid, y), "get_grid_y (routing)")
    head = values_of("sfcheadsubrt", nx * ny)
    table = values_of("zwattablrt", nx * ny)
    write(unit, '(a)') "# routing: " // to_str(ny) // " rows of " // to_str(nx) // " cells"
    do j = 1, ny
       do i = 1, nx
          k = i + nx * (j - 1)
          write(unit, '(a, 2(1x, f0.4), 2(1x, es15.8))') "routing", x(i), y(j), head(k), table(k)
       end do
    end do
  end subroutine dump_routing

  ! nodes without edges, located by longitude and latitude, with two
  ! variables
  subroutine dump_points(unit, kind, var1, var2)
    integer, intent(in) :: unit
    character(len=*), intent(in) :: kind, var1, var2
    integer :: grid, n, k
    double precision, allocatable :: x(:), y(:), a(:), b(:)
    if (.not. has_var(var1)) return
    call assert_success(m%get_var_grid(var1, grid), "get_var_grid('" // var1 // "')")
    call assert_success(m%get_grid_node_count(grid, n), "get_grid_node_count (" // kind // ")")
    allocate(x(n), y(n))
    call assert_success(m%get_grid_x(grid, x), "get_grid_x (" // kind // ")")
    call assert_success(m%get_grid_y(grid, y), "get_grid_y (" // kind // ")")
    a = values_of(var1, n)
    b = values_of(var2, n)
    write(unit, '(a)') "# " // kind // ": " // to_str(n) // " nodes"
    do k = 1, n
       write(unit, '(a, 2(1x, f0.6), 2(1x, es15.8))') kind, x(k), y(k), a(k), b(k)
    end do
  end subroutine dump_points

  subroutine dump_channel(unit)
    integer, intent(in) :: unit
    integer :: grid, n, n_edges, k, a, b
    integer, allocatable :: edge_nodes(:)
    real, allocatable :: streamflow(:)
    double precision, allocatable :: x(:), y(:)
    call assert_success(m%get_var_grid("streamflow", grid), "get_var_grid('streamflow')")
    call assert_success(m%get_grid_node_count(grid, n), "get_grid_node_count (channel)")
    call assert_success(m%get_grid_edge_count(grid, n_edges), "get_grid_edge_count (channel)")
    allocate(x(n), y(n), streamflow(n), edge_nodes(2 * n_edges))
    call assert_success(m%get_grid_x(grid, x), "get_grid_x (channel)")
    call assert_success(m%get_grid_y(grid, y), "get_grid_y (channel)")
    call assert_success(m%get_value_float("streamflow", streamflow), "get_value('streamflow')")
    call assert_success(m%get_grid_edge_nodes(grid, edge_nodes), "get_grid_edge_nodes")
    call assert_true(all(edge_nodes >= 0 .and. edge_nodes < n), "the node ids of get_grid_edge_nodes are " // &
         "not all within [0, " // to_str(n - 1) // "]")
    write(unit, '(a)') "# channel: " // to_str(n) // " nodes, " // to_str(n_edges) // " edges"
    do k = 1, n
       write(unit, '(a, 2(1x, f0.6), 1x, es15.8)') "node", x(k), y(k), streamflow(k)
    end do
    do k = 1, n_edges
       a = edge_nodes(2*k - 1) + 1
       b = edge_nodes(2*k) + 1
       write(unit, '(a, 4(1x, f0.6))') "edge", x(a), y(a), x(b), y(b)
    end do
  end subroutine dump_channel

end program bmi_test_parallel
