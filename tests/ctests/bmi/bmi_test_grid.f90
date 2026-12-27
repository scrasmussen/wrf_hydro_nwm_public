! BMI ctests: grid geometry and topology for the Croton NY case.
! usage: bmi_test_grid <check> <variable> [expected values...]
!   structured <var> <ny> <nx>       uniform_rectilinear, rank 2, shape [ny, nx]
!   rectilinear <var> <nz> <ny> <nx> rectilinear, rank 3, shape [nz, ny, nx],
!                                    with nx x, ny y and nz z coordinates
!   soil_axes <var> <land var> <z>...
!                                    the x and y of the land grid of <land var>,
!                                    and the z given, one per layer
!   spacing <var> <dy> <dx>          get_grid_spacing = [dy, dx]
!   origin <var> <y0> <x0>           get_grid_origin = [y0, x0], within 1 m
!   x_y <var> <ny> <nx> <y0> <x0> <dy> <dx>
!                                    node coordinates: ascending, evenly spaced
!   node_count <var> <n>             get_grid_node_count = n
!   unstructured <var> <n> <edges>   unstructured, rank 2, n nodes, so many
!                                    edges (none for lakes and buckets), and no
!                                    faces
!   edges <var>                      the edges of a network: every node id is
!                                    within [0, n-1], no node has two edges
!                                    downstream, and every path ends at an outlet
!   lon_lat <var> <n> <lat_min> <lat_max> <lon_min> <lon_max>
!                                    every node lies inside the box
!   not_applicable <var>             the functions for other types of grid,
!                                    and get_grid_z on a grid of rank 2, fail
!                                    and fill their outputs with -1
!   no_coordinates <var> <dy> <dx>   run without a usable LAND_SPATIAL_META_FLNM:
!                                    spacing = [dy, dx], but origin, x and y fail
!
! The expected values come from the case's files: for the land grid,
! GEOGRID_LDASOUT_Spatial_Metadata.nc, whose node coordinates are cell centres
! in projected metres; the origin is the south-west cell centre. For the
! channel network, Fulldom_hires.nc (gridded routing: a node per channel
! cell, an edge to the cell its flow direction points to) or Route_Link.nc
! (reach routing: a node per reach, an edge to its "to" reach). Channel nodes
! are located by longitude and latitude. The soil grid has the land grid's x
! and y, and a z per layer: the depth of its middle, negative down. The
! routing grid's coordinates come from Fulldom_hires.nc. Lakes are located as
! in LAKEPARM.nc, groundwater buckets at the middle of their basin
! (GWBASINS.nc), or of their reach with user-defined mapping.
program bmi_test_grid
  use bmif_2_0, only: BMI_MAX_TYPE_NAME
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  character(len=:), allocatable :: var
  integer :: grid

  call start_test()
  var = test_arg(1)
  call initialize_model(m)
  call assert_success(m%get_var_grid(var, grid), "get_var_grid('" // var // "')")
  select case (check_name)
  case ("structured")
     call check_structured(test_arg_int(2), test_arg_int(3))
  case ("rectilinear")
     call check_rectilinear(test_arg_int(2), test_arg_int(3), test_arg_int(4))
  case ("soil_axes")
     call check_soil_axes(test_arg(2))
  case ("spacing")
     call check_spacing(test_arg_dble(2), test_arg_dble(3))
  case ("origin")
     call check_origin(test_arg_dble(2), test_arg_dble(3))
  case ("x_y")
     call check_x_y()
  case ("node_count")
     call check_node_count(test_arg_int(2))
  case ("unstructured")
     call check_unstructured(test_arg_int(2), test_arg_int(3))
  case ("edges")
     call check_edges()
  case ("lon_lat")
     call check_lon_lat()
  case ("not_applicable")
     call check_not_applicable()
  case ("no_coordinates")
     call check_no_coordinates(test_arg_dble(2), test_arg_dble(3))
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  ! "get_grid_xxx(<grid>)", for messages
  function call_name(function_name) result(text)
    character(len=*), intent(in) :: function_name
    character(len=:), allocatable :: text
    text = function_name // "(" // to_str(grid) // ")"
  end function call_name

  subroutine check_structured(ny, nx)
    integer, intent(in) :: ny, nx
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    integer :: rank, n
    integer, allocatable :: grid_shape(:)
    call assert_success(m%get_grid_type(grid, gtype), call_name("get_grid_type"))
    call assert_equal(gtype, "uniform_rectilinear", call_name("get_grid_type"))
    call assert_success(m%get_grid_rank(grid, rank), call_name("get_grid_rank"))
    call assert_equal(rank, 2, call_name("get_grid_rank"))
    allocate(grid_shape(rank))
    call assert_success(m%get_grid_shape(grid, grid_shape), call_name("get_grid_shape"))
    call assert_equal(grid_shape, [ny, nx], call_name("get_grid_shape"))
    call assert_success(m%get_grid_size(grid, n), call_name("get_grid_size"))
    call assert_equal(n, ny * nx, call_name("get_grid_size"))
  end subroutine check_structured

  subroutine check_rectilinear(nz, ny, nx)
    integer, intent(in) :: nz, ny, nx
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    integer :: rank, n
    integer, allocatable :: grid_shape(:)
    double precision, allocatable :: x(:), y(:), z(:)
    call assert_success(m%get_grid_type(grid, gtype), call_name("get_grid_type"))
    call assert_equal(gtype, "rectilinear", call_name("get_grid_type"))
    call assert_success(m%get_grid_rank(grid, rank), call_name("get_grid_rank"))
    call assert_equal(rank, 3, call_name("get_grid_rank"))
    allocate(grid_shape(rank))
    call assert_success(m%get_grid_shape(grid, grid_shape), call_name("get_grid_shape"))
    call assert_equal(grid_shape, [nz, ny, nx], call_name("get_grid_shape"))
    call assert_success(m%get_grid_size(grid, n), call_name("get_grid_size"))
    call assert_equal(n, nz * ny * nx, call_name("get_grid_size"))
    allocate(x(nx), y(ny), z(nz))
    call assert_success(m%get_grid_x(grid, x), call_name("get_grid_x") // " into " // to_str(nx) // " values")
    call assert_success(m%get_grid_y(grid, y), call_name("get_grid_y") // " into " // to_str(ny) // " values")
    call assert_success(m%get_grid_z(grid, z), call_name("get_grid_z") // " into " // to_str(nz) // " values")
  end subroutine check_rectilinear

  ! x and y are those of the land grid, z the values given (to 1e-6 m)
  subroutine check_soil_axes(land_var)
    character(len=*), intent(in) :: land_var
    integer :: land, nz, k
    integer :: grid_shape(3)
    double precision, allocatable :: x(:), y(:), z(:), land_x(:), land_y(:)
    call assert_success(m%get_var_grid(land_var, land), "get_var_grid('" // land_var // "')")
    call assert_success(m%get_grid_shape(grid, grid_shape), call_name("get_grid_shape"))
    nz = grid_shape(1)
    call assert_equal(command_argument_count() - 3, nz, "z values given for the " // to_str(nz) // " layers")
    allocate(x(grid_shape(3)), y(grid_shape(2)), z(nz), source=SENTINEL_DBLE)
    allocate(land_x(grid_shape(3)), land_y(grid_shape(2)), source=SENTINEL_DBLE)
    call assert_success(m%get_grid_x(grid, x), call_name("get_grid_x"))
    call assert_success(m%get_grid_y(grid, y), call_name("get_grid_y"))
    call assert_success(m%get_grid_z(grid, z), call_name("get_grid_z"))
    call assert_success(m%get_grid_x(land, land_x), "get_grid_x(" // to_str(land) // "), the land grid")
    call assert_success(m%get_grid_y(land, land_y), "get_grid_y(" // to_str(land) // "), the land grid")
    call assert_true(same_values(x, land_x), call_name("get_grid_x") // " differs from the land grid's")
    call assert_true(same_values(y, land_y), call_name("get_grid_y") // " differs from the land grid's")
    do k = 1, nz
       call assert_close(z(k), test_arg_dble(2 + k), 1d-6, call_name("get_grid_z") // "(" // to_str(k) // ")")
    end do
  end subroutine check_soil_axes

  subroutine check_spacing(dy, dx)
    double precision, intent(in) :: dy, dx
    double precision :: spacing(2)
    spacing = SENTINEL_DBLE
    call assert_success(m%get_grid_spacing(grid, spacing), call_name("get_grid_spacing"))
    call assert_close(spacing(1), dy, 1d-6, call_name("get_grid_spacing") // "(1), y spacing")
    call assert_close(spacing(2), dx, 1d-6, call_name("get_grid_spacing") // "(2), x spacing")
  end subroutine check_spacing

  subroutine check_origin(y0, x0)
    double precision, intent(in) :: y0, x0
    double precision :: origin(2)
    origin = SENTINEL_DBLE
    call assert_success(m%get_grid_origin(grid, origin), call_name("get_grid_origin"))
    call assert_close(origin(1), y0, 1d0, call_name("get_grid_origin") // "(1), y")
    call assert_close(origin(2), x0, 1d0, call_name("get_grid_origin") // "(2), x")
  end subroutine check_origin

  subroutine check_x_y()
    integer :: ny, nx
    double precision :: y0, x0, dy, dx
    double precision, allocatable :: x(:), y(:)
    ny = test_arg_int(2)
    nx = test_arg_int(3)
    y0 = test_arg_dble(4)
    x0 = test_arg_dble(5)
    dy = test_arg_dble(6)
    dx = test_arg_dble(7)
    allocate(x(nx), source=SENTINEL_DBLE)
    allocate(y(ny), source=SENTINEL_DBLE)
    call assert_success(m%get_grid_x(grid, x), call_name("get_grid_x"))
    call assert_success(m%get_grid_y(grid, y), call_name("get_grid_y"))
    call expect_axis(x, nx, x0, dx, "x")
    call expect_axis(y, ny, y0, dy, "y")
  end subroutine check_x_y

  ! n coordinates, first = start, evenly spaced by step (to within 1 m)
  subroutine expect_axis(values, n, start, step, axis)
    double precision, intent(in) :: values(:), start, step
    integer, intent(in) :: n
    character(len=*), intent(in) :: axis
    integer :: i
    call assert_equal(size(values), n, "number of " // axis // " coordinates")
    call assert_close(values(1), start, 1d0, "first " // axis // " coordinate")
    do i = 2, n
       call assert_close(values(i) - values(i-1), step, 1d0, axis // "(" // to_str(i) // &
            ") - " // axis // "(" // to_str(i - 1) // ")")
    end do
  end subroutine expect_axis

  subroutine check_node_count(n)
    integer, intent(in) :: n
    integer :: n_nodes
    n_nodes = -1
    call assert_success(m%get_grid_node_count(grid, n_nodes), call_name("get_grid_node_count"))
    call assert_equal(n_nodes, n, call_name("get_grid_node_count"))
  end subroutine check_node_count

  ! An unstructured grid of n nodes located by x and y, with n_edges edges and
  ! no faces, so the face arrays are empty
  subroutine check_unstructured(n, n_edges)
    integer, intent(in) :: n, n_edges
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    integer :: rank, value
    integer :: empty(0)
    call assert_success(m%get_grid_type(grid, gtype), call_name("get_grid_type"))
    call assert_equal(gtype, "unstructured", call_name("get_grid_type"))
    call assert_success(m%get_grid_rank(grid, rank), call_name("get_grid_rank"))
    call assert_equal(rank, 2, call_name("get_grid_rank") // ", the coordinates x and y")
    value = -1
    call assert_success(m%get_grid_size(grid, value), call_name("get_grid_size"))
    call assert_equal(value, n, call_name("get_grid_size"))
    value = -1
    call assert_success(m%get_grid_node_count(grid, value), call_name("get_grid_node_count"))
    call assert_equal(value, n, call_name("get_grid_node_count"))
    value = -1
    call assert_success(m%get_grid_edge_count(grid, value), call_name("get_grid_edge_count"))
    call assert_equal(value, n_edges, call_name("get_grid_edge_count"))
    value = -1
    call assert_success(m%get_grid_face_count(grid, value), call_name("get_grid_face_count"))
    call assert_equal(value, 0, call_name("get_grid_face_count"))
    call assert_success(m%get_grid_nodes_per_face(grid, empty), call_name("get_grid_nodes_per_face") // &
         " into an empty array")
    call assert_success(m%get_grid_face_edges(grid, empty), call_name("get_grid_face_edges") // &
         " into an empty array")
    call assert_success(m%get_grid_face_nodes(grid, empty), call_name("get_grid_face_nodes") // &
         " into an empty array")
    if (n_edges == 0) call assert_success(m%get_grid_edge_nodes(grid, empty), &
         call_name("get_grid_edge_nodes") // " into an empty array")
  end subroutine check_unstructured

  ! A river network: each edge goes from a node to the node its water flows
  ! into, so a node is the upstream end of at most one edge, and following
  ! the edges down from any node ends at an outlet, a node without one.
  subroutine check_edges()
    integer :: n, n_edges, k, node, steps
    integer, allocatable :: edge_nodes(:), down(:)
    call assert_success(m%get_grid_node_count(grid, n), call_name("get_grid_node_count"))
    call assert_success(m%get_grid_edge_count(grid, n_edges), call_name("get_grid_edge_count"))
    call assert_true(n_edges >= 1 .and. n_edges < n, call_name("get_grid_edge_count") // " = " // &
         to_str(n_edges) // ", for " // to_str(n) // " nodes")
    allocate(edge_nodes(2 * n_edges), source=SENTINEL_INT)
    call assert_success(m%get_grid_edge_nodes(grid, edge_nodes), call_name("get_grid_edge_nodes"))
    call assert_true(all(edge_nodes >= 0 .and. edge_nodes < n), "node ids from " // &
         call_name("get_grid_edge_nodes") // " range from " // to_str(minval(edge_nodes)) // " to " // &
         to_str(maxval(edge_nodes)) // ", not within [0, " // to_str(n - 1) // "]")
    allocate(down(0:n-1), source=-1)
    do k = 1, n_edges
       associate (from => edge_nodes(2*k - 1), to => edge_nodes(2*k))
         call assert_true(from /= to, "edge " // to_str(k - 1) // " joins node " // to_str(from) // " to itself")
         call assert_true(down(from) == -1, "node " // to_str(from) // " is the upstream end of two edges")
         down(from) = to
       end associate
    end do
    do k = 0, n - 1
       node = k
       do steps = 1, n
          if (down(node) < 0) exit
          node = down(node)
       end do
       call assert_true(down(node) < 0, "the path down from node " // to_str(k) // " has a cycle")
    end do
    call test_note(to_str(n) // " nodes, " // to_str(n_edges) // " edges, " // to_str(count(down < 0)) // &
         " outlets")
  end subroutine check_edges

  subroutine check_lon_lat()
    integer :: n
    double precision :: lat_min, lat_max, lon_min, lon_max
    double precision, allocatable :: x(:), y(:)
    n = test_arg_int(2)
    lat_min = test_arg_dble(3)
    lat_max = test_arg_dble(4)
    lon_min = test_arg_dble(5)
    lon_max = test_arg_dble(6)
    allocate(x(n), source=SENTINEL_DBLE)
    allocate(y(n), source=SENTINEL_DBLE)
    call assert_success(m%get_grid_x(grid, x), call_name("get_grid_x"))
    call assert_success(m%get_grid_y(grid, y), call_name("get_grid_y"))
    call assert_equal(size(x), n, "number of x (longitude) values")
    call assert_equal(size(y), n, "number of y (latitude) values")
    call assert_true(all(x >= lon_min .and. x <= lon_max), "x (longitude) outside [" // &
         to_str(lon_min) // ", " // to_str(lon_max) // "]: " // to_str(minval(x)) // " to " // to_str(maxval(x)))
    call assert_true(all(y >= lat_min .and. y <= lat_max), "y (latitude) outside [" // &
         to_str(lat_min) // ", " // to_str(lat_max) // "]: " // to_str(minval(y)) // " to " // to_str(maxval(y)))
  end subroutine check_lon_lat

  ! Only a grid of rank 3 has a z. A structured grid has no edge or face
  ! functions, a rectilinear grid no spacing or origin, an unstructured grid
  ! no shape, spacing or origin. Each buffer has a value per dimension, so
  ! that only the type of grid makes a function fail.
  subroutine check_not_applicable()
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    double precision, allocatable :: dvals(:)
    integer :: ivals(2), count, rank
    call assert_success(m%get_grid_type(grid, gtype), call_name("get_grid_type"))
    call assert_success(m%get_grid_rank(grid, rank), call_name("get_grid_rank"))
    allocate(dvals(rank))
    if (rank < 3) then
       dvals = SENTINEL_DBLE
       call assert_failure(m%get_grid_z(grid, dvals), call_name("get_grid_z"))
       call expect_filled_dble(dvals, "get_grid_z")
    end if
    select case (trim(gtype))
    case ("uniform_rectilinear", "rectilinear")
       if (trim(gtype) == "rectilinear") then
          dvals = SENTINEL_DBLE
          call assert_failure(m%get_grid_spacing(grid, dvals), call_name("get_grid_spacing"))
          call expect_filled_dble(dvals, "get_grid_spacing")
          dvals = SENTINEL_DBLE
          call assert_failure(m%get_grid_origin(grid, dvals), call_name("get_grid_origin"))
          call expect_filled_dble(dvals, "get_grid_origin")
       end if
       count = SENTINEL_INT
       call assert_failure(m%get_grid_edge_count(grid, count), call_name("get_grid_edge_count"))
       call assert_equal(count, -1, call_name("get_grid_edge_count") // ", failed")
       count = SENTINEL_INT
       call assert_failure(m%get_grid_face_count(grid, count), call_name("get_grid_face_count"))
       call assert_equal(count, -1, call_name("get_grid_face_count") // ", failed")
       ivals = SENTINEL_INT
       call assert_failure(m%get_grid_edge_nodes(grid, ivals), call_name("get_grid_edge_nodes"))
       call expect_filled_int(ivals, "get_grid_edge_nodes")
       ivals = SENTINEL_INT
       call assert_failure(m%get_grid_face_edges(grid, ivals), call_name("get_grid_face_edges"))
       call expect_filled_int(ivals, "get_grid_face_edges")
       ivals = SENTINEL_INT
       call assert_failure(m%get_grid_face_nodes(grid, ivals), call_name("get_grid_face_nodes"))
       call expect_filled_int(ivals, "get_grid_face_nodes")
       ivals = SENTINEL_INT
       call assert_failure(m%get_grid_nodes_per_face(grid, ivals), call_name("get_grid_nodes_per_face"))
       call expect_filled_int(ivals, "get_grid_nodes_per_face")
    case ("unstructured")
       ivals = SENTINEL_INT
       call assert_failure(m%get_grid_shape(grid, ivals), call_name("get_grid_shape"))
       call expect_filled_int(ivals, "get_grid_shape")
       dvals = SENTINEL_DBLE
       call assert_failure(m%get_grid_spacing(grid, dvals), call_name("get_grid_spacing"))
       call expect_filled_dble(dvals, "get_grid_spacing")
       dvals = SENTINEL_DBLE
       call assert_failure(m%get_grid_origin(grid, dvals), call_name("get_grid_origin"))
       call expect_filled_dble(dvals, "get_grid_origin")
    case default
       call test_fail(call_name("get_grid_type") // " = " // trim(gtype) // ", which this check does not know")
    end select
  end subroutine check_not_applicable

  ! The land grid's spacing comes from the land model (DX and DY), its node
  ! coordinates from the file LAND_SPATIAL_META_FLNM of hydro.namelist
  ! Without them, the functions that need them fail.
  subroutine check_no_coordinates(dy, dx)
    double precision, intent(in) :: dy, dx
    double precision :: spacing(2), origin(2)
    double precision, allocatable :: x(:), y(:)
    integer :: grid_shape(2)
    spacing = SENTINEL_DBLE
    call assert_success(m%get_grid_spacing(grid, spacing), call_name("get_grid_spacing"))
    call assert_close(spacing(1), dy, 1d-6, call_name("get_grid_spacing") // "(1), y spacing")
    call assert_close(spacing(2), dx, 1d-6, call_name("get_grid_spacing") // "(2), x spacing")
    origin = SENTINEL_DBLE
    call assert_failure(m%get_grid_origin(grid, origin), call_name("get_grid_origin") // &
         ", without coordinates")
    call expect_filled_dble(origin, "get_grid_origin")
    ! buffers of the right size, so that only the missing coordinates fail
    call assert_success(m%get_grid_shape(grid, grid_shape), call_name("get_grid_shape"))
    allocate(x(grid_shape(2)), source=SENTINEL_DBLE)
    allocate(y(grid_shape(1)), source=SENTINEL_DBLE)
    call assert_failure(m%get_grid_x(grid, x), call_name("get_grid_x") // ", without coordinates")
    call expect_filled_dble(x, "get_grid_x")
    call assert_failure(m%get_grid_y(grid, y), call_name("get_grid_y") // ", without coordinates")
    call expect_filled_dble(y, "get_grid_y")
  end subroutine check_no_coordinates

  subroutine expect_filled_dble(values, function_name)
    double precision, intent(in) :: values(:)
    character(len=*), intent(in) :: function_name
    call assert_true(all(values == -1d0), call_name(function_name) // " failed without filling its output with -1")
  end subroutine expect_filled_dble

  subroutine expect_filled_int(values, function_name)
    integer, intent(in) :: values(:)
    character(len=*), intent(in) :: function_name
    call assert_true(all(values == -1), call_name(function_name) // " failed without filling its output with -1")
  end subroutine expect_filled_int

end program bmi_test_grid
