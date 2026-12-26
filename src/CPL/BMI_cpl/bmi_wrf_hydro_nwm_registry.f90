! The variables and grids of WRF-Hydro's BMI (decisions D2 to D6 in PLAN.md
! at the top of the repository).
!
! Every BMI function that takes a variable name or a grid id looks it up here.
! To expose another model variable:
!   1. give the model array the TARGET attribute,
!   2. add an entry for it to VARIABLES, and
!   3. add a case for it to var_values, pointing at the model array.
! Its grid, type, units, location and sizes, the input and output name lists,
! get_value, set_value, the *_at_indices functions and get_value_ptr then all
! work for it. A variable on a new kind of grid also needs the grid: an id
! below, and a case in describe_grids.
module bmi_wrf_hydro_nwm_registry
  use bmif_2_0, only: BMI_MAX_VAR_NAME
  implicit none
  private

  public :: build_registry, find_var, var_values, view_size, grid_exists
  public :: warn, str

  ! --- grids ---
  ! Each kind of grid has a fixed id, starting at 0, so the variables on a
  ! grid share its id. A run has a grid when it has a variable on it. Ids 1,
  ! 2, 4 and 5 are kept for the land model's soil layers, the routing grid,
  ! lakes and reservoirs, and the groundwater buckets.
  integer, parameter, public :: GRID_LAND = 0     ! the land model's 2-D grid
  integer, parameter, public :: GRID_CHANNEL = 3  ! the channel network
  integer, parameter, public :: MAX_GRID_ID = 5

  ! A grid of this run (decisions D2 to D4). Under MPI it is the part of the
  ! grid that this process has.
  type, public :: grid_entry
     character(len=24) :: type = ""      ! uniform_rectilinear or unstructured
     integer :: rank = 0                 ! 0: the run has no such grid
     integer :: n_nodes = 0
     ! structured grids, slowest-varying first: [south_north, west_east]
     integer :: shape(2) = 0
     double precision :: spacing(2) = 0d0
     ! The node coordinates, unallocated when they are unknown. A structured
     ! grid has one x per column and one y per row, both ascending; an
     ! unstructured grid has an x and a y per node.
     double precision, allocatable :: x(:), y(:)
     ! unstructured grids: two 0-based node ids per edge, the upstream node first
     integer, allocatable :: edge_nodes(:)
  end type grid_entry

  ! the grids of this run, set by build_registry
  type(grid_entry), public, protected :: grids(0:MAX_GRID_ID)

  ! --- variables ---
  integer, parameter, public :: TYPE_INTEGER = 1, TYPE_REAL = 2, TYPE_DOUBLE = 3
  character(len=16), parameter, public :: TYPE_NAMES(3) = &
       [character(len=16) :: "integer", "real", "double precision"]

  ! An input is read by the next update, so set_value changes what the model
  ! does. An output is computed by update, so a value set before it would be
  ! overwritten unused: set_value refuses outputs. get_value reads both.
  integer, parameter, public :: ROLE_IN = 1, ROLE_OUT = 2, ROLE_INOUT = 3
  character(len=6), parameter, public :: ROLE_NAMES(3) = &
       [character(len=6) :: "input", "output", "both"]

  type, public :: var_entry
     character(len=16) :: name
     integer :: grid
     integer :: type                ! TYPE_INTEGER, TYPE_REAL or TYPE_DOUBLE
     character(len=16) :: units     ! as UDUNITS writes them
     character(len=4) :: location   ! node, edge or face
     integer :: role                ! ROLE_IN, ROLE_OUT or ROLE_INOUT
     logical :: listed              ! .false. for a deprecated name: it works, but is not listed
     character(len=80) :: description
  end type var_entry

  integer, parameter, public :: N_VARS = 7
  type(var_entry), parameter, public :: VARIABLES(N_VARS) = [ &
       var_entry("IVGTYP", GRID_LAND, TYPE_INTEGER, "none", "node", ROLE_IN, .true., &
                 "land cover category (looked up on every land model step)"), &
       var_entry("ISLTYP", GRID_LAND, TYPE_INTEGER, "none", "node", ROLE_IN, .true., &
                 "soil category (looked up on every land model step)"), &
       var_entry("soldrain", GRID_LAND, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "drainage out of the bottom of the soil column during the last step"), &
       var_entry("moddrain", GRID_LAND, TYPE_REAL, "m h-1", "node", ROLE_IN, .true., &
                 "water flux from a groundwater model into the bottom soil layer"), &
       var_entry("GLACT", GRID_LAND, TYPE_REAL, "m", "node", ROLE_OUT, .true., &
                 "glacier thickness, read at initialization (only with Crocus)"), &
       var_entry("streamflow", GRID_CHANNEL, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .true., &
                 "channel flow, as in the CHRTOUT files"), &
       var_entry("qlink1", GRID_CHANNEL, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .false., &
                 "deprecated: the old name of streamflow")]

  ! A rank-1 view of a variable's values, in the order get_value returns them:
  ! the model array's first index varies fastest. The pointer for the
  ! variable's type is associated, or none when the run has no such array.
  type, public :: var_view
     integer, pointer, contiguous :: ip(:) => null()
     real, pointer, contiguous :: rp(:) => null()
     double precision, pointer, contiguous :: dp(:) => null()
  end type var_view

  ! --- this run, set by build_registry ---
  ! which variables the run has
  logical, public, protected :: available(N_VARS) = .false.

  ! the input and output names, to which get_input_var_names and
  ! get_output_var_names return pointers
  character(len=BMI_MAX_VAR_NAME), allocatable, target, public :: input_names(:), output_names(:)

  interface str
     module procedure int_str, dble_str
  end interface str

contains

  ! Decide which variables and grids this run has, and list its inputs and
  ! outputs. initialize calls this once the model has allocated its arrays.
  subroutine build_registry()
    integer :: i, n, g
    call describe_grids()
    available = .false.
    do i = 1, N_VARS
       n = view_size(var_values(i))
       g = VARIABLES(i)%grid
       if (n < 0 .or. grids(g)%rank == 0) cycle     ! the run has no such array
       if (n /= grids(g)%n_nodes) then
          ! a mistake in this file: the array does not cover its grid
          call warn("BMI variable " // trim(VARIABLES(i)%name) // " has " // str(n) // &
               " values, but its grid " // str(g) // " has " // str(grids(g)%n_nodes) // " nodes; leaving it out")
          cycle
       end if
       available(i) = .true.
    end do
    ! a grid without variables is not part of the run
    do g = 0, MAX_GRID_ID
       if (.not. any(available .and. VARIABLES%grid == g)) grids(g) = grid_entry()
    end do
    input_names = pack(VARIABLES%name, available .and. VARIABLES%listed .and. VARIABLES%role /= ROLE_OUT)
    output_names = pack(VARIABLES%name, available .and. VARIABLES%listed .and. VARIABLES%role /= ROLE_IN)
  end subroutine build_registry

  ! The grids, from the model arrays that define them.
  subroutine describe_grids()
    use module_NoahMP_hrldas_driver, only: IVGTYP, DX, DY
    use module_RT_data, only: RT_DOMAIN
    integer :: n
    grids = grid_entry()

    ! The land model's grid (D3). Its columns run west to east and its rows
    ! south to north, as in WRF; y varies slowest. The nodes are the cell
    ! centres. Under MPI the land arrays are indexed by the columns and rows
    ! of the whole grid that this process has.
    if (allocated(IVGTYP)) then
       grids(GRID_LAND)%type = "uniform_rectilinear"
       grids(GRID_LAND)%rank = 2
       grids(GRID_LAND)%shape = [size(IVGTYP, 2), size(IVGTYP, 1)]
       grids(GRID_LAND)%n_nodes = size(IVGTYP)
       grids(GRID_LAND)%spacing = [dble(DY), dble(DX)]
       call land_coordinates(lbound(IVGTYP), ubound(IVGTYP), grids(GRID_LAND))
    end if

    ! The channel network (D4): a node per channel cell (gridded routing) or
    ! per reach (reach routing), located by longitude and latitude, and an
    ! edge from each node to the node downstream.
    if (allocated(RT_DOMAIN(1)%QLINK)) then
       n = channel_node_count()
       grids(GRID_CHANNEL)%type = "unstructured"
       grids(GRID_CHANNEL)%rank = 2
       grids(GRID_CHANNEL)%n_nodes = n
       if (allocated(RT_DOMAIN(1)%CHLON) .and. allocated(RT_DOMAIN(1)%CHLAT)) then
          grids(GRID_CHANNEL)%x = dble(RT_DOMAIN(1)%CHLON(1:n))
          grids(GRID_CHANNEL)%y = dble(RT_DOMAIN(1)%CHLAT(1:n))
       end if
       grids(GRID_CHANNEL)%edge_nodes = channel_edges(n)
    end if
  end subroutine describe_grids

  ! Set the x and y of the land grid's nodes, in projected metres, from the
  ! file LAND_SPATIAL_META_FLNM of hydro.namelist, which gives the LDASOUT
  ! files theirs (module_NWM_io.F90). low and high are the bounds of the land
  ! arrays: the columns and rows of the whole grid that this process has. The
  ! coordinates stay unknown when no file is set and, with a warning, when the
  ! file does not describe the grid.
  subroutine land_coordinates(low, high, grid)
    use config_base, only: nlst
    use module_mpp_land, only: global_nx, global_ny
    integer, intent(in) :: low(2), high(2)
    type(grid_entry), intent(inout) :: grid
    character(len=:), allocatable :: file, problem
    double precision, allocatable :: x(:), y(:)
    file = trim(nlst(1)%land_spatial_meta_flnm)
    if (file == "") return
    problem = read_axes(file, global_nx, global_ny, x, y)
    if (problem == "") then
       ! Put both axes in the model's order. The file may store y north first,
       ! as the LDASOUT writer assumes.
       if (x(1) > x(global_nx)) x = x(global_nx:1:-1)
       if (y(1) > y(global_ny)) y = y(global_ny:1:-1)
       ! a file for another grid of the same size
       if (.not. (evenly_spaced(x, grid%spacing(2)) .and. evenly_spaced(y, grid%spacing(1)))) &
            problem = "its x and y are not spaced by DX = " // str(grid%spacing(2)) // &
            " and DY = " // str(grid%spacing(1)) // ", the land model's grid spacing"
    end if
    if (problem /= "") then
       call warn("the BMI has no coordinates for the land grid. LAND_SPATIAL_META_FLNM is " // &
            file // ", but " // problem)
       return
    end if
    grid%x = x(low(1):high(1))
    grid%y = y(low(2):high(2))
  end subroutine land_coordinates

  ! Read the coordinate variables x, of nx values, and y, of ny values, from
  ! a netCDF file. Returns what is wrong, or "".
  function read_axes(file, nx, ny, x, y) result(problem)
    use netcdf, only: nf90_open, nf90_close, NF90_NOWRITE, NF90_NOERR
    character(len=*), intent(in) :: file
    integer, intent(in) :: nx, ny
    double precision, allocatable, intent(out) :: x(:), y(:)
    character(len=:), allocatable :: problem
    integer :: ncid
    if (nf90_open(file, NF90_NOWRITE, ncid) /= NF90_NOERR) then
       problem = "it cannot be opened"
       return
    end if
    problem = read_axis(ncid, "x", nx, x)
    if (problem == "") problem = read_axis(ncid, "y", ny, y)
    if (nf90_close(ncid) /= NF90_NOERR .and. problem == "") problem = "it cannot be closed"
  end function read_axes

  function read_axis(ncid, name, n, values) result(problem)
    use netcdf, only: nf90_inq_varid, nf90_inquire_variable, nf90_inquire_dimension, &
         nf90_get_var, NF90_NOERR
    integer, intent(in) :: ncid, n
    character(len=*), intent(in) :: name
    double precision, allocatable, intent(out) :: values(:)
    character(len=:), allocatable :: problem
    integer :: varid, ndims, dimids(1), length
    problem = ""
    ndims = -1
    length = -1
    if (nf90_inq_varid(ncid, name, varid) /= NF90_NOERR) then
       problem = "it has no variable " // name
       return
    end if
    if (nf90_inquire_variable(ncid, varid, ndims=ndims) /= NF90_NOERR) ndims = -1
    if (ndims == 1) then
       if (nf90_inquire_variable(ncid, varid, dimids=dimids) == NF90_NOERR) then
          if (nf90_inquire_dimension(ncid, dimids(1), len=length) /= NF90_NOERR) length = -1
       end if
    end if
    if (ndims /= 1 .or. length /= n) then
       problem = "its " // name // " is not a list of " // str(n) // " values, one per " // &
            trim(merge("column", "row   ", name == "x")) // " of the land model's grid"
       return
    end if
    allocate(values(n))
    if (nf90_get_var(ncid, varid, values) /= NF90_NOERR) problem = "its " // name // " cannot be read"
  end function read_axis

  ! Whether values ascend in steps of step, to within 0.1 % of it
  logical function evenly_spaced(values, step)
    double precision, intent(in) :: values(:), step
    integer :: n
    n = size(values)
    evenly_spaced = all(abs(values(2:n) - values(1:n-1) - step) <= 1d-3 * step)
  end function evenly_spaced

  ! The number of nodes of the channel network, of this process under MPI:
  ! channel cells with gridded routing (channel_option 3), reaches with reach
  ! routing. QLINK and the other channel arrays can have more rows than that:
  ! with reach routing they are also sized for the routing grid's channel
  ! cells (nsizes in module_RT.F90).
  integer function channel_node_count() result(n)
    use config_base, only: nlst
    use module_RT_data, only: RT_DOMAIN
    n = 0
    if (.not. allocated(RT_DOMAIN(1)%QLINK)) return
    if (nlst(1)%channel_option == 3) then
       n = RT_DOMAIN(1)%NLINKS
    else
       n = RT_DOMAIN(1)%NLINKSL
    end if
    n = max(0, min(n, size(RT_DOMAIN(1)%QLINK, 1)))
  end function channel_node_count

  ! The edges of the channel network: one from each node to the node its
  ! water flows into, as two 0-based node ids. A node without a downstream
  ! node has none: an outlet, a channel cell that flows into a lake, or, under
  ! MPI, a node whose downstream node another process has.
  function channel_edges(n) result(edge_nodes)
    use config_base, only: nlst
    use module_RT_data, only: RT_DOMAIN
    use hashtable, only: hash_t
    use iso_fortran_env, only: int64
    integer, intent(in) :: n
    integer, allocatable :: edge_nodes(:)
    integer, allocatable :: down(:)
    integer :: k, e
    integer(int64) :: node
    logical :: found
    type(hash_t) :: node_of_link
    allocate(down(n), source=0)    ! the downstream node of each node, or 0
    if (nlst(1)%channel_option == 3) then
       ! gridded routing: TO_NODE holds the index of the downstream channel
       ! cell, or 0 (READ_CHROUTING1 in module_HYDRO_io.F90)
       do k = 1, n
          node = RT_DOMAIN(1)%TO_NODE(k)
          if (node >= 1 .and. node <= n .and. node /= k) down(k) = int(node)
       end do
    else
       ! reach routing: TO_NODE holds the LINKID of the downstream reach
       ! (read_routelink in module_HYDRO_io.F90)
       call node_of_link%set_all_idx(RT_DOMAIN(1)%LINKID(1:n))
       do k = 1, n
          call node_of_link%get(RT_DOMAIN(1)%TO_NODE(k), node, found)
          if (found .and. node /= k) down(k) = int(node)
       end do
       call node_of_link%clear()
    end if
    allocate(edge_nodes(2 * count(down > 0)))
    e = 0
    do k = 1, n
       if (down(k) == 0) cycle
       edge_nodes(e + 1:e + 2) = [k - 1, down(k) - 1]
       e = e + 2
    end do
  end function channel_edges

  ! Point a view at the model array of variable i of VARIABLES. The view is
  ! empty when the run has no such array: the configuration decides which
  ! arrays the model allocates (GLACT only with Crocus, the channel arrays
  ! only with channel routing).
  function var_values(i) result(view)
    use module_NoahMP_hrldas_driver, only: IVGTYP, ISLTYP, soldrain, moddrain, GLACT
    use module_RT_data, only: RT_DOMAIN
    integer, intent(in) :: i
    type(var_view) :: view
    select case (VARIABLES(i)%name)
    case ("IVGTYP")
       if (allocated(IVGTYP)) view%ip(1:size(IVGTYP)) => IVGTYP
    case ("ISLTYP")
       if (allocated(ISLTYP)) view%ip(1:size(ISLTYP)) => ISLTYP
    case ("soldrain")
       if (allocated(soldrain)) view%rp(1:size(soldrain)) => soldrain
    case ("moddrain")
       if (allocated(moddrain)) view%rp(1:size(moddrain)) => moddrain
    case ("GLACT")
       if (allocated(GLACT)) view%rp(1:size(GLACT)) => GLACT
    case ("streamflow", "qlink1")
       ! the flow at the end of the last channel step, one value per node of
       ! the channel network: QLINK(:,2) holds nothing more (F5 in PLAN.md)
       if (allocated(RT_DOMAIN(1)%QLINK)) view%rp => RT_DOMAIN(1)%QLINK(1:channel_node_count(), 1)
    end select
  end function var_values

  ! The number of values in a view, or -1 for an empty view
  integer function view_size(view)
    type(var_view), intent(in) :: view
    if (associated(view%ip)) then
       view_size = size(view%ip)
    else if (associated(view%rp)) then
       view_size = size(view%rp)
    else if (associated(view%dp)) then
       view_size = size(view%dp)
    else
       view_size = -1
    end if
  end function view_size

  ! The index in VARIABLES of a variable of this run, or 0. A deprecated name
  ! works, with a warning the first time it is used.
  integer function find_var(name) result(found)
    character(len=*), intent(in) :: name
    logical, save :: warned(N_VARS) = .false.
    integer :: i
    found = 0
    do i = 1, N_VARS
       if (available(i) .and. VARIABLES(i)%name == name) then
          found = i
          exit
       end if
    end do
    if (found == 0) return
    if (.not. VARIABLES(found)%listed .and. .not. warned(found)) then
       call warn("BMI variable " // trim(name) // " is " // trim(VARIABLES(found)%description))
       warned(found) = .true.
    end if
  end function find_var

  ! Whether this run has the grid
  logical function grid_exists(grid)
    integer, intent(in) :: grid
    grid_exists = .false.
    if (grid >= 0 .and. grid <= MAX_GRID_ID) grid_exists = grids(grid)%rank > 0
  end function grid_exists

  ! Print a BMI warning on one line. (print * may split a long line, and pads
  ! numbers with blanks.)
  subroutine warn(message)
    character(len=*), intent(in) :: message
    print '(a)', "WARNING: " // message
  end subroutine warn

  ! A number as text, without blanks
  function int_str(value) result(text)
    integer, intent(in) :: value
    character(len=:), allocatable :: text
    character(len=16) :: buf
    write(buf, '(i0)') value
    text = trim(buf)
  end function int_str

  ! ... and without trailing zeros: 1000.0, 3.5 or 0.1E+31
  function dble_str(value) result(text)
    double precision, intent(in) :: value
    character(len=:), allocatable :: text
    character(len=40) :: buf
    integer :: e, last
    write(buf, '(g0)') value
    text = trim(adjustl(buf))
    if (text(1:1) == ".") text = "0" // text            ! ifx writes 0.5 as .5000...
    if (index(text, "-.") == 1) text = "-0" // text(2:)
    e = scan(text, "Ee")              ! where an exponent starts
    if (e == 0) e = len(text) + 1
    if (index(text(1:e-1), ".") == 0) return    ! NaN or Infinity
    last = verify(text(1:e-1), "0", back=.true.)
    if (text(last:last) == ".") last = last + 1  ! keep one digit after the point
    text = text(1:last) // text(e:)
  end function dble_str

end module bmi_wrf_hydro_nwm_registry
