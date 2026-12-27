! The variables and grids of WRF-Hydro's BMI (README.md in this directory
! lists them).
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
  use state_module, only: state_type
  implicit none
  private

  public :: build_registry, find_var, var_values, view_size, grid_exists, var_units
  public :: reordered, storage_index
  public :: warn, str

  ! The land model's own state (snow, and the step counters). It is here, a
  ! TARGET, so that variables can point into it. See the note on
  ! bmi_wrf_hydro_nwm in the parent module for why it is not in the instance.
  type(state_type), target, public :: model

  ! --- grids ---
  ! Each kind of grid has a fixed id, starting at 0, so the variables on a
  ! grid share its id. A run has a grid when it has a variable on it.
  integer, parameter, public :: GRID_LAND = 0     ! the land model's 2-D grid
  integer, parameter, public :: GRID_SOIL = 1     ! the land grid's soil layers
  integer, parameter, public :: GRID_ROUTING = 2  ! the routing grid (terrain routing)
  integer, parameter, public :: GRID_CHANNEL = 3  ! the channel network
  integer, parameter, public :: GRID_LAKES = 4    ! lakes and reservoirs
  integer, parameter, public :: GRID_BUCKETS = 5  ! groundwater buckets
  integer, parameter, public :: MAX_GRID_ID = 5

  ! A grid of this run. Under MPI it is the part of
  ! the grid that this process has.
  type, public :: grid_entry
     ! uniform_rectilinear, rectilinear or unstructured
     character(len=24) :: type = ""
     integer :: rank = 0                 ! 0: the run has no such grid
     integer :: n_nodes = 0
     ! structured grids, slowest-varying first: [ny, nx] for rank 2,
     ! [nz, ny, nx] for rank 3
     integer :: shape(3) = 0
     double precision :: spacing(3) = 0d0  ! uniform_rectilinear grids
     ! The node coordinates, unallocated when they are unknown. A structured
     ! grid has one x per column, one y per row and one z per layer, each
     ! ascending but z (soil layers, from the top down); an unstructured
     ! grid has an x and a y per node.
     double precision, allocatable :: x(:), y(:), z(:)
     ! where x and y come from, for the warning when they are unknown
     character(len=64) :: coordinates_from = ""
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
     character(len=16) :: units     ! as UDUNITS writes them (see var_units)
     character(len=4) :: location   ! node, edge or face
     integer :: role                ! ROLE_IN, ROLE_OUT or ROLE_INOUT
     logical :: listed              ! .false. for a deprecated name: it works, but is not listed
     character(len=80) :: description
  end type var_entry

  integer, parameter, public :: N_VARS = 35
  type(var_entry), parameter, public :: VARIABLES(N_VARS) = [ &
       ! --- the land grid ---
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
       var_entry("infxsrt", GRID_LAND, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "infiltration excess: water the soil did not take during the last step"), &
       var_entry("sfcheadrt", GRID_LAND, TYPE_REAL, "mm", "node", ROLE_INOUT, .true., &
                 "surface water depth, which the land model takes in on its next step"), &
       var_entry("SNEQV", GRID_LAND, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "snow water equivalent"), &
       var_entry("SNOWH", GRID_LAND, TYPE_REAL, "m", "node", ROLE_OUT, .true., &
                 "snow depth"), &
       var_entry("SFCRUNOFF", GRID_LAND, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "surface runoff, accumulated since the run (or its restart file) began"), &
       var_entry("UDRUNOFF", GRID_LAND, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "underground runoff, accumulated since the run (or its restart file) began"), &
       var_entry("ACCPRCP", GRID_LAND, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "precipitation, accumulated since the run (or its restart file) began"), &
       ! --- the land grid: the forcing, only in the forcing mode ---
       var_entry("T2D", GRID_LAND, TYPE_REAL, "K", "node", ROLE_IN, .true., &
                 "forcing: air temperature at 2 m"), &
       var_entry("Q2D", GRID_LAND, TYPE_REAL, "kg kg-1", "node", ROLE_IN, .true., &
                 "forcing: specific humidity at 2 m"), &
       var_entry("U2D", GRID_LAND, TYPE_REAL, "m s-1", "node", ROLE_IN, .true., &
                 "forcing: wind at 10 m, component along the grid's x axis"), &
       var_entry("V2D", GRID_LAND, TYPE_REAL, "m s-1", "node", ROLE_IN, .true., &
                 "forcing: wind at 10 m, component along the grid's y axis"), &
       var_entry("PSFC", GRID_LAND, TYPE_REAL, "Pa", "node", ROLE_IN, .true., &
                 "forcing: surface air pressure"), &
       var_entry("LWDOWN", GRID_LAND, TYPE_REAL, "W m-2", "node", ROLE_IN, .true., &
                 "forcing: downward longwave radiation at the surface"), &
       var_entry("SWDOWN", GRID_LAND, TYPE_REAL, "W m-2", "node", ROLE_IN, .true., &
                 "forcing: downward shortwave radiation at the surface"), &
       var_entry("RAINRATE", GRID_LAND, TYPE_REAL, "mm s-1", "node", ROLE_IN, .true., &
                 "forcing: precipitation rate, liquid and frozen"), &
       ! --- the soil layers ---
       var_entry("SMOIS", GRID_SOIL, TYPE_REAL, "m3 m-3", "node", ROLE_INOUT, .true., &
                 "soil moisture, liquid and frozen, per layer"), &
       var_entry("SH2O", GRID_SOIL, TYPE_REAL, "m3 m-3", "node", ROLE_INOUT, .true., &
                 "liquid soil moisture, per layer"), &
       var_entry("TSLB", GRID_SOIL, TYPE_REAL, "K", "node", ROLE_INOUT, .true., &
                 "soil temperature, per layer"), &
       ! --- the routing grid ---
       var_entry("sfcheadsubrt", GRID_ROUTING, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "surface water depth on the routing grid, as in the RTOUT files"), &
       var_entry("zwattablrt", GRID_ROUTING, TYPE_REAL, "m", "node", ROLE_OUT, .true., &
                 "depth to the saturated soil, as in the RTOUT files"), &
       ! --- the channel network ---
       var_entry("streamflow", GRID_CHANNEL, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .true., &
                 "channel flow, as in the CHRTOUT files"), &
       var_entry("qlink1", GRID_CHANNEL, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .false., &
                 "deprecated: the old name of streamflow"), &
       var_entry("HLINK", GRID_CHANNEL, TYPE_REAL, "m", "node", ROLE_OUT, .true., &
                 "channel water depth (CHRTOUT's head; channel_option 2 or 3)"), &
       var_entry("velocity", GRID_CHANNEL, TYPE_REAL, "m s-1", "node", ROLE_OUT, .true., &
                 "channel flow velocity (Muskingum-Cunge routing, channel_option 2)"), &
       var_entry("QLateral", GRID_CHANNEL, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .true., &
                 "lateral inflow into the channel, as CHRTOUT's q_lateral"), &
       ! --- lakes and reservoirs ---
       var_entry("RESHT", GRID_LAKES, TYPE_DOUBLE, "m", "node", ROLE_OUT, .true., &
                 "water surface elevation, as LAKEOUT's water_sfc_elev"), &
       var_entry("QLAKEI", GRID_LAKES, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .true., &
                 "inflow into the lake, as LAKEOUT's inflow"), &
       var_entry("QLAKEO", GRID_LAKES, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .true., &
                 "outflow from the lake, as LAKEOUT's outflow"), &
       ! --- groundwater buckets ---
       var_entry("z_gwsubbas", GRID_BUCKETS, TYPE_REAL, "mm", "node", ROLE_OUT, .true., &
                 "water level in the bucket, as GWOUT's depth"), &
       var_entry("qout_gwsubbas", GRID_BUCKETS, TYPE_REAL, "m3 s-1", "node", ROLE_OUT, .true., &
                 "outflow from the bucket into the channel, as GWOUT's outflow")]

  ! The forcing that the BMI's host sets in the forcing mode, named as
  ! the fields of the LDASIN files. Their values are FORCING_UNSET until set:
  ! update refuses to run with any left.
  character(len=8), parameter, public :: FORCING_NAMES(8) = [character(len=8) :: &
       "T2D", "Q2D", "U2D", "V2D", "PSFC", "LWDOWN", "SWDOWN", "RAINRATE"]
  real, parameter, public :: FORCING_UNSET = -huge(1.0)

  ! A rank-1 view of a variable's values. The pointer for the variable's type
  ! is associated, or none when the run has no such array. The view lists
  ! the values as the model stores them, the model array's first index
  ! varying fastest. That is the order of get_value, except for the soil
  ! variables: the model stores them (x, z, y), and get_value returns them
  ! with z varying slowest. Their view has xzy_shape [nz, ny, nx], and
  ! storage_index finds each value of get_value in the view.
  type, public :: var_view
     integer, pointer, contiguous :: ip(:) => null()
     real, pointer, contiguous :: rp(:) => null()
     double precision, pointer, contiguous :: dp(:) => null()
     integer :: xzy_shape(3) = 0
  end type var_view

  ! --- this run, set by build_registry ---
  ! which variables the run has
  logical, public, protected :: available(N_VARS) = .false.

  ! the input and output names, to which get_input_var_names and
  ! get_output_var_names return pointers
  character(len=BMI_MAX_VAR_NAME), allocatable, target, public :: input_names(:), output_names(:)

  ! the view of a channel variable on a process that has no channel nodes,
  ! and no array (module_RT.F90 allocates some only for a nonempty network)
  real, target, save :: NO_REALS(0)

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
    use config_base, only: nlst
    use module_NoahMP_hrldas_driver, only: IVGTYP, SMOIS, DZS, DX, DY
    use module_RT_data, only: RT_DOMAIN
    integer :: n
    grids = grid_entry()

    ! The land model's grid. Its columns run west to east and its rows
    ! south to north, as in WRF; y varies slowest. The nodes are the cell
    ! centres. Under MPI the land arrays are indexed by the columns and rows
    ! of the whole grid that this process has.
    if (allocated(IVGTYP)) then
       grids(GRID_LAND)%type = "uniform_rectilinear"
       grids(GRID_LAND)%rank = 2
       grids(GRID_LAND)%shape(1:2) = [size(IVGTYP, 2), size(IVGTYP, 1)]
       grids(GRID_LAND)%n_nodes = size(IVGTYP)
       grids(GRID_LAND)%spacing(1:2) = [dble(DY), dble(DX)]
       grids(GRID_LAND)%coordinates_from = "the file LAND_SPATIAL_META_FLNM of hydro.namelist"
       call land_coordinates(lbound(IVGTYP), ubound(IVGTYP), grids(GRID_LAND))
    end if

    ! The soil layers: the land grid's cells, each a column of layers.
    ! BMI puts z first, so the shape is [nsoil, ny, nx], and a layer's z is
    ! the depth of its middle, in metres, negative downward. The model stores
    ! the soil variables (x, z, y): see var_view.
    if (allocated(SMOIS) .and. allocated(DZS) .and. grids(GRID_LAND)%rank > 0) then
       grids(GRID_SOIL)%type = "rectilinear"
       grids(GRID_SOIL)%rank = 3
       grids(GRID_SOIL)%shape = [size(SMOIS, 2), size(SMOIS, 3), size(SMOIS, 1)]
       grids(GRID_SOIL)%n_nodes = size(SMOIS)
       grids(GRID_SOIL)%z = layer_middles(dble(DZS))
       grids(GRID_SOIL)%coordinates_from = grids(GRID_LAND)%coordinates_from
       if (allocated(grids(GRID_LAND)%x)) then
          grids(GRID_SOIL)%x = grids(GRID_LAND)%x
          grids(GRID_SOIL)%y = grids(GRID_LAND)%y
       end if
    end if

    ! The routing grid: each land cell divided into AGGFACTRT by
    ! AGGFACTRT cells of DXRT metres, as in GEO_FINEGRID_FLNM, laid out as
    ! the land grid. A run has it when it routes water over or under the land
    ! surface (OVRTSWCRT or SUBRTSWCRT). Under MPI a process's part has a
    ! halo: the column or row of its neighbour's cells along each side it
    ! shares with another process (MPP_LAND_PAR_INI in mpp_land.F90).
    if (routing_grid_used()) then
       associate (head => RT_DOMAIN(1)%overland%control%surface_water_head_routing)
         grids(GRID_ROUTING)%type = "uniform_rectilinear"
         grids(GRID_ROUTING)%rank = 2
         grids(GRID_ROUTING)%shape(1:2) = [size(head, 2), size(head, 1)]
         grids(GRID_ROUTING)%n_nodes = size(head)
         grids(GRID_ROUTING)%spacing(1:2) = dble(nlst(1)%dxrt0)
         grids(GRID_ROUTING)%coordinates_from = "the file GEO_FINEGRID_FLNM of hydro.namelist"
         call routing_coordinates(size(head, 1), size(head, 2), grids(GRID_ROUTING))
       end associate
    end if

    ! The channel network: a node per channel cell (gridded routing) or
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

    ! Lakes and reservoirs: unstructured, nodes without edges, at the
    ! longitude and latitude of the lake parameter file (LAKEPARM). The BMI
    ! documentation also names a type "points", but without defining it,
    ! and bmi-tester rejects it, while it accepts an unstructured grid
    ! without edges. Every process has every lake: the model shares their
    ! values after each step (updateLake_* in mpp_land.F90).
    if (lake_count() > 0) then
       n = lake_count()
       grids(GRID_LAKES)%type = "unstructured"
       grids(GRID_LAKES)%rank = 2
       grids(GRID_LAKES)%n_nodes = n
       if (allocated(RT_DOMAIN(1)%LONLAKE) .and. allocated(RT_DOMAIN(1)%LATLAKE)) then
          grids(GRID_LAKES)%x = dble(RT_DOMAIN(1)%LONLAKE(1:n))
          grids(GRID_LAKES)%y = dble(RT_DOMAIN(1)%LATLAKE(1:n))
       end if
    end if

    ! The groundwater buckets: unstructured, nodes without edges,
    ! located by longitude and latitude (bucket_coordinates). Under MPI a
    ! process has the buckets that drain its land cells or reaches; it can
    ! have none.
    if (allocated(RT_DOMAIN(1)%z_gwsubbas)) then
       n = max(0, min(RT_DOMAIN(1)%numbasns, size(RT_DOMAIN(1)%z_gwsubbas)))
       grids(GRID_BUCKETS)%type = "unstructured"
       grids(GRID_BUCKETS)%rank = 2
       grids(GRID_BUCKETS)%n_nodes = n
       call bucket_coordinates(n, grids(GRID_BUCKETS)%x, grids(GRID_BUCKETS)%y)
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
    character(len=:), allocatable :: file
    double precision, allocatable :: x(:), y(:)
    file = trim(nlst(1)%land_spatial_meta_flnm)
    if (file == "") return
    if (.not. global_axes(file, "LAND_SPATIAL_META_FLNM", "land model's grid", global_nx, global_ny, &
         grid%spacing(2), grid%spacing(1), x, y)) return
    grid%x = x(low(1):high(1))
    grid%y = y(low(2):high(2))
  end subroutine land_coordinates

  ! Set the x and y of the routing grid's nodes, in projected metres, from
  ! the file GEO_FINEGRID_FLNM of hydro.namelist, as the RTOUT files get
  ! theirs (module_NWM_io.F90). nx and ny are the size of this process's
  ! part, which starts at column local_startx_rt and row local_starty_rt of
  ! the whole grid (calculate_start_p in mpp_land.F90).
  subroutine routing_coordinates(nx, ny, grid)
    use config_base, only: nlst
    use module_mpp_land, only: global_rt_nx, global_rt_ny, local_startx_rt, local_starty_rt
    integer, intent(in) :: nx, ny
    type(grid_entry), intent(inout) :: grid
    double precision, allocatable :: x(:), y(:)
    if (.not. global_axes(trim(nlst(1)%geo_finegrid_flnm), "GEO_FINEGRID_FLNM", "routing grid", &
         global_rt_nx, global_rt_ny, grid%spacing(2), grid%spacing(1), x, y)) return
    if (local_startx_rt < 1 .or. local_startx_rt + nx - 1 > global_rt_nx .or. &
         local_starty_rt < 1 .or. local_starty_rt + ny - 1 > global_rt_ny) then
       call warn("the BMI has no coordinates for the routing grid: this process's part, " // str(nx) // &
            " by " // str(ny) // " cells from column " // str(local_startx_rt) // " and row " // &
            str(local_starty_rt) // ", is not within the grid's " // str(global_rt_nx) // " by " // &
            str(global_rt_ny))
       return
    end if
    grid%x = x(local_startx_rt:local_startx_rt + nx - 1)
    grid%y = y(local_starty_rt:local_starty_rt + ny - 1)
  end subroutine routing_coordinates

  ! Read the axes x, of nx values, and y, of ny values, of a whole grid from
  ! a netCDF file, and put them in the model's order, both ascending: the
  ! file may store y north first, as the LDASOUT and RTOUT writers assume.
  ! False, with a warning, if the file does not describe a grid of that size
  ! and spacing. option is the namelist option that names the file.
  logical function global_axes(file, option, grid_name, nx, ny, dx, dy, x, y) result(found)
    character(len=*), intent(in) :: file, option, grid_name
    integer, intent(in) :: nx, ny
    double precision, intent(in) :: dx, dy
    double precision, allocatable, intent(out) :: x(:), y(:)
    character(len=:), allocatable :: problem
    problem = read_axes(file, nx, ny, grid_name, x, y)
    if (problem == "") then
       if (x(1) > x(nx)) x = x(nx:1:-1)
       if (y(1) > y(ny)) y = y(ny:1:-1)
       ! a file for another grid of the same size
       if (.not. (evenly_spaced(x, dx) .and. evenly_spaced(y, dy))) &
            problem = "its x and y are not spaced by " // str(dx) // " and " // str(dy) // &
            " m, the " // grid_name // "'s spacing"
    end if
    found = problem == ""
    if (.not. found) call warn("the BMI has no coordinates for the " // grid_name // ". " // option // &
         " is " // file // ", but " // problem)
  end function global_axes

  ! Read the coordinate variables x, of nx values, and y, of ny values, from
  ! a netCDF file. Returns what is wrong, or "".
  function read_axes(file, nx, ny, grid_name, x, y) result(problem)
    use netcdf, only: nf90_open, nf90_close, NF90_NOWRITE, NF90_NOERR
    character(len=*), intent(in) :: file, grid_name
    integer, intent(in) :: nx, ny
    double precision, allocatable, intent(out) :: x(:), y(:)
    character(len=:), allocatable :: problem
    integer :: ncid
    if (nf90_open(file, NF90_NOWRITE, ncid) /= NF90_NOERR) then
       problem = "it cannot be opened"
       return
    end if
    problem = read_axis(ncid, "x", nx, grid_name, x)
    if (problem == "") problem = read_axis(ncid, "y", ny, grid_name, y)
    if (nf90_close(ncid) /= NF90_NOERR .and. problem == "") problem = "it cannot be closed"
  end function read_axes

  function read_axis(ncid, name, n, grid_name, values) result(problem)
    use netcdf, only: nf90_inq_varid, nf90_inquire_variable, nf90_inquire_dimension, &
         nf90_get_var, NF90_NOERR
    integer, intent(in) :: ncid, n
    character(len=*), intent(in) :: name, grid_name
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
            trim(merge("column", "row   ", name == "x")) // " of the " // grid_name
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

  ! The depth of the middle of each soil layer, in metres, negative
  ! downward, from the layers' thicknesses, top layer first
  function layer_middles(thickness) result(z)
    double precision, intent(in) :: thickness(:)
    double precision :: z(size(thickness))
    integer :: k
    do k = 1, size(thickness)
       z(k) = -(sum(thickness(1:k-1)) + thickness(k) / 2)
    end do
  end function layer_middles

  ! Whether the run routes water over or under the land surface on the
  ! routing grid (OVRTSWCRT or SUBRTSWCRT), and so updates the routing
  ! grid's fields on every step (HYDRO_exe in module_HYDRO_drv.F90)
  logical function routing_grid_used()
    use config_base, only: nlst
    use module_RT_data, only: RT_DOMAIN
    routing_grid_used = .false.
    if (nlst(1)%SUBRTSWCRT == 0 .and. nlst(1)%OVRTSWCRT == 0) return
    if (nlst(1)%channel_only /= 0 .or. nlst(1)%channelBucket_only /= 0) return
    if (.not. associated(RT_DOMAIN(1)%overland%control)) return
    routing_grid_used = allocated(RT_DOMAIN(1)%overland%control%surface_water_head_routing)
  end function routing_grid_used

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

  ! The number of lakes and reservoirs, the same on every process, or 0
  ! when the run has none
  integer function lake_count() result(n)
    use module_RT_data, only: RT_DOMAIN
    n = 0
    if (.not. (allocated(RT_DOMAIN(1)%RESHT) .and. allocated(RT_DOMAIN(1)%QLAKEI) .and. &
         allocated(RT_DOMAIN(1)%QLAKEO))) return
    n = max(0, min(RT_DOMAIN(1)%NLAKES, size(RT_DOMAIN(1)%RESHT)))
  end function lake_count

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

  ! The longitude and latitude of each of this process's n groundwater
  ! buckets. With user-defined mapping (UDMP_OPT = 1) the buckets are the
  ! reaches, at the reaches' locations. Otherwise a bucket is a basin of
  ! GWBASMSKFIL, a set of land cells: it is at their centroid, the mean of
  ! their positions on the sphere, taken over all processes, as a basin can
  ! span several. Every process must call this.
  subroutine bucket_coordinates(n, x, y)
    use config_base, only: nlst
    use module_RT_data, only: RT_DOMAIN
    use module_cpl_land, only: HYDRO_COMM_WORLD
    use mpi
    integer, intent(in) :: n
    double precision, allocatable, intent(out) :: x(:), y(:)
    double precision, parameter :: RADIANS = acos(-1d0) / 180d0
    ! per basin: the sums of the cells' unit vectors (x, y, z) and the cells
    double precision, allocatable :: local(:,:), total(:,:)
    double precision :: lat, lon
    integer :: i, j, b, k, ierr
    if (nlst(1)%UDMP_OPT == 1) then
       if (allocated(RT_DOMAIN(1)%CHLON) .and. allocated(RT_DOMAIN(1)%CHLAT)) then
          if (size(RT_DOMAIN(1)%CHLON) >= n .and. size(RT_DOMAIN(1)%CHLAT) >= n) then
             x = dble(RT_DOMAIN(1)%CHLON(1:n))
             y = dble(RT_DOMAIN(1)%CHLAT(1:n))
          end if
       end if
       return
    end if
    ! The model reads these whenever it has gridded buckets, on every
    ! process (module_RT.F90, module_HYDRO_drv.F90)
    if (.not. (allocated(RT_DOMAIN(1)%GWSUBBASMSK) .and. allocated(RT_DOMAIN(1)%lat_lsm) .and. &
         allocated(RT_DOMAIN(1)%lon_lsm))) return
    allocate(local(4, max(1, RT_DOMAIN(1)%gnumbasns)), source=0d0)
    allocate(total, mold=local)
    associate (basin => RT_DOMAIN(1)%GWSUBBASMSK, lat_lsm => RT_DOMAIN(1)%lat_lsm, &
         lon_lsm => RT_DOMAIN(1)%lon_lsm)
      do j = 1, size(basin, 2)
         do i = 1, size(basin, 1)
            b = basin(i, j)
            if (b < 1 .or. b > RT_DOMAIN(1)%gnumbasns) cycle
            lat = dble(lat_lsm(i, j)) * RADIANS
            lon = dble(lon_lsm(i, j)) * RADIANS
            local(:, b) = local(:, b) + [cos(lat) * cos(lon), cos(lat) * sin(lon), sin(lat), 1d0]
         end do
      end do
    end associate
    call MPI_Allreduce(local, total, size(local), MPI_DOUBLE_PRECISION, MPI_SUM, HYDRO_COMM_WORLD, ierr)
    if (ierr /= MPI_SUCCESS) then
       call warn("the BMI has no coordinates for the groundwater buckets: MPI_Allreduce failed")
       return
    end if
    if (n > 0 .and. .not. allocated(RT_DOMAIN(1)%basnsInd)) return
    allocate(x(n), y(n))
    do k = 1, n
       b = int(RT_DOMAIN(1)%basnsInd(k))
       if (b < 1 .or. b > RT_DOMAIN(1)%gnumbasns) then
          deallocate(x, y)
          return
       end if
       if (total(4, b) == 0) then
          deallocate(x, y)
          return
       end if
       x(k) = atan2(total(2, b), total(1, b)) / RADIANS
       y(k) = atan2(total(3, b), hypot(total(1, b), total(2, b))) / RADIANS
    end do
  end subroutine bucket_coordinates

  ! Point a view at the model array of variable i of VARIABLES. The view is
  ! empty when the run has no such array: the configuration decides which
  ! arrays the model allocates (GLACT only with Crocus, the channel arrays
  ! only with channel routing, the forcing only in the forcing mode), and
  ! which it computes (velocity only with Muskingum-Cunge routing).
  function var_values(i) result(view)
    use config_base, only: nlst
    use module_NoahMP_hrldas_driver, only: IVGTYP, ISLTYP, soldrain, moddrain, GLACT, &
         infxsrt, sfcheadrt, SFCRUNOFF, UDRUNOFF, ACCPRCP, SMOIS, SH2O, TSLB, &
         bmi_T2D, bmi_Q2D, bmi_U2D, bmi_V2D, bmi_PSFC, bmi_LWDOWN, bmi_SWDOWN, bmi_RAINRATE
    use module_RT_data, only: RT_DOMAIN
    integer, intent(in) :: i
    type(var_view) :: view
    select case (VARIABLES(i)%name)
    ! --- the land grid ---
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
    case ("infxsrt")
       if (allocated(infxsrt)) view%rp(1:size(infxsrt)) => infxsrt
    case ("sfcheadrt")
       if (allocated(sfcheadrt)) view%rp(1:size(sfcheadrt)) => sfcheadrt
    case ("SNEQV")
       if (allocated(model%SNOW)) view%rp(1:size(model%SNOW)) => model%SNOW
    case ("SNOWH")
       if (allocated(model%SNOWH)) view%rp(1:size(model%SNOWH)) => model%SNOWH
    case ("SFCRUNOFF")
       if (allocated(SFCRUNOFF)) view%rp(1:size(SFCRUNOFF)) => SFCRUNOFF
    case ("UDRUNOFF")
       if (allocated(UDRUNOFF)) view%rp(1:size(UDRUNOFF)) => UDRUNOFF
    case ("ACCPRCP")
       if (allocated(ACCPRCP)) view%rp(1:size(ACCPRCP)) => ACCPRCP
    ! the forcing: the BMI allocates these only in the forcing mode
    case ("T2D")
       if (allocated(bmi_T2D)) view%rp(1:size(bmi_T2D)) => bmi_T2D
    case ("Q2D")
       if (allocated(bmi_Q2D)) view%rp(1:size(bmi_Q2D)) => bmi_Q2D
    case ("U2D")
       if (allocated(bmi_U2D)) view%rp(1:size(bmi_U2D)) => bmi_U2D
    case ("V2D")
       if (allocated(bmi_V2D)) view%rp(1:size(bmi_V2D)) => bmi_V2D
    case ("PSFC")
       if (allocated(bmi_PSFC)) view%rp(1:size(bmi_PSFC)) => bmi_PSFC
    case ("LWDOWN")
       if (allocated(bmi_LWDOWN)) view%rp(1:size(bmi_LWDOWN)) => bmi_LWDOWN
    case ("SWDOWN")
       if (allocated(bmi_SWDOWN)) view%rp(1:size(bmi_SWDOWN)) => bmi_SWDOWN
    case ("RAINRATE")
       if (allocated(bmi_RAINRATE)) view%rp(1:size(bmi_RAINRATE)) => bmi_RAINRATE
    ! --- the soil layers, stored (x, z, y) ---
    case ("SMOIS")
       if (allocated(SMOIS)) then
          view%rp(1:size(SMOIS)) => SMOIS
          view%xzy_shape = [size(SMOIS, 2), size(SMOIS, 3), size(SMOIS, 1)]
       end if
    case ("SH2O")
       if (allocated(SH2O)) then
          view%rp(1:size(SH2O)) => SH2O
          view%xzy_shape = [size(SH2O, 2), size(SH2O, 3), size(SH2O, 1)]
       end if
    case ("TSLB")
       if (allocated(TSLB)) then
          view%rp(1:size(TSLB)) => TSLB
          view%xzy_shape = [size(TSLB, 2), size(TSLB, 3), size(TSLB, 1)]
       end if
    ! --- the routing grid ---
    case ("sfcheadsubrt")
       if (routing_grid_used()) &
            view%rp(1:size(RT_DOMAIN(1)%overland%control%surface_water_head_routing)) => &
            RT_DOMAIN(1)%overland%control%surface_water_head_routing
    case ("zwattablrt")
       if (routing_grid_used() .and. associated(RT_DOMAIN(1)%subsurface%properties)) then
          if (allocated(RT_DOMAIN(1)%subsurface%properties%zwattablrt)) &
               view%rp(1:size(RT_DOMAIN(1)%subsurface%properties%zwattablrt)) => &
               RT_DOMAIN(1)%subsurface%properties%zwattablrt
       end if
    ! --- the channel network ---
    case ("streamflow", "qlink1")
       ! the flow at the end of the last channel step, one value per node of
       ! the channel network: QLINK(:,2) holds nothing more
       if (allocated(RT_DOMAIN(1)%QLINK)) view%rp => RT_DOMAIN(1)%QLINK(1:channel_node_count(), 1)
    case ("HLINK")
       ! computed by Muskingum-Cunge and by diffusive wave routing
       if (any(nlst(1)%channel_option == [2, 3])) view%rp => channel_values(RT_DOMAIN(1)%HLINK)
    case ("velocity")
       ! computed by Muskingum-Cunge routing only
       if (nlst(1)%channel_option == 2) view%rp => channel_values(RT_DOMAIN(1)%velocity)
    case ("QLateral")
       view%rp => channel_values(RT_DOMAIN(1)%QLateral)
    ! --- lakes and reservoirs ---
    case ("RESHT")
       if (lake_count() > 0) view%dp => RT_DOMAIN(1)%RESHT(1:lake_count())
    case ("QLAKEI")
       if (lake_count() > 0) view%rp => RT_DOMAIN(1)%QLAKEI(1:lake_count())
    case ("QLAKEO")
       if (lake_count() > 0) view%rp => RT_DOMAIN(1)%QLAKEO(1:lake_count())
    ! --- groundwater buckets ---
    case ("z_gwsubbas")
       if (allocated(RT_DOMAIN(1)%z_gwsubbas)) view%rp => RT_DOMAIN(1)%z_gwsubbas(1:bucket_count())
    case ("qout_gwsubbas")
       if (allocated(RT_DOMAIN(1)%z_gwsubbas) .and. allocated(RT_DOMAIN(1)%qout_gwsubbas)) then
          if (size(RT_DOMAIN(1)%qout_gwsubbas) >= bucket_count()) &
               view%rp => RT_DOMAIN(1)%qout_gwsubbas(1:bucket_count())
       end if
    end select
  end function var_values

  ! The values of a channel array at the nodes of the channel network:
  ! nothing if the run has no network. A process without channel nodes may
  ! have no array (module_RT.F90 allocates QLateral and velocity only for
  ! a nonempty network): it has no values, rather than no variable.
  function channel_values(a) result(p)
    use module_RT_data, only: RT_DOMAIN
    real, allocatable, target :: a(:)
    real, pointer, contiguous :: p(:)
    integer :: n
    p => null()
    if (.not. allocated(RT_DOMAIN(1)%QLINK)) return
    n = channel_node_count()
    if (allocated(a)) then
       if (size(a) >= n) p => a(1:n)
    else if (n == 0) then
       p => NO_REALS
    end if
  end function channel_values

  ! The number of groundwater buckets of this process
  integer function bucket_count() result(n)
    use module_RT_data, only: RT_DOMAIN
    n = 0
    if (allocated(RT_DOMAIN(1)%z_gwsubbas)) &
         n = max(0, min(RT_DOMAIN(1)%numbasns, size(RT_DOMAIN(1)%z_gwsubbas)))
  end function bucket_count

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

  ! Whether the model stores a variable in another order than get_value
  ! returns it (the soil variables)
  logical function reordered(view)
    type(var_view), intent(in) :: view
    reordered = view%xzy_shape(1) > 0
  end function reordered

  ! The position in a view of value k (1-based) of get_value. A soil
  ! variable's value k is at layer l, row j and column i, counted from 0
  ! with i varying fastest and l slowest, and the model stores it at
  ! (i, l, j): i varying fastest and j slowest.
  elemental integer function storage_index(view, k) result(position)
    type(var_view), intent(in) :: view
    integer, intent(in) :: k
    integer :: i, j, l
    if (view%xzy_shape(1) <= 0) then
       position = k
       return
    end if
    associate (nz => view%xzy_shape(1), ny => view%xzy_shape(2), nx => view%xzy_shape(3))
      i = mod(k - 1, nx)
      j = mod((k - 1) / nx, ny)
      l = (k - 1) / (nx * ny)
      position = 1 + i + nx * (l + nz * j)
    end associate
  end function storage_index

  ! The units of variable i in this run, as UDUNITS writes them. The
  ! groundwater buckets' level is in metres with user-defined mapping
  ! (UDMP_OPT = 1), and in millimetres otherwise (module_RT.F90,
  ! module_GW_baseflow.F90; the GWOUT files are in millimetres for both).
  function var_units(i) result(units)
    use config_base, only: nlst
    integer, intent(in) :: i
    character(len=16) :: units
    units = VARIABLES(i)%units
    if (VARIABLES(i)%name == "z_gwsubbas" .and. nlst(1)%UDMP_OPT == 1) units = "m"
  end function var_units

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
