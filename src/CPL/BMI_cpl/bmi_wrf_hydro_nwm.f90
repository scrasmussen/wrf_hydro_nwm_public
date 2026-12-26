submodule (bmi_wrf_hydro_nwm_mod) bmi_wrf_hydro_nwm_smod
  ! The variables and grids, with their metadata, are in the registry
  ! (bmi_wrf_hydro_nwm_registry.f90). The functions here look them up there.
  use bmi_wrf_hydro_nwm_registry
  use, intrinsic :: iso_c_binding, only: c_char, c_int, c_size_t, c_ptr, c_null_char, &
       c_associated
  implicit none

  ! The land model's own state (snow, and the step counters). See the note on
  ! bmi_wrf_hydro_nwm in the parent module for why it is not in the instance.
  type(wrf_hydro_model) :: model

  ! Where the model is in its life. Calls that need the model's state fail
  ! before initialize and after finalize, and initialize works only once:
  ! WRF-Hydro cannot be initialized a second time in the same process.
  integer, parameter :: MODEL_NEW = 0, MODEL_INITIALIZED = 1, MODEL_FINALIZED = 2
  integer :: model_state = MODEL_NEW

  ! The types of grid that some grid functions are for
  character(len=24), parameter :: STRUCTURED_TYPES(3) = [character(len=24) :: &
       "uniform_rectilinear", "rectilinear", "structured_quadrilateral"]
  character(len=24), parameter :: UNIFORM_TYPES(1) = [character(len=24) :: "uniform_rectilinear"]
  character(len=24), parameter :: UNSTRUCTURED_TYPES(1) = [character(len=24) :: "unstructured"]

  ! The BMI's own settings, from a namelist group &wrf_hydro_bmi in the file
  ! that config_file names (see enter_run_directory)
  type :: bmi_settings
     ! write the model's messages to the files diag_hydro.<rank>, as
     ! standalone runs do, instead of to the host's standard output
     logical :: diag_files = .false.
  end type bmi_settings

  ! The value of open_unit_status (module_HRLDAS_HYDRO) with which
  ! open_print_mpp takes unit 6 as already open, and leaves it alone
  integer, parameter :: UNIT_6_ALREADY_OPEN = 999

  ! The longest path of a run directory that initialize can return to
  integer, parameter :: MAX_PATH = 4096

  ! POSIX chdir and getcwd, to go to the run directory
  interface
     function c_chdir(path) result(status) bind(c, name="chdir")
       import :: c_char, c_int
       character(kind=c_char), intent(in) :: path(*)
       integer(c_int) :: status
     end function c_chdir
     function c_getcwd(buffer, size) result(path) bind(c, name="getcwd")
       import :: c_char, c_size_t, c_ptr
       character(kind=c_char), intent(out) :: buffer(*)
       integer(c_size_t), value :: size
       type(c_ptr) :: path
     end function c_getcwd
  end interface

contains

  ! ------------------------------------------------------------------
  ! Model control
  ! ------------------------------------------------------------------

  ! Get the name of the model.
  module procedure wrf_hydro_component_name
    use module_version, only : get_model_version
    ! TODO: this save seemed to be needed, check if this is true
    character(len=BMI_MAX_COMPONENT_NAME), target, save :: model_name
    model_name = get_model_version()
    name => model_name
    bmi_status = BMI_SUCCESS
  end procedure ! wrf_hydro_component_name

  ! Perform startup tasks for the model. config_file names the run directory,
  ! and can give the BMI's own settings: see enter_run_directory.
  module procedure wrf_hydro_initialize
    use orchestrator_base, only : orchestrator
    use module_noahmp_hrldas_driver, only : land_driver_ini
    use module_hrldas_HYDRO, only : open_unit_status
    use config_base, only : noah_lsm
    integer :: end_time
    type(bmi_settings) :: settings
    if (model_state /= MODEL_NEW) then
       call warn("WRF-Hydro can be initialized only once in a process")
       bmi_status = BMI_FAILURE
       return
    end if
    bmi_status = enter_run_directory(config_file, settings)
    if (bmi_status /= BMI_SUCCESS) return
    ! The model writes its messages to unit 6, and standalone runs connect
    ! unit 6 to the file diag_hydro.<rank> (open_print_mpp). Under the BMI
    ! unit 6 is the host's standard output: leave it there (F25), unless the
    ! settings ask for the files.
    if (.not. settings%diag_files) open_unit_status = UNIT_6_ALREADY_OPEN
    call orchestrator%init()
    call land_driver_ini(end_time, model)

    ! the clock: NTIME land model steps of NOAH_TIMESTEP seconds
    model%itimestep = 0
    model%ntime = end_time
    model%timestep = noah_lsm%noah_timestep
    model_state = MODEL_INITIALIZED

    ! the variables and grids this configuration has
    call build_registry()
    bmi_status = BMI_SUCCESS
  end procedure ! wrf_hydro_initialize

  ! Advance the model one time step.
  module procedure wrf_hydro_update
    use module_noahmp_hrldas_driver, only: land_driver_exe
    bmi_status = check_initialized("wrf_hydro_update")
    if (bmi_status /= BMI_SUCCESS) return
    ! the run stops at its end time: there is no forcing for further steps
    if (model%itimestep >= model%ntime) then
       call warn("wrf_hydro_update: the model is already at its end time")
       bmi_status = BMI_FAILURE
       return
    end if
    ! itimestep counts completed steps, land_driver_exe takes the 1-based
    ! index of the step being run (ITIME = 1..NTIME in main_hrldas_driver)
    call land_driver_exe(model%itimestep + 1, model)
    model%itimestep = model%itimestep + 1
  end procedure ! wrf_hydro_update

  ! Advance the model until the given time.
  module procedure wrf_hydro_update_until
    double precision :: current_time, time_step, end_time
    integer :: n_steps, i
    bmi_status = this%get_current_time(current_time)
    if (bmi_status == BMI_SUCCESS) bmi_status = this%get_time_step(time_step)
    if (bmi_status == BMI_SUCCESS) bmi_status = this%get_end_time(end_time)
    if (bmi_status /= BMI_SUCCESS) return
    ! The model moves in whole steps and stops at its end time. Refuse any
    ! other target, before moving. (Written so that a NaN is refused too.)
    if (.not. (time >= current_time .and. time <= end_time)) then
       call warn("wrf_hydro_update_until: time " // str(time) // " is not between the current time " // &
            str(current_time) // " and the end time " // str(end_time))
       bmi_status = BMI_FAILURE
       return
    end if
    n_steps = nint((time - current_time) / time_step)
    if (abs(current_time + n_steps * time_step - time) > 1d-9 * max(1d0, abs(time))) then
       call warn("wrf_hydro_update_until: time " // str(time) // " is not a whole number of steps of " // &
            str(time_step) // " from the current time " // str(current_time))
       bmi_status = BMI_FAILURE
       return
    end if
    do i = 1, n_steps
       bmi_status = this%update()
       if (bmi_status /= BMI_SUCCESS) return
    end do
  end procedure ! wrf_hydro_update_until

  ! Perform teardown tasks for the model.
  module procedure wrf_hydro_finalize
    use module_hydro_drv, only : hydro_finish
    use module_cpl_land, only : HYDRO_COMM_WORLD
    use mpi
    logical :: mpi_done
    integer :: ierr
    bmi_status = check_initialized("wrf_hydro_finalize")
    if (bmi_status /= BMI_SUCCESS) return
    ! returns here, and finalizes MPI only if WRF-Hydro initialized it
    call hydro_finish(stop_program=.false.)
    ! WRF-Hydro's communicator is its own copy (parallel_initialize, or
    ! MPP_LAND_INIT): release it if MPI goes on for the host
    call MPI_Finalized(mpi_done, ierr)
    if (.not. mpi_done .and. HYDRO_COMM_WORLD /= MPI_COMM_NULL) call MPI_Comm_free(HYDRO_COMM_WORLD, ierr)
    model_state = MODEL_FINALIZED
  end procedure ! wrf_hydro_finalize

  ! ------------------------------------------------------------------
  ! Time
  ! ------------------------------------------------------------------

  ! Start time of the model.
  module procedure wrf_hydro_start_time
    bmi_status = check_initialized("wrf_hydro_start_time")
    if (bmi_status /= BMI_SUCCESS) return
    time = 0.0
  end procedure ! wrf_hydro_start_time

  ! End time of the model: NTIME steps after the start.
  module procedure wrf_hydro_end_time
    bmi_status = check_initialized("wrf_hydro_end_time")
    if (bmi_status /= BMI_SUCCESS) return
    time = dble(model%ntime) * dble(model%timestep)
  end procedure ! wrf_hydro_end_time

  ! Time step of the model: the land model's, NOAH_TIMESTEP of
  ! namelist.hrldas.
  module procedure wrf_hydro_time_step
    bmi_status = check_initialized("wrf_hydro_time_step")
    if (bmi_status /= BMI_SUCCESS) return
    time_step = dble(model%timestep)
  end procedure ! wrf_hydro_time_step

  ! Time units of the model: seconds since the start of the run (D1).
  module procedure wrf_hydro_time_units
    units = "s"
    bmi_status = BMI_SUCCESS
  end procedure ! wrf_hydro_time_units

  ! Current time of the model: the steps taken so far.
  module procedure wrf_hydro_current_time
    bmi_status = check_initialized("wrf_hydro_current_time")
    if (bmi_status /= BMI_SUCCESS) return
    time = dble(model%itimestep) * dble(model%timestep)
  end procedure ! wrf_hydro_current_time

  ! ------------------------------------------------------------------
  ! Variable lists and metadata, from the registry
  ! ------------------------------------------------------------------

  ! Count a model's input variables.
  module procedure wrf_hydro_input_item_count
    count = -1
    bmi_status = check_initialized("get_input_item_count")
    if (bmi_status == BMI_SUCCESS) count = size(input_names)
  end procedure ! wrf_hydro_input_item_count

  ! Count a model's output variables.
  module procedure wrf_hydro_output_item_count
    count = -1
    bmi_status = check_initialized("get_output_item_count")
    if (bmi_status == BMI_SUCCESS) count = size(output_names)
  end procedure ! wrf_hydro_output_item_count

  ! List a model's input variables.
  module procedure wrf_hydro_input_var_names
    names => null()
    bmi_status = check_initialized("get_input_var_names")
    if (bmi_status == BMI_SUCCESS) names => input_names
  end procedure ! wrf_hydro_input_var_names

  ! List a model's output variables.
  module procedure wrf_hydro_output_var_names
    names => null()
    bmi_status = check_initialized("get_output_var_names")
    if (bmi_status == BMI_SUCCESS) names => output_names
  end procedure ! wrf_hydro_output_var_names

  ! Get the grid identifier for the given variable.
  module procedure wrf_hydro_var_grid
    integer :: i
    grid = -1
    bmi_status = lookup(name, "get_var_grid", i)
    if (bmi_status == BMI_SUCCESS) grid = VARIABLES(i)%grid
  end procedure ! wrf_hydro_var_grid

  ! Get the data type of the given variable as a string.
  module procedure wrf_hydro_var_type
    integer :: i
    bmi_status = lookup(name, "get_var_type", i)
    if (bmi_status == BMI_SUCCESS) type = TYPE_NAMES(VARIABLES(i)%type)
  end procedure ! wrf_hydro_var_type

  ! Get the units of the given variable, as UDUNITS writes them.
  module procedure wrf_hydro_var_units
    integer :: i
    bmi_status = lookup(name, "get_var_units", i)
    if (bmi_status == BMI_SUCCESS) units = VARIABLES(i)%units
  end procedure ! wrf_hydro_var_units

  ! Describe where a variable is located: node, edge, or face.
  module procedure wrf_hydro_var_location
    integer :: i
    bmi_status = lookup(name, "get_var_location", i)
    if (bmi_status == BMI_SUCCESS) location = VARIABLES(i)%location
  end procedure ! wrf_hydro_var_location

  ! Get memory use per array element, in bytes.
  module procedure wrf_hydro_var_itemsize
    integer :: i
    size = -1
    bmi_status = lookup(name, "get_var_itemsize", i)
    if (bmi_status == BMI_SUCCESS) size = item_size(VARIABLES(i)%type)
  end procedure ! wrf_hydro_var_itemsize

  ! Get size of the given variable, in bytes.
  module procedure wrf_hydro_var_nbytes
    integer :: i
    nbytes = -1
    bmi_status = lookup(name, "get_var_nbytes", i)
    if (bmi_status == BMI_SUCCESS) &
         nbytes = item_size(VARIABLES(i)%type) * grids(VARIABLES(i)%grid)%n_nodes
  end procedure ! wrf_hydro_var_nbytes

  ! ------------------------------------------------------------------
  ! Getting and setting values, through a view of the model array
  ! ------------------------------------------------------------------

  ! Get a copy of values (flattened!) of the given integer variable.
  module procedure wrf_hydro_get_int
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_INTEGER, "get_value", .false., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_size(name, size(dest), size(view%ip))
    if (bmi_status == BMI_SUCCESS) dest = view%ip
  end procedure ! wrf_hydro_get_int

  ! Get a copy of values (flattened!) of the given real variable.
  module procedure wrf_hydro_get_float
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_REAL, "get_value", .false., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_size(name, size(dest), size(view%rp))
    if (bmi_status == BMI_SUCCESS) dest = view%rp
  end procedure ! wrf_hydro_get_float

  ! Get a copy of values (flattened!) of the given double variable.
  module procedure wrf_hydro_get_double
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_DOUBLE, "get_value", .false., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_size(name, size(dest), size(view%dp))
    if (bmi_status == BMI_SUCCESS) dest = view%dp
  end procedure ! wrf_hydro_get_double

  ! Set new values for an integer model variable.
  module procedure wrf_hydro_set_int
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_INTEGER, "set_value", .true., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_size(name, size(src), size(view%ip))
    if (bmi_status == BMI_SUCCESS) view%ip = src
  end procedure ! wrf_hydro_set_int

  ! Set new values for a real model variable.
  module procedure wrf_hydro_set_float
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_REAL, "set_value", .true., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_size(name, size(src), size(view%rp))
    if (bmi_status == BMI_SUCCESS) view%rp = src
  end procedure ! wrf_hydro_set_float

  ! Set new values for a double model variable.
  module procedure wrf_hydro_set_double
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_DOUBLE, "set_value", .true., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_size(name, size(src), size(view%dp))
    if (bmi_status == BMI_SUCCESS) view%dp = src
  end procedure ! wrf_hydro_set_double

  ! Get integer values at particular (one-dimensional) indices.
  module procedure wrf_hydro_get_at_indices_int
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_INTEGER, "get_value_at_indices", .false., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_indices(name, inds, size(dest), size(view%ip))
    if (bmi_status == BMI_SUCCESS) dest = view%ip(inds)
  end procedure ! wrf_hydro_get_at_indices_int

  ! Get real values at particular (one-dimensional) indices.
  module procedure wrf_hydro_get_at_indices_float
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_REAL, "get_value_at_indices", .false., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_indices(name, inds, size(dest), size(view%rp))
    if (bmi_status == BMI_SUCCESS) dest = view%rp(inds)
  end procedure ! wrf_hydro_get_at_indices_float

  ! Get double values at particular (one-dimensional) indices.
  module procedure wrf_hydro_get_at_indices_double
    type(var_view) :: view
    bmi_status = get_view(name, TYPE_DOUBLE, "get_value_at_indices", .false., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_indices(name, inds, size(dest), size(view%dp))
    if (bmi_status == BMI_SUCCESS) dest = view%dp(inds)
  end procedure ! wrf_hydro_get_at_indices_double

  ! Set integer values at particular (one-dimensional) indices. The values
  ! are stored in order, so a repeated index keeps the last value.
  module procedure wrf_hydro_set_at_indices_int
    type(var_view) :: view
    integer :: k
    bmi_status = get_view(name, TYPE_INTEGER, "set_value_at_indices", .true., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_indices(name, inds, size(src), size(view%ip))
    if (bmi_status /= BMI_SUCCESS) return
    do k = 1, size(inds)
       view%ip(inds(k)) = src(k)
    end do
  end procedure ! wrf_hydro_set_at_indices_int

  ! Set real values at particular (one-dimensional) indices.
  module procedure wrf_hydro_set_at_indices_float
    type(var_view) :: view
    integer :: k
    bmi_status = get_view(name, TYPE_REAL, "set_value_at_indices", .true., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_indices(name, inds, size(src), size(view%rp))
    if (bmi_status /= BMI_SUCCESS) return
    do k = 1, size(inds)
       view%rp(inds(k)) = src(k)
    end do
  end procedure ! wrf_hydro_set_at_indices_float

  ! Set double values at particular (one-dimensional) indices.
  module procedure wrf_hydro_set_at_indices_double
    type(var_view) :: view
    integer :: k
    bmi_status = get_view(name, TYPE_DOUBLE, "set_value_at_indices", .true., view)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_indices(name, inds, size(src), size(view%dp))
    if (bmi_status /= BMI_SUCCESS) return
    do k = 1, size(inds)
       view%dp(inds(k)) = src(k)
    end do
  end procedure ! wrf_hydro_set_at_indices_double

  ! Get a reference to the given integer variable: a rank-1 pointer into the
  ! model's array, valid until finalize.
  module procedure wrf_hydro_get_ptr_int
    type(var_view) :: view
    dest_ptr => null()
    bmi_status = get_view(name, TYPE_INTEGER, "get_value_ptr", .false., view)
    if (bmi_status == BMI_SUCCESS) dest_ptr => view%ip
  end procedure ! wrf_hydro_get_ptr_int

  ! Get a reference to the given real variable.
  module procedure wrf_hydro_get_ptr_float
    type(var_view) :: view
    dest_ptr => null()
    bmi_status = get_view(name, TYPE_REAL, "get_value_ptr", .false., view)
    if (bmi_status == BMI_SUCCESS) dest_ptr => view%rp
  end procedure ! wrf_hydro_get_ptr_float

  ! Get a reference to the given double variable.
  module procedure wrf_hydro_get_ptr_double
    type(var_view) :: view
    dest_ptr => null()
    bmi_status = get_view(name, TYPE_DOUBLE, "get_value_ptr", .false., view)
    if (bmi_status == BMI_SUCCESS) dest_ptr => view%dp
  end procedure ! wrf_hydro_get_ptr_double

  ! ------------------------------------------------------------------
  ! Grids, from the registry
  !
  ! The land grid (0) is uniform_rectilinear: shape, spacing and origin,
  ! with x and y as ascending axes. The channel network (3) is unstructured:
  ! nodes with x and y (longitude and latitude), edges, and no faces. A
  ! function that does not apply to a grid's type fails. A function that
  ! fails fills its output with -1, except get_grid_shape, get_grid_x and
  ! get_grid_y, whose allocatable outputs stay deallocated.
  ! ------------------------------------------------------------------

  ! Get the grid type as a string.
  module procedure wrf_hydro_grid_type
    bmi_status = check_grid(grid, "get_grid_type")
    if (bmi_status == BMI_SUCCESS) type = grids(grid)%type
  end procedure ! wrf_hydro_grid_type

  ! Get number of dimensions of the computational grid.
  module procedure wrf_hydro_grid_rank
    rank = -1
    bmi_status = check_grid(grid, "get_grid_rank")
    if (bmi_status == BMI_SUCCESS) rank = grids(grid)%rank
  end procedure ! wrf_hydro_grid_rank

  ! Get the dimensions of the computational grid, slowest-varying first
  ! ([south_north, west_east] for the land grid).
  module procedure wrf_hydro_grid_shape
    bmi_status = check_grid_type(grid, "get_grid_shape", STRUCTURED_TYPES)
    if (bmi_status == BMI_SUCCESS) shape = grids(grid)%shape(1:grids(grid)%rank)
  end procedure ! wrf_hydro_grid_shape

  ! Get the total number of elements in the computational grid.
  module procedure wrf_hydro_grid_size
    size = -1
    bmi_status = check_grid(grid, "get_grid_size")
    if (bmi_status == BMI_SUCCESS) size = grids(grid)%n_nodes
  end procedure ! wrf_hydro_grid_size

  ! Get distance between nodes of the computational grid: [dy, dx] in
  ! metres for the land grid.
  module procedure wrf_hydro_grid_spacing
    bmi_status = check_grid_type(grid, "get_grid_spacing", UNIFORM_TYPES)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = check_length("get_grid_spacing", grid, size(spacing), grids(grid)%rank)
    if (bmi_status == BMI_SUCCESS) then
       spacing = grids(grid)%spacing(1:grids(grid)%rank)
    else
       spacing = -1.d0
    end if
  end procedure ! wrf_hydro_grid_spacing

  ! Get coordinates of the origin of the computational grid: [y, x] of the
  ! first node, the centre of the south-west cell of the land grid.
  module procedure wrf_hydro_grid_origin
    bmi_status = check_grid_type(grid, "get_grid_origin", UNIFORM_TYPES)
    if (bmi_status == BMI_SUCCESS) bmi_status = check_coordinates(grid, "get_grid_origin")
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = check_length("get_grid_origin", grid, size(origin), grids(grid)%rank)
    if (bmi_status == BMI_SUCCESS) then
       origin = [grids(grid)%y(1), grids(grid)%x(1)]
    else
       origin = -1.d0
    end if
  end procedure ! wrf_hydro_grid_origin

  ! Get the x-coordinates of the nodes of a computational grid: projected
  ! metres, one per column, for the land grid; degrees east, one per node,
  ! for the channel network.
  module procedure wrf_hydro_grid_x
    bmi_status = check_grid(grid, "get_grid_x")
    if (bmi_status == BMI_SUCCESS) bmi_status = check_coordinates(grid, "get_grid_x")
    if (bmi_status == BMI_SUCCESS) x = grids(grid)%x
  end procedure ! wrf_hydro_grid_x

  ! Get the y-coordinates of the nodes of a computational grid: projected
  ! metres, one per row, for the land grid; degrees north, one per node, for
  ! the channel network.
  module procedure wrf_hydro_grid_y
    bmi_status = check_grid(grid, "get_grid_y")
    if (bmi_status == BMI_SUCCESS) bmi_status = check_coordinates(grid, "get_grid_y")
    if (bmi_status == BMI_SUCCESS) y = grids(grid)%y
  end procedure ! wrf_hydro_grid_y

  ! Get the z-coordinates of the nodes of a computational grid. No grid of
  ! WRF-Hydro's BMI has a third dimension yet.
  module procedure wrf_hydro_grid_z
    z = -1.d0
    bmi_status = check_grid(grid, "get_grid_z")
    if (bmi_status /= BMI_SUCCESS) return
    call warn("get_grid_z: grid " // str(grid) // " has rank " // str(grids(grid)%rank) // &
         ", so its nodes have no z")
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_z

  ! Get the number of nodes in the grid: the grid size, for any type of grid.
  module procedure wrf_hydro_grid_node_count
    count = -1
    bmi_status = check_grid(grid, "get_grid_node_count")
    if (bmi_status == BMI_SUCCESS) count = grids(grid)%n_nodes
  end procedure ! wrf_hydro_grid_node_count

  ! Get the number of edges in an unstructured grid.
  module procedure wrf_hydro_grid_edge_count
    count = -1
    bmi_status = check_grid_type(grid, "get_grid_edge_count", UNSTRUCTURED_TYPES)
    if (bmi_status == BMI_SUCCESS) count = size(grids(grid)%edge_nodes) / 2
  end procedure ! wrf_hydro_grid_edge_count

  ! Get the number of faces in an unstructured grid. The channel network has
  ! none.
  module procedure wrf_hydro_grid_face_count
    count = -1
    bmi_status = check_grid_type(grid, "get_grid_face_count", UNSTRUCTURED_TYPES)
    if (bmi_status == BMI_SUCCESS) count = 0
  end procedure ! wrf_hydro_grid_face_count

  ! Get the edge-node connectivity: for each edge, the 0-based ids of its two
  ! nodes. In the channel network an edge goes from a node to the node its
  ! water flows into.
  module procedure wrf_hydro_grid_edge_nodes
    bmi_status = check_grid_type(grid, "get_grid_edge_nodes", UNSTRUCTURED_TYPES)
    if (bmi_status == BMI_SUCCESS) bmi_status = &
         check_length("get_grid_edge_nodes", grid, size(edge_nodes), size(grids(grid)%edge_nodes))
    if (bmi_status == BMI_SUCCESS) then
       edge_nodes = grids(grid)%edge_nodes
    else
       edge_nodes = -1
    end if
  end procedure ! wrf_hydro_grid_edge_nodes

  ! Get the face-edge connectivity: nothing, as the channel network has no
  ! faces. So do get_grid_face_nodes and get_grid_nodes_per_face.
  module procedure wrf_hydro_grid_face_edges
    bmi_status = check_grid_type(grid, "get_grid_face_edges", UNSTRUCTURED_TYPES)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = check_length("get_grid_face_edges", grid, size(face_edges), 0)
    if (bmi_status /= BMI_SUCCESS) face_edges = -1
  end procedure ! wrf_hydro_grid_face_edges

  ! Get the face-node connectivity.
  module procedure wrf_hydro_grid_face_nodes
    bmi_status = check_grid_type(grid, "get_grid_face_nodes", UNSTRUCTURED_TYPES)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = check_length("get_grid_face_nodes", grid, size(face_nodes), 0)
    if (bmi_status /= BMI_SUCCESS) face_nodes = -1
  end procedure ! wrf_hydro_grid_face_nodes

  ! Get the number of nodes for each face.
  module procedure wrf_hydro_grid_nodes_per_face
    bmi_status = check_grid_type(grid, "get_grid_nodes_per_face", UNSTRUCTURED_TYPES)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = check_length("get_grid_nodes_per_face", grid, size(nodes_per_face), 0)
    if (bmi_status /= BMI_SUCCESS) nodes_per_face = -1
  end procedure ! wrf_hydro_grid_nodes_per_face

  ! ------------------------------------
  ! Non-BMI procedures
  ! ------------------------------------

  ! Model introspection: the variables and grids of this run, from the
  ! registry.
  module procedure print_model_info
    integer :: i, g
    character(len=:), allocatable :: text
    if (model_state /= MODEL_INITIALIZED) then
       print *, "WRF-Hydro BMI: the model is not initialized, or is already finalized"
       return
    end if
    print '(a)', "WRF-Hydro BMI variables (name, grid, type, units, role: description):"
    do i = 1, N_VARS
       if (.not. available(i)) cycle
       print '(2x, a, ", grid ", i0, ", ", a, ", ", a, ", ", a, ": ", a)', trim(VARIABLES(i)%name), &
            VARIABLES(i)%grid, trim(TYPE_NAMES(VARIABLES(i)%type)), trim(VARIABLES(i)%units), &
            trim(ROLE_NAMES(VARIABLES(i)%role)), trim(VARIABLES(i)%description)
    end do
    print '(a)', "WRF-Hydro BMI grids (id: type, rank, nodes):"
    do g = 0, MAX_GRID_ID
       if (.not. grid_exists(g)) cycle
       text = str(g) // ": " // trim(grids(g)%type) // ", rank " // str(grids(g)%rank) // ", " // &
            str(grids(g)%n_nodes) // " nodes"
       if (allocated(grids(g)%edge_nodes)) text = text // ", " // str(size(grids(g)%edge_nodes) / 2) // " edges"
       if (.not. allocated(grids(g)%x)) text = text // ", coordinates unknown"
       print '(2x, a)', text
    end do
  end procedure ! print_model_info

  ! Record the status of a call for a BMI host (see the interface)
  module procedure stat_check
    if (bmi_status_in /= BMI_SUCCESS) then
       bmi_status_out = BMI_FAILURE
       print *, "- WARNING: a BMI call returned BMI_FAILURE"
       if (present(advance)) then
          if (advance .eqv. .false.) then
             error stop "STOPPING ON BMI_FAILURE"
          end if
       end if
    end if
  end procedure

  ! BMI_SUCCESS between initialize and finalize, when the model has a state
  integer function check_initialized(caller) result(bmi_status)
    character(len=*), intent(in) :: caller
    if (model_state == MODEL_INITIALIZED) then
       bmi_status = BMI_SUCCESS
    else
       call warn(caller // ": the model is not initialized, or is already finalized")
       bmi_status = BMI_FAILURE
    end if
  end function check_initialized

  ! Go to the run directory, where WRF-Hydro reads namelist.hrldas and
  ! hydro.namelist (it opens them in the current directory). config_file is
  !  - "" or "no config file": the run directory is the current directory;
  !  - a directory: the run directory;
  !  - a file in the run directory: namelist.hrldas, or a file of the BMI's
  !    settings. The settings are read from the file's namelist group
  !    &wrf_hydro_bmi, if it has one.
  ! The current directory belongs to the whole process, so a relative path the
  ! host uses afterwards starts from the run directory too.
  ! Fails, with a warning and back in the directory it started in, if
  ! config_file is neither a directory nor a file, if its &wrf_hydro_bmi group
  ! cannot be read, or if the run directory lacks a namelist: WRF-Hydro would
  ! stop the whole process.
  integer function enter_run_directory(config_file, settings) result(bmi_status)
    character(len=*), intent(in) :: config_file
    type(bmi_settings), intent(out) :: settings
    character(len=*), parameter :: caller = "wrf_hydro_initialize"
    character(len=*), parameter :: NAMELISTS(2) = [character(len=15) :: "namelist.hrldas", "hydro.namelist"]
    character(len=:), allocatable :: name, start_dir, run_dir
    logical :: found
    integer :: k
    bmi_status = BMI_SUCCESS
    name = trim(config_file)
    start_dir = current_directory()
    if (name == "" .or. name == "no config file") then
       continue
    else if (change_directory(name)) then
       continue                      ! a directory, now the current one
    else
       inquire(file=name, exist=found)
       if (.not. found) then
          call warn(caller // ": config_file " // name // " is neither a directory nor a file")
          bmi_status = BMI_FAILURE
          return
       end if
       bmi_status = read_settings(name, settings)
       if (bmi_status /= BMI_SUCCESS) return
       k = index(name, "/", back=.true.)
       if (k > 0) then
          run_dir = name(1:max(k - 1, 1))
          if (.not. change_directory(run_dir)) then
             call warn(caller // ": cannot go to " // run_dir // ", the directory of config_file " // name)
             bmi_status = BMI_FAILURE
             return
          end if
       end if
    end if
    do k = 1, size(NAMELISTS)
       inquire(file=trim(NAMELISTS(k)), exist=found)
       if (.not. found) then
          call warn(caller // ": the run directory " // current_directory() // " has no " // &
               trim(NAMELISTS(k)) // ". Give initialize the run directory, or a file in it, as config_file")
          if (start_dir /= "") found = change_directory(start_dir)
          bmi_status = BMI_FAILURE
          return
       end if
    end do
  end function enter_run_directory

  ! Read the BMI's settings from the namelist group &wrf_hydro_bmi of a file.
  ! A file without the group, such as namelist.hrldas, leaves the defaults.
  integer function read_settings(file, settings) result(bmi_status)
    character(len=*), intent(in) :: file
    type(bmi_settings), intent(inout) :: settings
    logical :: diag_files
    namelist /wrf_hydro_bmi/ diag_files
    integer :: unit, ios
    character(len=512) :: message
    bmi_status = BMI_SUCCESS
    diag_files = settings%diag_files
    message = ""
    open(newunit=unit, file=file, status="old", action="read", iostat=ios, iomsg=message)
    if (ios /= 0) then
       call warn("wrf_hydro_initialize: config_file " // file // " cannot be opened: " // trim(message))
       bmi_status = BMI_FAILURE
       return
    end if
    read(unit, nml=wrf_hydro_bmi, iostat=ios, iomsg=message)
    close(unit)
    if (ios > 0) then
       call warn("wrf_hydro_initialize: the group &wrf_hydro_bmi of config_file " // file // &
            " cannot be read: " // trim(message))
       bmi_status = BMI_FAILURE
       return
    end if
    ! (ios < 0: the file ends without the group)
    settings%diag_files = diag_files
  end function read_settings

  ! The current directory, or "" if it cannot be found
  function current_directory() result(path)
    character(len=:), allocatable :: path
    character(kind=c_char) :: buffer(MAX_PATH)
    integer :: n, k
    path = ""
    if (.not. c_associated(c_getcwd(buffer, int(MAX_PATH, c_size_t)))) return
    n = 0
    do while (n < MAX_PATH)
       if (buffer(n + 1) == c_null_char) exit
       n = n + 1
    end do
    path = repeat(" ", n)
    do k = 1, n
       path(k:k) = buffer(k)
    end do
  end function current_directory

  ! Make path the current directory. False if it is not a directory that
  ! can be entered.
  logical function change_directory(path)
    character(len=*), intent(in) :: path
    change_directory = c_chdir(trim(path) // c_null_char) == 0
  end function change_directory

  ! Find a variable of this run: i is its index in the registry's VARIABLES.
  ! Fails, with a warning, outside initialize..finalize and for a name the
  ! run does not have.
  integer function lookup(name, caller, i) result(bmi_status)
    character(len=*), intent(in) :: name, caller
    integer, intent(out) :: i
    i = 0
    bmi_status = check_initialized(caller)
    if (bmi_status /= BMI_SUCCESS) return
    i = find_var(name)
    if (i == 0) then
       call warn(caller // ": this run has no variable " // trim(name))
       bmi_status = BMI_FAILURE
    end if
  end function lookup

  ! A view of the values of a variable of this run, of the given type. Fails,
  ! with a warning, for a variable of another type and, when setting, for an
  ! output: update computes it, so a value set before would not be used.
  integer function get_view(name, vtype, caller, setting, view) result(bmi_status)
    character(len=*), intent(in) :: name, caller
    integer, intent(in) :: vtype
    logical, intent(in) :: setting
    type(var_view), intent(out) :: view
    integer :: i
    bmi_status = lookup(name, caller, i)
    if (bmi_status /= BMI_SUCCESS) return
    if (VARIABLES(i)%type /= vtype) then
       call warn(caller // ": variable " // trim(name) // " is " // &
            trim(TYPE_NAMES(VARIABLES(i)%type)) // ", not " // trim(TYPE_NAMES(vtype)))
       bmi_status = BMI_FAILURE
    else if (setting .and. VARIABLES(i)%role == ROLE_OUT) then
       call warn(caller // ": variable " // trim(name) // &
            " is an output: update computes it, so a value set now would not be used")
       bmi_status = BMI_FAILURE
    else
       view = var_values(i)
    end if
  end function get_view

  ! A grid of this run. Fails, with a warning, outside initialize..finalize
  ! and for an id the run does not have.
  integer function check_grid(grid, caller) result(bmi_status)
    integer, intent(in) :: grid
    character(len=*), intent(in) :: caller
    bmi_status = check_initialized(caller)
    if (bmi_status /= BMI_SUCCESS) return
    if (.not. grid_exists(grid)) then
       call warn(caller // ": this run has no grid " // str(grid))
       bmi_status = BMI_FAILURE
    end if
  end function check_grid

  ! A grid of this run, of one of the given types. Fails, with a warning, for
  ! a grid of another type, to which the caller does not apply.
  integer function check_grid_type(grid, caller, types) result(bmi_status)
    integer, intent(in) :: grid
    character(len=*), intent(in) :: caller, types(:)
    bmi_status = check_grid(grid, caller)
    if (bmi_status /= BMI_SUCCESS) return
    if (.not. any(types == grids(grid)%type)) then
       call warn(caller // ": grid " // str(grid) // " is " // trim(grids(grid)%type) // &
            ", to which this function does not apply")
       bmi_status = BMI_FAILURE
    end if
  end function check_grid_type

  ! A grid whose node coordinates are known. Only the land grid's can be
  ! unknown: they come from the file LAND_SPATIAL_META_FLNM of hydro.namelist.
  integer function check_coordinates(grid, caller) result(bmi_status)
    integer, intent(in) :: grid
    character(len=*), intent(in) :: caller
    if (allocated(grids(grid)%x) .and. allocated(grids(grid)%y)) then
       bmi_status = BMI_SUCCESS
    else
       call warn(caller // ": the node coordinates of grid " // str(grid) // " are unknown. The land " // &
            "grid's come from the file LAND_SPATIAL_META_FLNM of hydro.namelist")
       bmi_status = BMI_FAILURE
    end if
  end function check_coordinates

  ! BMI_SUCCESS if a caller's buffer of n_buffer values fits the n values of
  ! a grid function's result exactly
  integer function check_length(caller, grid, n_buffer, n) result(bmi_status)
    character(len=*), intent(in) :: caller
    integer, intent(in) :: grid, n_buffer, n
    if (n_buffer == n) then
       bmi_status = BMI_SUCCESS
    else
       call warn(caller // ": the result for grid " // str(grid) // " has " // str(n) // &
            " values, but the buffer has room for " // str(n_buffer))
       bmi_status = BMI_FAILURE
    end if
  end function check_length

  ! Bytes per value of a variable type
  integer function item_size(vtype)
    integer, intent(in) :: vtype
    select case (vtype)
    case (TYPE_INTEGER)
       item_size = storage_size(1) / 8
    case (TYPE_REAL)
       item_size = storage_size(1.0) / 8
    case default
       item_size = storage_size(1d0) / 8
    end select
  end function item_size

  ! BMI_SUCCESS if a caller's buffer of n_buffer values fits a variable of
  ! n_var values exactly: get_value and set_value copy all the values or none
  integer function check_size(name, n_buffer, n_var) result(bmi_status)
    character(len=*), intent(in) :: name
    integer, intent(in) :: n_buffer, n_var
    if (n_buffer == n_var) then
       bmi_status = BMI_SUCCESS
    else
       call warn("variable " // trim(name) // " has " // str(n_var) // &
            " values, but the buffer has room for " // str(n_buffer))
       bmi_status = BMI_FAILURE
    end if
  end function check_size

  ! BMI_SUCCESS if there is one value per index, and every index is a valid
  ! flat index (1 to n_var, in array element order) into a variable
  integer function check_indices(name, inds, n_values, n_var) result(bmi_status)
    character(len=*), intent(in) :: name
    integer, intent(in) :: inds(:)
    integer, intent(in) :: n_values, n_var
    if (size(inds) /= n_values) then
       call warn("variable " // trim(name) // ": " // str(size(inds)) // " indices but " // &
            str(n_values) // " values")
       bmi_status = BMI_FAILURE
    else if (any(inds < 1 .or. inds > n_var)) then
       call warn("variable " // trim(name) // ": an index is outside 1 to " // str(n_var))
       bmi_status = BMI_FAILURE
    else
       bmi_status = BMI_SUCCESS
    end if
  end function check_indices

  ! ------------------------------------
  ! Parallel BMI procedures
  ! ------------------------------------

  ! Give WRF-Hydro the communicator to run on, before initialize. Without
  ! this, WRF-Hydro runs on MPI_COMM_WORLD, and initializes MPI itself if the
  ! host has not (see finalize). WRF-Hydro works on a copy of comm, so its
  ! messages cannot mix with the host's.
  module procedure parallel_initialize_mpi
    use module_cpl_land, only : HYDRO_COMM_WORLD
    use mpi
    logical :: mpi_started
    integer :: ierr
    bmi_status = BMI_FAILURE
    if (model_state /= MODEL_NEW) then
       call warn("parallel_initialize must come before initialize")
       return
    end if
    call MPI_Initialized(mpi_started, ierr)
    if (.not. mpi_started) then
       call warn("parallel_initialize: MPI is not initialized. Initialize it first, or leave it to " // &
            "WRF-Hydro by not calling parallel_initialize")
       return
    end if
    if (comm == MPI_COMM_NULL) then
       call warn("parallel_initialize: the communicator is MPI_COMM_NULL")
       return
    end if
    ! a second call replaces the communicator of the first
    if (HYDRO_COMM_WORLD /= MPI_COMM_NULL) call MPI_Comm_free(HYDRO_COMM_WORLD, ierr)
    call MPI_Comm_dup(comm, HYDRO_COMM_WORLD, ierr)
    if (ierr /= MPI_SUCCESS) then
       call warn("parallel_initialize: MPI_Comm_dup failed")
       return
    end if
    bmi_status = BMI_SUCCESS
  end procedure ! parallel_initialize_mpi

  ! The partition functions below extend the BMI for parallel models, but no
  ! specification says what they return, and WRF-Hydro does not support them.
  ! Under MPI each process's grids are its own part of the model's: the land
  ! grid's coordinates say where the part lies in the whole grid. Only
  ! get_grid_partition_size works: it is get_grid_size, the size of the part.

  module procedure get_grid_partition_size
    bmi_status = this%get_grid_size(grid, size)
  end procedure ! get_grid_partition_size

  module procedure get_grid_partition_range
    start = -1
    end = -1
    bmi_status = unsupported("get_grid_partition_range")
  end procedure ! get_grid_partition_range

  module procedure get_grid_global_node_nr
    global_index = -1
    bmi_status = unsupported("get_grid_global_node_nr")
  end procedure ! get_grid_global_node_nr

  module procedure get_grid_global_edge_nr
    global_index = -1
    bmi_status = unsupported("get_grid_global_edge_nr")
  end procedure ! get_grid_global_edge_nr

  module procedure get_grid_global_face_nr
    global_index = -1
    bmi_status = unsupported("get_grid_global_face_nr")
  end procedure ! get_grid_global_face_nr

  module procedure get_grid_node_partition
    partition = -1
    bmi_status = unsupported("get_grid_node_partition")
  end procedure ! get_grid_node_partition

  module procedure get_grid_edge_partition
    partition = -1
    bmi_status = unsupported("get_grid_edge_partition")
  end procedure ! get_grid_edge_partition

  module procedure get_grid_face_partition
    partition = -1
    bmi_status = unsupported("get_grid_face_partition")
  end procedure ! get_grid_face_partition

  module procedure get_grid_partition_node_count
    count = -1
    bmi_status = unsupported("get_grid_partition_node_count")
  end procedure ! get_grid_partition_node_count

  module procedure get_grid_partition_edge_count
    count = -1
    bmi_status = unsupported("get_grid_partition_edge_count")
  end procedure ! get_grid_partition_edge_count

  module procedure get_grid_partition_face_count
    count = -1
    bmi_status = unsupported("get_grid_partition_face_count")
  end procedure ! get_grid_partition_face_count

  ! BMI_FAILURE, with a warning, for a function WRF-Hydro does not support
  integer function unsupported(caller) result(bmi_status)
    character(len=*), intent(in) :: caller
    call warn(caller // ": WRF-Hydro does not support this function")
    bmi_status = BMI_FAILURE
  end function unsupported

end submodule bmi_wrf_hydro_nwm_smod
