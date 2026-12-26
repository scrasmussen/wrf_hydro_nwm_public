submodule (bmi_wrf_hydro_nwm_bind_c_mod) bmi_wrf_hydro_nwm_smod
  implicit none

contains

  ! Get the name of the model.
  module procedure wrf_hydro_component_name_c
    character(len=BMI_MAX_COMPONENT_NAME), pointer :: model_name
    bmi_status = wrf_hydro%get_component_name(model_name)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(model_name, name, BMI_MAX_COMPONENT_NAME)
  end procedure ! wrf_hydro_component_name

  ! Perform startup tasks for the model. config_file is a C string: the run
  ! directory, or a file in it (see initialize in bmi_wrf_hydro_nwm.f90).
  module procedure wrf_hydro_initialize_c
    character(len=4096) :: f_config_file
    integer :: n
    call c_to_f_str(config_file, f_config_file, n)
    if (n == len(f_config_file)) then
       print '(a)', "WARNING: initialize: config_file is longer than 4095 characters"
       bmi_status = BMI_FAILURE
       return
    end if
    bmi_status = wrf_hydro%initialize(f_config_file(1:n))
  end procedure ! wrf_hydro_initialize

  ! Advance the model one time step.
  module procedure wrf_hydro_update_c
    bmi_status = wrf_hydro%update()
  end procedure ! wrf_hydro_update

  ! Perform teardown tasks for the model.
  module procedure wrf_hydro_finalize_c
    bmi_status = wrf_hydro%finalize()
  end procedure ! wrf_hydro_finalize

  ! Advance the model until the given time.
  module procedure wrf_hydro_update_until_c
    bmi_status = wrf_hydro%update_until(time)
  end procedure ! wrf_hydro_update_until

  ! Count a model's input variables.
  module procedure wrf_hydro_input_item_count_c
    bmi_status = wrf_hydro%get_input_item_count(count)
  end procedure ! wrf_hydro_input_item_count

  ! Count a model's output variables.
  module procedure wrf_hydro_output_item_count_c
    bmi_status = wrf_hydro%get_output_item_count(count)
  end procedure ! wrf_hydro_output_item_count

  ! Start time of the model.
  module procedure wrf_hydro_start_time_c
    bmi_status = wrf_hydro%get_start_time(time)
  end procedure ! wrf_hydro_start_time

  ! End time of the model.
  module procedure wrf_hydro_end_time_c
    bmi_status = wrf_hydro%get_end_time(time)
  end procedure ! wrf_hydro_end_time

  ! Time step of the model.
  module procedure wrf_hydro_time_step_c
    bmi_status = wrf_hydro%get_time_step(time_step)
  end procedure ! wrf_hydro_time_step

  ! Current time of the model.
  module procedure wrf_hydro_current_time_c
    bmi_status = wrf_hydro%get_current_time(time)
  end procedure ! wrf_hydro_current_time

  ! Get the grid identifier for the given variable.
  module procedure wrf_hydro_var_grid_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_grid(var_name(1:n), grid)
  end procedure ! wrf_hydro_var_grid

  ! List a model's input variables, one in each BMI_MAX_VAR_NAME bytes.
  module procedure wrf_hydro_input_var_names_c
    character(len=BMI_MAX_VAR_NAME), pointer :: f_names(:)
    bmi_status = wrf_hydro%get_input_var_names(f_names)
    if (bmi_status == BMI_SUCCESS) call names_to_c(f_names, names)
  end procedure ! wrf_hydro_input_var_names

  ! List a model's output variables, one in each BMI_MAX_VAR_NAME bytes.
  module procedure wrf_hydro_output_var_names_c
    character(len=BMI_MAX_VAR_NAME), pointer :: f_names(:)
    bmi_status = wrf_hydro%get_output_var_names(f_names)
    if (bmi_status == BMI_SUCCESS) call names_to_c(f_names, names)
  end procedure ! wrf_hydro_output_var_names

  ! Get the data type of the given variable as a string.
  module procedure wrf_hydro_var_type_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_TYPE_NAME) :: var_type
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_type(var_name(1:n), var_type)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(var_type, type, BMI_MAX_TYPE_NAME)
  end procedure ! wrf_hydro_var_type

  ! Get the units of the given variable.
  module procedure wrf_hydro_var_units_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_UNITS_NAME) :: var_units
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_units(var_name(1:n), var_units)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(var_units, units, BMI_MAX_UNITS_NAME)
  end procedure ! wrf_hydro_var_units

  ! Get memory use per array element, in bytes.
  module procedure wrf_hydro_var_itemsize_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_itemsize(var_name(1:n), size)
  end procedure ! wrf_hydro_var_itemsize

  ! Get size of the given variable, in bytes.
  module procedure wrf_hydro_var_nbytes_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_nbytes(var_name(1:n), nbytes)
  end procedure ! wrf_hydro_var_nbytes

  ! Describe where a variable is located: node, edge, or face.
  module procedure wrf_hydro_var_location_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_LOCATION_NAME) :: var_location
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_location(var_name(1:n), var_location)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(var_location, location, BMI_MAX_LOCATION_NAME)
  end procedure ! wrf_hydro_var_location

  ! Time units of the model.
  module procedure wrf_hydro_time_units_c
    character(len=BMI_MAX_UNITS_NAME) :: units_name
    bmi_status = wrf_hydro%get_time_units(units_name)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(units_name, units, BMI_MAX_UNITS_NAME)
  end procedure ! wrf_hydro_time_units

  ! Get a copy of values (flattened!) of the given integer variable.
  module procedure wrf_hydro_get_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_value_int(var_name(1:n_chars), dest(1:n))
  end procedure ! wrf_hydro_get_int

  ! Get a copy of values (flattened!) of the given real variable.
  module procedure wrf_hydro_get_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_value_float(var_name(1:n_chars), dest(1:n))
  end procedure ! wrf_hydro_get_float

  ! Get a copy of values (flattened!) of the given double variable.
  module procedure wrf_hydro_get_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_value_double(var_name(1:n_chars), dest(1:n))
  end procedure ! wrf_hydro_get_double

  ! Get a reference to the given integer variable.
  module procedure wrf_hydro_get_ptr_int_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_get_ptr_int

  ! Get a reference to the given real variable.
  module procedure wrf_hydro_get_ptr_float_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_get_ptr_float

  ! Get a reference to the given double variable.
  module procedure wrf_hydro_get_ptr_double_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_get_ptr_double

  ! The *_at_indices functions take inds(1) as the number of indices, and the
  ! 1-based indices after it (not the standard C BMI form; see PLAN.md C5).

  ! Get integer values at particular (one-dimensional) indices.
  module procedure wrf_hydro_get_at_indices_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n_inds
    call c_to_f_str(name, var_name, n_chars)
    n_inds = inds(1)
    bmi_status = BMI_FAILURE
    if (n_inds >= 0) bmi_status = wrf_hydro%get_value_at_indices_int( &
         var_name(1:n_chars), dest(1:n_inds), inds(2:n_inds + 1))
  end procedure ! wrf_hydro_get_at_indices_int

  ! Get real values at particular (one-dimensional) indices.
  module procedure wrf_hydro_get_at_indices_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n_inds
    call c_to_f_str(name, var_name, n_chars)
    n_inds = inds(1)
    bmi_status = BMI_FAILURE
    if (n_inds >= 0) bmi_status = wrf_hydro%get_value_at_indices_float( &
         var_name(1:n_chars), dest(1:n_inds), inds(2:n_inds + 1))
  end procedure ! wrf_hydro_get_at_indices_float

  ! Get double values at particular (one-dimensional) indices.
  module procedure wrf_hydro_get_at_indices_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n_inds
    call c_to_f_str(name, var_name, n_chars)
    n_inds = inds(1)
    bmi_status = BMI_FAILURE
    if (n_inds >= 0) bmi_status = wrf_hydro%get_value_at_indices_double( &
         var_name(1:n_chars), dest(1:n_inds), inds(2:n_inds + 1))
  end procedure ! wrf_hydro_get_at_indices_double

  ! Set new values for an integer model variable.
  module procedure wrf_hydro_set_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%set_value_int(var_name(1:n_chars), src(1:n))
  end procedure ! wrf_hydro_set_int

  ! Set new values for a real model variable.
  module procedure wrf_hydro_set_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%set_value_float(var_name(1:n_chars), src(1:n))
  end procedure ! wrf_hydro_set_float

  ! Set new values for a double model variable.
  module procedure wrf_hydro_set_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%set_value_double(var_name(1:n_chars), src(1:n))
  end procedure ! wrf_hydro_set_double

  ! Set integer values at particular (one-dimensional) indices.
  module procedure wrf_hydro_set_at_indices_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n_inds
    call c_to_f_str(name, var_name, n_chars)
    n_inds = inds(1)
    bmi_status = BMI_FAILURE
    if (n_inds >= 0) bmi_status = wrf_hydro%set_value_at_indices_int( &
         var_name(1:n_chars), inds(2:n_inds + 1), src(1:n_inds))
  end procedure ! wrf_hydro_set_at_indices_int

  ! Set real values at particular (one-dimensional) indices.
  module procedure wrf_hydro_set_at_indices_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n_inds
    call c_to_f_str(name, var_name, n_chars)
    n_inds = inds(1)
    bmi_status = BMI_FAILURE
    if (n_inds >= 0) bmi_status = wrf_hydro%set_value_at_indices_float( &
         var_name(1:n_chars), inds(2:n_inds + 1), src(1:n_inds))
  end procedure ! wrf_hydro_set_at_indices_float

  ! Set double values at particular (one-dimensional) indices.
  module procedure wrf_hydro_set_at_indices_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n_inds
    call c_to_f_str(name, var_name, n_chars)
    n_inds = inds(1)
    bmi_status = BMI_FAILURE
    if (n_inds >= 0) bmi_status = wrf_hydro%set_value_at_indices_double( &
         var_name(1:n_chars), inds(2:n_inds + 1), src(1:n_inds))
  end procedure ! wrf_hydro_set_at_indices_double

  ! Get number of dimensions of the computational grid.
  module procedure wrf_hydro_grid_rank_c
    bmi_status = wrf_hydro%get_grid_rank(grid, rank)
  end procedure ! wrf_hydro_grid_rank

  ! Get the total number of elements in the computational grid.
  module procedure wrf_hydro_grid_size_c
    bmi_status = wrf_hydro%get_grid_size(grid, size)
  end procedure ! wrf_hydro_grid_size

  ! Get the grid type as a string.
  module procedure wrf_hydro_grid_type_c
    character(len=BMI_MAX_TYPE_NAME) :: grid_type
    bmi_status = wrf_hydro%get_grid_type(grid, grid_type)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(grid_type, type, BMI_MAX_TYPE_NAME)
  end procedure ! wrf_hydro_grid_type

  ! Get the dimensions of the computational grid.
  module procedure wrf_hydro_grid_shape_c
    integer, allocatable :: grid_shape(:)
    bmi_status = wrf_hydro%get_grid_shape(grid, grid_shape)
    if (bmi_status == BMI_SUCCESS) shape(1:size(grid_shape)) = grid_shape
  end procedure ! wrf_hydro_grid_shape

  !---------------------------------------------------------------------
  ! STUBS: not implemented yet. They return BMI_FAILURE and write nothing.
  !        Their array arguments are assumed-shape, which a C caller cannot
  !        pass (PLAN.md C3), so these must not touch them.
  !---------------------------------------------------------------------

  ! Get distance between nodes of the computational grid.
  module procedure wrf_hydro_grid_spacing_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_spacing

  ! Get coordinates of the origin of the computational grid.
  module procedure wrf_hydro_grid_origin_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_origin

  ! Get the x-coordinates of the nodes of a computational grid.
  module procedure wrf_hydro_grid_x_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_x

  ! Get the y-coordinates of the nodes of a computational grid.
  module procedure wrf_hydro_grid_y_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_y

  ! Get the z-coordinates of the nodes of a computational grid.
  module procedure wrf_hydro_grid_z_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_z

  ! Get the number of nodes in an unstructured grid.
  module procedure wrf_hydro_grid_node_count_c
    bmi_status = wrf_hydro%get_grid_node_count(grid, count)
  end procedure ! wrf_hydro_grid_node_count

  ! Get the number of edges in an unstructured grid.
  module procedure wrf_hydro_grid_edge_count_c
    bmi_status = wrf_hydro%get_grid_edge_count(grid, count)
  end procedure ! wrf_hydro_grid_edge_count

  ! Get the number of faces in an unstructured grid.
  module procedure wrf_hydro_grid_face_count_c
    bmi_status = wrf_hydro%get_grid_face_count(grid, count)
  end procedure ! wrf_hydro_grid_face_count

  ! Get the edge-node connectivity.
  module procedure wrf_hydro_grid_edge_nodes_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_edge_nodes

  ! Get the face-edge connectivity.
  module procedure wrf_hydro_grid_face_edges_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_face_edges

  ! Get the face-node connectivity.
  module procedure wrf_hydro_grid_face_nodes_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_face_nodes

  ! Get the number of nodes for each face.
  module procedure wrf_hydro_grid_nodes_per_face_c
    bmi_status = BMI_FAILURE
  end procedure ! wrf_hydro_grid_nodes_per_face


  ! ------------------------------------
  ! Non-BMI procedures
  ! ------------------------------------

  ! The number of values of a variable: the size of its grid
  integer function var_size(var_name, n) result(bmi_status)
    character(len=*), intent(in) :: var_name
    integer, intent(out) :: n
    integer :: grid
    bmi_status = wrf_hydro%get_var_grid(var_name, grid)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_size(grid, n)
  end function var_size

  ! Copy a Fortran string into a C buffer of max_len bytes, as a NUL-terminated
  ! string without the trailing blanks. Nothing past the NUL is written, and a
  ! string that does not fit is cut to max_len - 1 characters.
  subroutine f_to_c_str(f_str, c_str, max_len)
    character(len=*), intent(in) :: f_str
    character(c_char), intent(inout) :: c_str(*)
    integer, intent(in) :: max_len
    integer :: i, n
    n = min(len_trim(f_str), max_len - 1)
    do i = 1, n
       c_str(i) = f_str(i:i)
    end do
    c_str(n + 1) = c_null_char
  end subroutine f_to_c_str

  ! Copy a NUL-terminated C string into a Fortran string. The copy stops at
  ! the NUL, so a short C string is never read past its end, and at
  ! len(f_str) characters. n is the number of characters copied.
  subroutine c_to_f_str(c_str, f_str, n)
    character(c_char), intent(in) :: c_str(*)
    character(len=*), intent(out) :: f_str
    integer, intent(out) :: n
    f_str = ""
    n = 0
    do while (n < len(f_str))
       if (c_str(n + 1) == c_null_char) exit
       n = n + 1
       f_str(n:n) = c_str(n)
    end do
  end subroutine c_to_f_str

  ! Copy a list of names into consecutive slots of BMI_MAX_VAR_NAME bytes
  subroutine names_to_c(f_names, c_names)
    character(len=*), intent(in) :: f_names(:)
    character(c_char), intent(inout) :: c_names(*)
    integer :: i
    do i = 1, size(f_names)
       call f_to_c_str(f_names(i), c_names((i - 1) * BMI_MAX_VAR_NAME + 1), BMI_MAX_VAR_NAME)
    end do
  end subroutine names_to_c

  ! Model introspection.
  module procedure print_model_info_c
  end procedure ! print_model_info

  ! Check the status and update bmi_status if necessary
  module procedure stat_check_c
    if (status .ne. BMI_SUCCESS) then
       bmi_status = BMI_FAILURE
    end if
  end procedure

end submodule bmi_wrf_hydro_nwm_smod
