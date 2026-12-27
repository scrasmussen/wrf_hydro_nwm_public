! WRF-Hydro's BMI for C, and for the Python package bmi_wrf_hydro_nwm:
! the library libbmi_wrf_hydro_nwm_bind_c.
!
! These are the functions of the BMI 2.0 C binding (bmi.h of csdms/bmi-c),
! without its argument Bmi *self, under their BMI names. bmi_wrf_hydro_nwm.h
! declares them for C. WRF-Hydro keeps its state in module variables, so a
! process holds one model, and these functions drive it.
!
! - The scalars that go in (grid, time, count) are passed by value. Results
!   come back through pointers.
! - A string that goes in ends with a NUL and is read up to it. A string
!   that comes back ends with a NUL, in a buffer of BMI_MAX_*_NAME bytes that
!   the caller allocates. get_input_var_names and get_output_var_names fill
!   an array of get_*_item_count pointers to such buffers.
! - get_var_type gives the type in C: int, float or double.
! - The caller allocates every array that comes back, with as many values as
!   the result has (bmi_wrf_hydro_nwm.h says how many). A grid function that
!   fails fills it with -1 when it can tell its size, as in Fortran.
! - Indices are 0-based, and the *_at_indices functions take their number.
! - get_value, get_value_ptr, get_value_at_indices, set_value and
!   set_value_at_indices take values of the variable's type (void *). Their
!   variants whose names end in _int, _float and _double take typed arrays,
!   and fail for a variable of another type.
module bmi_wrf_hydro_nwm_bind_c_mod
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_float, c_double, c_char
  implicit none

  ! the sizes of the string buffers, in bytes, NUL included
  integer(c_int), parameter :: BMI_MAX_COMPONENT_NAME = 2048
  integer(c_int), parameter :: BMI_MAX_VAR_NAME = 2048
  integer(c_int), parameter :: BMI_MAX_TYPE_NAME = 2048
  integer(c_int), parameter :: BMI_MAX_UNITS_NAME = 2048
  integer(c_int), parameter :: BMI_MAX_LOCATION_NAME = 2048

  integer(c_int), parameter :: BMI_FAILURE = 1
  integer(c_int), parameter :: BMI_SUCCESS = 0

  type (bmi_wrf_hydro_nwm) :: wrf_hydro

  interface

    ! ------------------------------------------------------------------
    ! Initialize, run, finalize
    ! ------------------------------------------------------------------

    ! Perform startup tasks for the model.
    module function wrf_hydro_initialize_c(config_file) result(bmi_status) &
         bind(c, name="initialize")
      character(c_char), intent(in) :: config_file(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_initialize_c

    ! Advance the model one time step.
    module function wrf_hydro_update_c() result(bmi_status) &
         bind(c, name="update")
      integer(c_int) :: bmi_status
    end function wrf_hydro_update_c

    ! Advance the model until the given time.
    module function wrf_hydro_update_until_c(time) result(bmi_status) &
         bind(c, name="update_until")
      real(c_double), value, intent(in) :: time
      integer(c_int) :: bmi_status
    end function wrf_hydro_update_until_c

    ! Perform teardown tasks for the model.
    module function wrf_hydro_finalize_c() result(bmi_status) &
         bind(c, name="finalize")
      integer(c_int) :: bmi_status
    end function wrf_hydro_finalize_c

    ! ------------------------------------------------------------------
    ! Exchange items
    ! ------------------------------------------------------------------

    ! Get the name of the model.
    module function wrf_hydro_component_name_c(name) result(bmi_status) &
         bind(c, name="get_component_name")
      character(c_char), intent(out) :: name(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_component_name_c

    ! Count a model's input variables.
    module function wrf_hydro_input_item_count_c(count) result(bmi_status) &
         bind(c, name="get_input_item_count")
      integer(c_int), intent(out) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_input_item_count_c

    ! Count a model's output variables.
    module function wrf_hydro_output_item_count_c(count) result(bmi_status) &
         bind(c, name="get_output_item_count")
      integer(c_int), intent(out) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_output_item_count_c

    ! List a model's input variables: names is a char **.
    module function wrf_hydro_input_var_names_c(names) result(bmi_status) &
         bind(c, name="get_input_var_names")
      type(c_ptr), value :: names
      integer(c_int) :: bmi_status
    end function wrf_hydro_input_var_names_c

    ! List a model's output variables: names is a char **.
    module function wrf_hydro_output_var_names_c(names) result(bmi_status) &
         bind(c, name="get_output_var_names")
      type(c_ptr), value :: names
      integer(c_int) :: bmi_status
    end function wrf_hydro_output_var_names_c

    ! ------------------------------------------------------------------
    ! Variable information
    ! ------------------------------------------------------------------

    ! Get the grid identifier for the given variable.
    module function wrf_hydro_var_grid_c(name, grid) result(bmi_status) &
         bind(c, name="get_var_grid")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(out) :: grid
      integer(c_int) :: bmi_status
    end function wrf_hydro_var_grid_c

    ! Get the data type of the given variable as a string: int, float or
    ! double.
    module function wrf_hydro_var_type_c(name, type) result(bmi_status) &
         bind(c, name="get_var_type")
      character(c_char), intent(in) :: name(*)
      character(c_char), intent(out) :: type(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_var_type_c

    ! Get the units of the given variable.
    module function wrf_hydro_var_units_c(name, units) result(bmi_status) &
         bind(c, name="get_var_units")
      character(c_char), intent(in) :: name(*)
      character(c_char), intent(out) :: units(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_var_units_c

    ! Get memory use per array element, in bytes.
    module function wrf_hydro_var_itemsize_c(name, size) result(bmi_status) &
         bind(c, name="get_var_itemsize")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(out) :: size
      integer(c_int) :: bmi_status
    end function wrf_hydro_var_itemsize_c

    ! Get size of the given variable, in bytes.
    module function wrf_hydro_var_nbytes_c(name, nbytes) result(bmi_status) &
         bind(c, name="get_var_nbytes")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(out) :: nbytes
      integer(c_int) :: bmi_status
    end function wrf_hydro_var_nbytes_c

    ! Describe where a variable is located: node, edge, or face.
    module function wrf_hydro_var_location_c(name, location) result(bmi_status) &
         bind(c, name="get_var_location")
      character(c_char), intent(in) :: name(*)
      character(c_char), intent(out) :: location(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_var_location_c

    ! ------------------------------------------------------------------
    ! Time information
    ! ------------------------------------------------------------------

    ! Current time of the model.
    module function wrf_hydro_current_time_c(time) result(bmi_status) &
         bind(c, name="get_current_time")
      real(c_double), intent(out) :: time
      integer(c_int) :: bmi_status
    end function wrf_hydro_current_time_c

    ! Start time of the model.
    module function wrf_hydro_start_time_c(time) result(bmi_status) &
         bind(c, name="get_start_time")
      real(c_double), intent(out) :: time
      integer(c_int) :: bmi_status
    end function wrf_hydro_start_time_c

    ! End time of the model.
    module function wrf_hydro_end_time_c(time) result(bmi_status) &
         bind(c, name="get_end_time")
      real(c_double), intent(out) :: time
      integer(c_int) :: bmi_status
    end function wrf_hydro_end_time_c

    ! Time units of the model.
    module function wrf_hydro_time_units_c(units) result(bmi_status) &
         bind(c, name="get_time_units")
      character(c_char), intent(out) :: units(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_time_units_c

    ! Time step of the model.
    module function wrf_hydro_time_step_c(time_step) result(bmi_status) &
         bind(c, name="get_time_step")
      real(c_double), intent(out) :: time_step
      integer(c_int) :: bmi_status
    end function wrf_hydro_time_step_c

    ! ------------------------------------------------------------------
    ! Getters and setters, for values of the variable's type (void *)
    ! ------------------------------------------------------------------

    ! Get a copy of values (flattened!) of the given variable.
    module function wrf_hydro_get_value_c(name, dest) result(bmi_status) &
         bind(c, name="get_value")
      character(c_char), intent(in) :: name(*)
      type(c_ptr), value :: dest
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_value_c

    ! Get a reference to the given variable: dest_ptr is a void **.
    module function wrf_hydro_get_value_ptr_c(name, dest_ptr) result(bmi_status) &
         bind(c, name="get_value_ptr")
      character(c_char), intent(in) :: name(*)
      type(c_ptr), intent(out) :: dest_ptr
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_value_ptr_c

    ! Get values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_get_value_at_indices_c(name, dest, inds, count) &
         result(bmi_status) bind(c, name="get_value_at_indices")
      character(c_char), intent(in) :: name(*)
      type(c_ptr), value :: dest
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_value_at_indices_c

    ! Set new values for a model variable.
    module function wrf_hydro_set_value_c(name, src) result(bmi_status) &
         bind(c, name="set_value")
      character(c_char), intent(in) :: name(*)
      type(c_ptr), value :: src
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_value_c

    ! Set values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_set_value_at_indices_c(name, inds, count, src) &
         result(bmi_status) bind(c, name="set_value_at_indices")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      type(c_ptr), value :: src
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_value_at_indices_c

    ! ------------------------------------------------------------------
    ! Getters and setters for one type
    ! ------------------------------------------------------------------

    ! Get a copy of values (flattened!) of the given integer variable.
    module function wrf_hydro_get_int_c(name, dest) result(bmi_status) &
         bind(c, name="get_value_int")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(out) :: dest(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_int_c

    ! Get a copy of values (flattened!) of the given real variable.
    module function wrf_hydro_get_float_c(name, dest) result(bmi_status) &
         bind(c, name="get_value_float")
      character(c_char), intent(in) :: name(*)
      real(c_float), intent(out) :: dest(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_float_c

    ! Get a copy of values (flattened!) of the given double variable.
    module function wrf_hydro_get_double_c(name, dest) result(bmi_status) &
         bind(c, name="get_value_double")
      character(c_char), intent(in) :: name(*)
      real(c_double), intent(out) :: dest(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_double_c

    ! Get a reference to the given integer variable: dest_ptr is an int **.
    module function wrf_hydro_get_ptr_int_c(name, dest_ptr) result(bmi_status) &
         bind(c, name="get_value_ptr_int")
      character(c_char), intent(in) :: name(*)
      type(c_ptr), intent(out) :: dest_ptr
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_ptr_int_c

    ! Get a reference to the given real variable: dest_ptr is a float **.
    module function wrf_hydro_get_ptr_float_c(name, dest_ptr) result(bmi_status) &
         bind(c, name="get_value_ptr_float")
      character(c_char), intent(in) :: name(*)
      type(c_ptr), intent(out) :: dest_ptr
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_ptr_float_c

    ! Get a reference to the given double variable: dest_ptr is a double **.
    module function wrf_hydro_get_ptr_double_c(name, dest_ptr) result(bmi_status) &
         bind(c, name="get_value_ptr_double")
      character(c_char), intent(in) :: name(*)
      type(c_ptr), intent(out) :: dest_ptr
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_ptr_double_c

    ! Get integer values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_get_at_indices_int_c(name, dest, inds, count) &
         result(bmi_status) bind(c, name="get_value_at_indices_int")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(out) :: dest(*)
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_at_indices_int_c

    ! Get real values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_get_at_indices_float_c(name, dest, inds, count) &
         result(bmi_status) bind(c, name="get_value_at_indices_float")
      character(c_char), intent(in) :: name(*)
      real(c_float), intent(out) :: dest(*)
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_at_indices_float_c

    ! Get double values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_get_at_indices_double_c(name, dest, inds, count) &
         result(bmi_status) bind(c, name="get_value_at_indices_double")
      character(c_char), intent(in) :: name(*)
      real(c_double), intent(out) :: dest(*)
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_get_at_indices_double_c

    ! Set new values for an integer model variable.
    module function wrf_hydro_set_int_c(name, src) result(bmi_status) &
         bind(c, name="set_value_int")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(in) :: src(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_int_c

    ! Set new values for a real model variable.
    module function wrf_hydro_set_float_c(name, src) result(bmi_status) &
         bind(c, name="set_value_float")
      character(c_char), intent(in) :: name(*)
      real(c_float), intent(in) :: src(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_float_c

    ! Set new values for a double model variable.
    module function wrf_hydro_set_double_c(name, src) result(bmi_status) &
         bind(c, name="set_value_double")
      character(c_char), intent(in) :: name(*)
      real(c_double), intent(in) :: src(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_double_c

    ! Set integer values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_set_at_indices_int_c(name, inds, count, src) &
         result(bmi_status) bind(c, name="set_value_at_indices_int")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      integer(c_int), intent(in) :: src(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_at_indices_int_c

    ! Set real values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_set_at_indices_float_c(name, inds, count, src) &
         result(bmi_status) bind(c, name="set_value_at_indices_float")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      real(c_float), intent(in) :: src(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_at_indices_float_c

    ! Set double values at particular (one-dimensional, 0-based) indices.
    module function wrf_hydro_set_at_indices_double_c(name, inds, count, src) &
         result(bmi_status) bind(c, name="set_value_at_indices_double")
      character(c_char), intent(in) :: name(*)
      integer(c_int), intent(in) :: inds(*)
      integer(c_int), value, intent(in) :: count
      real(c_double), intent(in) :: src(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_set_at_indices_double_c

    ! ------------------------------------------------------------------
    ! Grid information
    ! ------------------------------------------------------------------

    ! Get number of dimensions of the computational grid.
    module function wrf_hydro_grid_rank_c(grid, rank) result(bmi_status) &
         bind(c, name="get_grid_rank")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: rank
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_rank_c

    ! Get the total number of elements in the computational grid.
    module function wrf_hydro_grid_size_c(grid, size) result(bmi_status) &
         bind(c, name="get_grid_size")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: size
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_size_c

    ! Get the grid type as a string.
    module function wrf_hydro_grid_type_c(grid, type) result(bmi_status) &
         bind(c, name="get_grid_type")
      integer(c_int), value, intent(in) :: grid
      character(c_char), intent(out) :: type(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_type_c

    ! Get the dimensions of the computational grid: rank values.
    module function wrf_hydro_grid_shape_c(grid, shape) result(bmi_status) &
         bind(c, name="get_grid_shape")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: shape(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_shape_c

    ! Get distance between nodes of the computational grid: rank values.
    module function wrf_hydro_grid_spacing_c(grid, spacing) result(bmi_status) &
         bind(c, name="get_grid_spacing")
      integer(c_int), value, intent(in) :: grid
      real(c_double), intent(out) :: spacing(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_spacing_c

    ! Get coordinates of the origin of the computational grid: rank values.
    module function wrf_hydro_grid_origin_c(grid, origin) result(bmi_status) &
         bind(c, name="get_grid_origin")
      integer(c_int), value, intent(in) :: grid
      real(c_double), intent(out) :: origin(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_origin_c

    ! Get the x-coordinates of the nodes of a computational grid.
    module function wrf_hydro_grid_x_c(grid, x) result(bmi_status) &
         bind(c, name="get_grid_x")
      integer(c_int), value, intent(in) :: grid
      real(c_double), intent(out) :: x(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_x_c

    ! Get the y-coordinates of the nodes of a computational grid.
    module function wrf_hydro_grid_y_c(grid, y) result(bmi_status) &
         bind(c, name="get_grid_y")
      integer(c_int), value, intent(in) :: grid
      real(c_double), intent(out) :: y(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_y_c

    ! Get the z-coordinates of the nodes of a computational grid.
    module function wrf_hydro_grid_z_c(grid, z) result(bmi_status) &
         bind(c, name="get_grid_z")
      integer(c_int), value, intent(in) :: grid
      real(c_double), intent(out) :: z(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_z_c

    ! Get the number of nodes in an unstructured grid.
    module function wrf_hydro_grid_node_count_c(grid, count) result(bmi_status) &
         bind(c, name="get_grid_node_count")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_node_count_c

    ! Get the number of edges in an unstructured grid.
    module function wrf_hydro_grid_edge_count_c(grid, count) result(bmi_status) &
         bind(c, name="get_grid_edge_count")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_edge_count_c

    ! Get the number of faces in an unstructured grid.
    module function wrf_hydro_grid_face_count_c(grid, count) result(bmi_status) &
         bind(c, name="get_grid_face_count")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: count
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_face_count_c

    ! Get the edge-node connectivity: 2 values per edge.
    module function wrf_hydro_grid_edge_nodes_c(grid, edge_nodes) result(bmi_status) &
         bind(c, name="get_grid_edge_nodes")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: edge_nodes(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_edge_nodes_c

    ! Get the face-edge connectivity: a value per node of each face.
    module function wrf_hydro_grid_face_edges_c(grid, face_edges) result(bmi_status) &
         bind(c, name="get_grid_face_edges")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: face_edges(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_face_edges_c

    ! Get the face-node connectivity: a value per node of each face.
    module function wrf_hydro_grid_face_nodes_c(grid, face_nodes) result(bmi_status) &
         bind(c, name="get_grid_face_nodes")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: face_nodes(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_face_nodes_c

    ! Get the number of nodes for each face: a value per face.
    module function wrf_hydro_grid_nodes_per_face_c(grid, nodes_per_face) result(bmi_status) &
         bind(c, name="get_grid_nodes_per_face")
      integer(c_int), value, intent(in) :: grid
      integer(c_int), intent(out) :: nodes_per_face(*)
      integer(c_int) :: bmi_status
    end function wrf_hydro_grid_nodes_per_face_c

  end interface
end module bmi_wrf_hydro_nwm_bind_c_mod
