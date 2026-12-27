submodule (bmi_wrf_hydro_nwm_bind_c_mod) bmi_wrf_hydro_nwm_smod
  ! Each function reads its arguments from C, calls the Fortran BMI, and
  ! writes its results back for C. The Fortran BMI checks everything it can:
  ! names, grid ids, types, indices, and the sizes of the arrays. A C array
  ! has no size, so here each function works out how many values the result
  ! has, and gives the Fortran BMI that many of the caller's array.
  use, intrinsic :: iso_c_binding, only: c_null_char, c_null_ptr, c_loc, &
       c_f_pointer, c_associated
  use bmi_wrf_hydro_nwm_registry, only: warn, str
  implicit none

  ! where a buffer of no values points (see c_values)
  integer(c_int), target :: no_ints(0)
  real(c_float), target :: no_floats(0)
  real(c_double), target :: no_doubles(0)

contains

  ! ------------------------------------------------------------------
  ! Initialize, run, finalize
  ! ------------------------------------------------------------------

  ! Perform startup tasks for the model. config_file is the run directory, or
  ! a file in it (see initialize in bmi_wrf_hydro_nwm.f90).
  module procedure wrf_hydro_initialize_c
    character(len=4096) :: f_config_file
    integer :: n
    call c_to_f_str(config_file, f_config_file, n)
    if (n == len(f_config_file)) then
       call warn("initialize: config_file is longer than " // str(len(f_config_file) - 1) // &
            " characters")
       bmi_status = BMI_FAILURE
       return
    end if
    bmi_status = wrf_hydro%initialize(f_config_file(1:n))
  end procedure ! wrf_hydro_initialize_c

  ! Advance the model one time step.
  module procedure wrf_hydro_update_c
    bmi_status = wrf_hydro%update()
  end procedure ! wrf_hydro_update_c

  ! Advance the model until the given time.
  module procedure wrf_hydro_update_until_c
    bmi_status = wrf_hydro%update_until(time)
  end procedure ! wrf_hydro_update_until_c

  ! Perform teardown tasks for the model.
  module procedure wrf_hydro_finalize_c
    bmi_status = wrf_hydro%finalize()
  end procedure ! wrf_hydro_finalize_c

  ! ------------------------------------------------------------------
  ! Exchange items
  ! ------------------------------------------------------------------

  ! Get the name of the model.
  module procedure wrf_hydro_component_name_c
    character(len=BMI_MAX_COMPONENT_NAME), pointer :: model_name
    bmi_status = wrf_hydro%get_component_name(model_name)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(model_name, name, BMI_MAX_COMPONENT_NAME)
  end procedure ! wrf_hydro_component_name_c

  ! Count a model's input variables.
  module procedure wrf_hydro_input_item_count_c
    bmi_status = wrf_hydro%get_input_item_count(count)
  end procedure ! wrf_hydro_input_item_count_c

  ! Count a model's output variables.
  module procedure wrf_hydro_output_item_count_c
    bmi_status = wrf_hydro%get_output_item_count(count)
  end procedure ! wrf_hydro_output_item_count_c

  ! List a model's input variables, into get_input_item_count buffers of
  ! BMI_MAX_VAR_NAME bytes.
  module procedure wrf_hydro_input_var_names_c
    character(len=BMI_MAX_VAR_NAME), pointer :: f_names(:)
    bmi_status = wrf_hydro%get_input_var_names(f_names)
    if (bmi_status == BMI_SUCCESS) bmi_status = names_to_c(f_names, names, "get_input_var_names")
  end procedure ! wrf_hydro_input_var_names_c

  ! List a model's output variables, into get_output_item_count buffers of
  ! BMI_MAX_VAR_NAME bytes.
  module procedure wrf_hydro_output_var_names_c
    character(len=BMI_MAX_VAR_NAME), pointer :: f_names(:)
    bmi_status = wrf_hydro%get_output_var_names(f_names)
    if (bmi_status == BMI_SUCCESS) bmi_status = names_to_c(f_names, names, "get_output_var_names")
  end procedure ! wrf_hydro_output_var_names_c

  ! ------------------------------------------------------------------
  ! Variable information
  ! ------------------------------------------------------------------

  ! Get the grid identifier for the given variable.
  module procedure wrf_hydro_var_grid_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_grid(var_name(1:n), grid)
  end procedure ! wrf_hydro_var_grid_c

  ! Get the data type of the given variable, as C names it.
  module procedure wrf_hydro_var_type_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_TYPE_NAME) :: f_type
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_type(var_name(1:n), f_type)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(c_type_name(f_type), type, BMI_MAX_TYPE_NAME)
  end procedure ! wrf_hydro_var_type_c

  ! Get the units of the given variable.
  module procedure wrf_hydro_var_units_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_UNITS_NAME) :: var_units
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_units(var_name(1:n), var_units)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(var_units, units, BMI_MAX_UNITS_NAME)
  end procedure ! wrf_hydro_var_units_c

  ! Get memory use per array element, in bytes.
  module procedure wrf_hydro_var_itemsize_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_itemsize(var_name(1:n), size)
  end procedure ! wrf_hydro_var_itemsize_c

  ! Get size of the given variable, in bytes.
  module procedure wrf_hydro_var_nbytes_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_nbytes(var_name(1:n), nbytes)
  end procedure ! wrf_hydro_var_nbytes_c

  ! Describe where a variable is located: node, edge, or face.
  module procedure wrf_hydro_var_location_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_LOCATION_NAME) :: var_location
    integer :: n
    call c_to_f_str(name, var_name, n)
    bmi_status = wrf_hydro%get_var_location(var_name(1:n), var_location)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(var_location, location, BMI_MAX_LOCATION_NAME)
  end procedure ! wrf_hydro_var_location_c

  ! ------------------------------------------------------------------
  ! Time information
  ! ------------------------------------------------------------------

  ! Current time of the model.
  module procedure wrf_hydro_current_time_c
    bmi_status = wrf_hydro%get_current_time(time)
  end procedure ! wrf_hydro_current_time_c

  ! Start time of the model.
  module procedure wrf_hydro_start_time_c
    bmi_status = wrf_hydro%get_start_time(time)
  end procedure ! wrf_hydro_start_time_c

  ! End time of the model.
  module procedure wrf_hydro_end_time_c
    bmi_status = wrf_hydro%get_end_time(time)
  end procedure ! wrf_hydro_end_time_c

  ! Time units of the model.
  module procedure wrf_hydro_time_units_c
    character(len=BMI_MAX_UNITS_NAME) :: units_name
    bmi_status = wrf_hydro%get_time_units(units_name)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(units_name, units, BMI_MAX_UNITS_NAME)
  end procedure ! wrf_hydro_time_units_c

  ! Time step of the model.
  module procedure wrf_hydro_time_step_c
    bmi_status = wrf_hydro%get_time_step(time_step)
  end procedure ! wrf_hydro_time_step_c

  ! ------------------------------------------------------------------
  ! Getters and setters, for values of the variable's type. Each finds the
  ! type, points a Fortran array of that type at the caller's values
  ! (c_values), and calls the Fortran BMI's function for the type.
  ! ------------------------------------------------------------------

  ! Get a copy of values (flattened!) of the given variable: a value per
  ! node of its grid.
  module procedure wrf_hydro_get_value_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_TYPE_NAME) :: f_type
    integer(c_int), pointer :: ip(:)
    real(c_float), pointer :: rp(:)
    real(c_double), pointer :: dp(:)
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_var_type(var_name(1:n_chars), f_type)
    if (bmi_status == BMI_SUCCESS) bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) bmi_status = c_values(dest, f_type, n, "get_value", ip, rp, dp)
    if (bmi_status /= BMI_SUCCESS) return
    select case (f_type)
    case ("integer")
       bmi_status = wrf_hydro%get_value_int(var_name(1:n_chars), ip)
    case ("real")
       bmi_status = wrf_hydro%get_value_float(var_name(1:n_chars), rp)
    case ("double precision")
       bmi_status = wrf_hydro%get_value_double(var_name(1:n_chars), dp)
    end select
  end procedure ! wrf_hydro_get_value_c

  ! Get a reference to the given variable: the address of its first value,
  ! valid until finalize, or NULL for a variable without values.
  module procedure wrf_hydro_get_value_ptr_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_TYPE_NAME) :: f_type
    integer :: n_chars
    dest_ptr = c_null_ptr
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_var_type(var_name(1:n_chars), f_type)
    if (bmi_status /= BMI_SUCCESS) return
    select case (f_type)
    case ("integer")
       bmi_status = wrf_hydro_get_ptr_int_c(name, dest_ptr)
    case ("real")
       bmi_status = wrf_hydro_get_ptr_float_c(name, dest_ptr)
    case ("double precision")
       bmi_status = wrf_hydro_get_ptr_double_c(name, dest_ptr)
    end select
  end procedure ! wrf_hydro_get_value_ptr_c

  ! Get count values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_get_value_at_indices_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_TYPE_NAME) :: f_type
    integer(c_int), pointer :: ip(:)
    real(c_float), pointer :: rp(:)
    real(c_double), pointer :: dp(:)
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_var_type(var_name(1:n_chars), f_type)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "get_value_at_indices")
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = c_values(dest, f_type, count, "get_value_at_indices", ip, rp, dp)
    if (bmi_status /= BMI_SUCCESS) return
    select case (f_type)
    case ("integer")
       bmi_status = wrf_hydro%get_value_at_indices_int(var_name(1:n_chars), ip, inds(1:count) + 1)
    case ("real")
       bmi_status = wrf_hydro%get_value_at_indices_float(var_name(1:n_chars), rp, inds(1:count) + 1)
    case ("double precision")
       bmi_status = wrf_hydro%get_value_at_indices_double(var_name(1:n_chars), dp, inds(1:count) + 1)
    end select
  end procedure ! wrf_hydro_get_value_at_indices_c

  ! Set new values for a model variable: a value per node of its grid.
  module procedure wrf_hydro_set_value_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_TYPE_NAME) :: f_type
    integer(c_int), pointer :: ip(:)
    real(c_float), pointer :: rp(:)
    real(c_double), pointer :: dp(:)
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_var_type(var_name(1:n_chars), f_type)
    if (bmi_status == BMI_SUCCESS) bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) bmi_status = c_values(src, f_type, n, "set_value", ip, rp, dp)
    if (bmi_status /= BMI_SUCCESS) return
    select case (f_type)
    case ("integer")
       bmi_status = wrf_hydro%set_value_int(var_name(1:n_chars), ip)
    case ("real")
       bmi_status = wrf_hydro%set_value_float(var_name(1:n_chars), rp)
    case ("double precision")
       bmi_status = wrf_hydro%set_value_double(var_name(1:n_chars), dp)
    end select
  end procedure ! wrf_hydro_set_value_c

  ! Set count values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_set_value_at_indices_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    character(len=BMI_MAX_TYPE_NAME) :: f_type
    integer(c_int), pointer :: ip(:)
    real(c_float), pointer :: rp(:)
    real(c_double), pointer :: dp(:)
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_var_type(var_name(1:n_chars), f_type)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "set_value_at_indices")
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = c_values(src, f_type, count, "set_value_at_indices", ip, rp, dp)
    if (bmi_status /= BMI_SUCCESS) return
    select case (f_type)
    case ("integer")
       bmi_status = wrf_hydro%set_value_at_indices_int(var_name(1:n_chars), inds(1:count) + 1, ip)
    case ("real")
       bmi_status = wrf_hydro%set_value_at_indices_float(var_name(1:n_chars), inds(1:count) + 1, rp)
    case ("double precision")
       bmi_status = wrf_hydro%set_value_at_indices_double(var_name(1:n_chars), inds(1:count) + 1, dp)
    end select
  end procedure ! wrf_hydro_set_value_at_indices_c

  ! ------------------------------------------------------------------
  ! Getters and setters for one type
  ! ------------------------------------------------------------------

  ! Get a copy of values (flattened!) of the given integer variable.
  module procedure wrf_hydro_get_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_value_int(var_name(1:n_chars), dest(1:n))
  end procedure ! wrf_hydro_get_int_c

  ! Get a copy of values (flattened!) of the given real variable.
  module procedure wrf_hydro_get_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_value_float(var_name(1:n_chars), dest(1:n))
  end procedure ! wrf_hydro_get_float_c

  ! Get a copy of values (flattened!) of the given double variable.
  module procedure wrf_hydro_get_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_value_double(var_name(1:n_chars), dest(1:n))
  end procedure ! wrf_hydro_get_double_c

  ! Get a reference to the given integer variable.
  module procedure wrf_hydro_get_ptr_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer(c_int), pointer :: f_ptr(:)
    integer :: n_chars
    dest_ptr = c_null_ptr
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_value_ptr_int(var_name(1:n_chars), f_ptr)
    if (bmi_status /= BMI_SUCCESS) return
    if (.not. is_contiguous(f_ptr)) then
       bmi_status = not_contiguous(var_name(1:n_chars))
    else if (size(f_ptr) > 0) then
       dest_ptr = c_loc(f_ptr(1))
    end if
  end procedure ! wrf_hydro_get_ptr_int_c

  ! Get a reference to the given real variable.
  module procedure wrf_hydro_get_ptr_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    real(c_float), pointer :: f_ptr(:)
    integer :: n_chars
    dest_ptr = c_null_ptr
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_value_ptr_float(var_name(1:n_chars), f_ptr)
    if (bmi_status /= BMI_SUCCESS) return
    if (.not. is_contiguous(f_ptr)) then
       bmi_status = not_contiguous(var_name(1:n_chars))
    else if (size(f_ptr) > 0) then
       dest_ptr = c_loc(f_ptr(1))
    end if
  end procedure ! wrf_hydro_get_ptr_float_c

  ! Get a reference to the given double variable.
  module procedure wrf_hydro_get_ptr_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    real(c_double), pointer :: f_ptr(:)
    integer :: n_chars
    dest_ptr = c_null_ptr
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = wrf_hydro%get_value_ptr_double(var_name(1:n_chars), f_ptr)
    if (bmi_status /= BMI_SUCCESS) return
    if (.not. is_contiguous(f_ptr)) then
       bmi_status = not_contiguous(var_name(1:n_chars))
    else if (size(f_ptr) > 0) then
       dest_ptr = c_loc(f_ptr(1))
    end if
  end procedure ! wrf_hydro_get_ptr_double_c

  ! Get integer values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_get_at_indices_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "get_value_at_indices")
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_value_at_indices_int( &
         var_name(1:n_chars), dest(1:count), inds(1:count) + 1)
  end procedure ! wrf_hydro_get_at_indices_int_c

  ! Get real values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_get_at_indices_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "get_value_at_indices")
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_value_at_indices_float( &
         var_name(1:n_chars), dest(1:count), inds(1:count) + 1)
  end procedure ! wrf_hydro_get_at_indices_float_c

  ! Get double values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_get_at_indices_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "get_value_at_indices")
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_value_at_indices_double( &
         var_name(1:n_chars), dest(1:count), inds(1:count) + 1)
  end procedure ! wrf_hydro_get_at_indices_double_c

  ! Set new values for an integer model variable.
  module procedure wrf_hydro_set_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%set_value_int(var_name(1:n_chars), src(1:n))
  end procedure ! wrf_hydro_set_int_c

  ! Set new values for a real model variable.
  module procedure wrf_hydro_set_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%set_value_float(var_name(1:n_chars), src(1:n))
  end procedure ! wrf_hydro_set_float_c

  ! Set new values for a double model variable.
  module procedure wrf_hydro_set_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars, n
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = var_size(var_name(1:n_chars), n)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%set_value_double(var_name(1:n_chars), src(1:n))
  end procedure ! wrf_hydro_set_double_c

  ! Set integer values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_set_at_indices_int_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "set_value_at_indices")
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%set_value_at_indices_int( &
         var_name(1:n_chars), inds(1:count) + 1, src(1:count))
  end procedure ! wrf_hydro_set_at_indices_int_c

  ! Set real values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_set_at_indices_float_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "set_value_at_indices")
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%set_value_at_indices_float( &
         var_name(1:n_chars), inds(1:count) + 1, src(1:count))
  end procedure ! wrf_hydro_set_at_indices_float_c

  ! Set double values at particular (one-dimensional, 0-based) indices.
  module procedure wrf_hydro_set_at_indices_double_c
    character(len=BMI_MAX_VAR_NAME) :: var_name
    integer :: n_chars
    call c_to_f_str(name, var_name, n_chars)
    bmi_status = check_c_indices(var_name(1:n_chars), inds, count, "set_value_at_indices")
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%set_value_at_indices_double( &
         var_name(1:n_chars), inds(1:count) + 1, src(1:count))
  end procedure ! wrf_hydro_set_at_indices_double_c

  ! ------------------------------------------------------------------
  ! Grid information. A function that cannot tell the size of its result,
  ! because the grid does not exist or the function does not apply to it,
  ! writes nothing. Otherwise the Fortran BMI writes the result, or -1s.
  ! ------------------------------------------------------------------

  ! Get number of dimensions of the computational grid.
  module procedure wrf_hydro_grid_rank_c
    bmi_status = wrf_hydro%get_grid_rank(grid, rank)
  end procedure ! wrf_hydro_grid_rank_c

  ! Get the total number of elements in the computational grid.
  module procedure wrf_hydro_grid_size_c
    bmi_status = wrf_hydro%get_grid_size(grid, size)
  end procedure ! wrf_hydro_grid_size_c

  ! Get the grid type as a string.
  module procedure wrf_hydro_grid_type_c
    character(len=BMI_MAX_TYPE_NAME) :: grid_type
    bmi_status = wrf_hydro%get_grid_type(grid, grid_type)
    if (bmi_status == BMI_SUCCESS) call f_to_c_str(grid_type, type, BMI_MAX_TYPE_NAME)
  end procedure ! wrf_hydro_grid_type_c

  ! Get the dimensions of the computational grid: get_grid_rank values.
  module procedure wrf_hydro_grid_shape_c
    integer :: rank
    bmi_status = wrf_hydro%get_grid_rank(grid, rank)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_shape(grid, shape(1:rank))
  end procedure ! wrf_hydro_grid_shape_c

  ! Get distance between nodes of the computational grid: get_grid_rank
  ! values.
  module procedure wrf_hydro_grid_spacing_c
    integer :: rank
    bmi_status = wrf_hydro%get_grid_rank(grid, rank)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_spacing(grid, spacing(1:rank))
  end procedure ! wrf_hydro_grid_spacing_c

  ! Get coordinates of the origin of the computational grid: get_grid_rank
  ! values.
  module procedure wrf_hydro_grid_origin_c
    integer :: rank
    bmi_status = wrf_hydro%get_grid_rank(grid, rank)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_origin(grid, origin(1:rank))
  end procedure ! wrf_hydro_grid_origin_c

  ! Get the x-coordinates of the nodes of a computational grid: a value per
  ! column of a rectilinear grid, per node of other grids.
  module procedure wrf_hydro_grid_x_c
    integer :: n
    bmi_status = coordinate_count(grid, 1, n)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_x(grid, x(1:n))
  end procedure ! wrf_hydro_grid_x_c

  ! Get the y-coordinates of the nodes of a computational grid: a value per
  ! row of a rectilinear grid, per node of other grids.
  module procedure wrf_hydro_grid_y_c
    integer :: n
    bmi_status = coordinate_count(grid, 2, n)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_y(grid, y(1:n))
  end procedure ! wrf_hydro_grid_y_c

  ! Get the z-coordinates of the nodes of a computational grid: a value per
  ! layer of a rectilinear grid, per node of other grids, and none for a
  ! grid of rank 1 or 2.
  module procedure wrf_hydro_grid_z_c
    integer :: n
    bmi_status = coordinate_count(grid, 3, n)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_z(grid, z(1:n))
  end procedure ! wrf_hydro_grid_z_c

  ! Get the number of nodes in an unstructured grid.
  module procedure wrf_hydro_grid_node_count_c
    bmi_status = wrf_hydro%get_grid_node_count(grid, count)
  end procedure ! wrf_hydro_grid_node_count_c

  ! Get the number of edges in an unstructured grid.
  module procedure wrf_hydro_grid_edge_count_c
    bmi_status = wrf_hydro%get_grid_edge_count(grid, count)
  end procedure ! wrf_hydro_grid_edge_count_c

  ! Get the number of faces in an unstructured grid.
  module procedure wrf_hydro_grid_face_count_c
    bmi_status = wrf_hydro%get_grid_face_count(grid, count)
  end procedure ! wrf_hydro_grid_face_count_c

  ! Get the edge-node connectivity: 2 values per edge.
  module procedure wrf_hydro_grid_edge_nodes_c
    integer :: n_edges
    bmi_status = wrf_hydro%get_grid_edge_count(grid, n_edges)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_grid_edge_nodes(grid, edge_nodes(1:2 * n_edges))
  end procedure ! wrf_hydro_grid_edge_nodes_c

  ! Get the face-edge connectivity: the sum of get_grid_nodes_per_face
  ! values.
  module procedure wrf_hydro_grid_face_edges_c
    integer :: n
    bmi_status = face_connectivity_count(grid, n)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_face_edges(grid, face_edges(1:n))
  end procedure ! wrf_hydro_grid_face_edges_c

  ! Get the face-node connectivity: the sum of get_grid_nodes_per_face
  ! values.
  module procedure wrf_hydro_grid_face_nodes_c
    integer :: n
    bmi_status = face_connectivity_count(grid, n)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_face_nodes(grid, face_nodes(1:n))
  end procedure ! wrf_hydro_grid_face_nodes_c

  ! Get the number of nodes for each face: a value per face.
  module procedure wrf_hydro_grid_nodes_per_face_c
    integer :: n_faces
    bmi_status = wrf_hydro%get_grid_face_count(grid, n_faces)
    if (bmi_status == BMI_SUCCESS) &
         bmi_status = wrf_hydro%get_grid_nodes_per_face(grid, nodes_per_face(1:n_faces))
  end procedure ! wrf_hydro_grid_nodes_per_face_c


  ! ------------------------------------
  ! Non-BMI procedures
  ! ------------------------------------

  ! The number of values of a variable: the size of its grid
  integer function var_size(var_name, n) result(bmi_status)
    character(len=*), intent(in) :: var_name
    integer, intent(out) :: n
    integer :: grid
    n = 0
    bmi_status = wrf_hydro%get_var_grid(var_name, grid)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_size(grid, n)
  end function var_size

  ! The number of coordinates of a grid's nodes along dimension dim: x (1),
  ! y (2) or z (3). A rectilinear grid has one per column, row or layer,
  ! from get_grid_shape, which lists the dimensions slowest first. Other
  ! grids have one per node. A grid has none past its rank.
  integer function coordinate_count(grid, dim, n) result(bmi_status)
    integer, intent(in) :: grid, dim
    integer, intent(out) :: n
    character(len=BMI_MAX_TYPE_NAME) :: grid_type
    integer, allocatable :: grid_shape(:)
    integer :: rank
    n = 0
    bmi_status = wrf_hydro%get_grid_rank(grid, rank)
    if (bmi_status == BMI_SUCCESS) bmi_status = wrf_hydro%get_grid_type(grid, grid_type)
    if (bmi_status /= BMI_SUCCESS .or. dim > rank) return
    select case (grid_type)
    case ("uniform_rectilinear", "rectilinear")
       allocate(grid_shape(rank))
       bmi_status = wrf_hydro%get_grid_shape(grid, grid_shape)
       if (bmi_status == BMI_SUCCESS) n = grid_shape(rank - dim + 1)
    case default
       bmi_status = wrf_hydro%get_grid_node_count(grid, n)
    end select
  end function coordinate_count

  ! The number of values of get_grid_face_edges and get_grid_face_nodes: the
  ! sum of get_grid_nodes_per_face
  integer function face_connectivity_count(grid, n) result(bmi_status)
    integer, intent(in) :: grid
    integer, intent(out) :: n
    integer, allocatable :: nodes_per_face(:)
    integer :: n_faces
    n = 0
    bmi_status = wrf_hydro%get_grid_face_count(grid, n_faces)
    if (bmi_status /= BMI_SUCCESS) return
    allocate(nodes_per_face(n_faces))
    bmi_status = wrf_hydro%get_grid_nodes_per_face(grid, nodes_per_face)
    if (bmi_status == BMI_SUCCESS) n = sum(nodes_per_face)
  end function face_connectivity_count

  ! BMI_SUCCESS for count 0-based indices into a variable, each from 0 to its
  ! number of values - 1. The Fortran BMI checks them again, 1-based; they
  ! are checked here too so that a warning gives the range the caller uses.
  integer function check_c_indices(var_name, inds, count, caller) result(bmi_status)
    character(len=*), intent(in) :: var_name, caller
    integer(c_int), intent(in) :: inds(*)
    integer(c_int), intent(in) :: count
    integer :: n
    bmi_status = BMI_FAILURE
    if (count < 0) then
       call warn(caller // ": count is " // str(int(count)) // ", which is negative")
       return
    end if
    bmi_status = var_size(var_name, n)
    if (bmi_status /= BMI_SUCCESS) return
    if (any(inds(1:count) < 0 .or. inds(1:count) >= n)) then
       call warn(caller // ": variable " // var_name // ": an index is outside 0 to " // str(n - 1))
       bmi_status = BMI_FAILURE
    end if
  end function check_c_indices

  ! Point a Fortran array at n values, of the Fortran type f_type, at the C
  ! address. The pointer for that type is set, the others are nullified. An
  ! address that is NULL fails, unless n is 0.
  integer function c_values(address, f_type, n, caller, ip, rp, dp) result(bmi_status)
    type(c_ptr), intent(in) :: address
    character(len=*), intent(in) :: f_type, caller
    integer, intent(in) :: n
    integer(c_int), pointer, intent(out) :: ip(:)
    real(c_float), pointer, intent(out) :: rp(:)
    real(c_double), pointer, intent(out) :: dp(:)
    ip => null()
    rp => null()
    dp => null()
    bmi_status = BMI_FAILURE
    if (n > 0 .and. .not. c_associated(address)) then
       call warn(caller // ": the array of values is NULL")
       return
    end if
    select case (f_type)
    case ("integer")
       ip => no_ints
       if (n > 0) call c_f_pointer(address, ip, [n])
    case ("real")
       rp => no_floats
       if (n > 0) call c_f_pointer(address, rp, [n])
    case ("double precision")
       dp => no_doubles
       if (n > 0) call c_f_pointer(address, dp, [n])
    case default
       call warn(caller // ": no C type for the type " // trim(f_type))
       return
    end select
    bmi_status = BMI_SUCCESS
  end function c_values

  ! BMI_FAILURE, with a warning, for a variable C cannot point at
  integer function not_contiguous(var_name) result(bmi_status)
    character(len=*), intent(in) :: var_name
    call warn("get_value_ptr: the values of " // var_name // " are not contiguous in memory")
    bmi_status = BMI_FAILURE
  end function not_contiguous

  ! The name C gives a Fortran type of the BMI
  function c_type_name(f_type) result(c_type)
    character(len=*), intent(in) :: f_type
    character(len=:), allocatable :: c_type
    select case (f_type)
    case ("integer")
       c_type = "int"
    case ("real")
       c_type = "float"
    case ("double precision")
       c_type = "double"
    case default
       c_type = trim(f_type)
    end select
  end function c_type_name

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

  ! Copy names into the C buffers of BMI_MAX_VAR_NAME bytes that the array
  ! of pointers at c_names points to, one name each. Writes nothing, and
  ! fails, if a pointer is NULL.
  integer function names_to_c(f_names, c_names, caller) result(bmi_status)
    character(len=*), intent(in) :: f_names(:)
    type(c_ptr), intent(in) :: c_names
    character(len=*), intent(in) :: caller
    type(c_ptr), pointer :: buffers(:)
    character(c_char), pointer :: buffer(:)
    integer :: i
    bmi_status = BMI_SUCCESS
    if (size(f_names) == 0) return
    bmi_status = BMI_FAILURE
    if (.not. c_associated(c_names)) then
       call warn(caller // ": names is NULL")
       return
    end if
    call c_f_pointer(c_names, buffers, [size(f_names)])
    do i = 1, size(f_names)
       if (.not. c_associated(buffers(i))) then
          call warn(caller // ": names[" // str(i - 1) // "] is NULL")
          return
       end if
    end do
    do i = 1, size(f_names)
       call c_f_pointer(buffers(i), buffer, [BMI_MAX_VAR_NAME])
       call f_to_c_str(f_names(i), buffer, BMI_MAX_VAR_NAME)
    end do
    bmi_status = BMI_SUCCESS
  end function names_to_c

end submodule bmi_wrf_hydro_nwm_smod
