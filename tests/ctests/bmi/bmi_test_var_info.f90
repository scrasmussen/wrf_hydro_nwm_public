! BMI ctests: variable metadata (type, units, sizes, location, grid).
! usage: bmi_test_var_info <check> [<variable> [<expected units>]]
!   type <var>             the type is integer, real or double precision
!   units <var> <units>    the units equal <units>; "-" accepts any value
!                          except an empty string or "error"
!   sizes <var>            itemsize matches the type, nbytes = itemsize * size
!   grid <var>             the variable's grid is complete and consistent
!   location               every exposed variable has a node/edge/face location
!   not_registered <var>   the variable is unknown to the BMI (get_var_grid fails)
!   grid_ids               the grid ids of decision D2 in PLAN.md: the land
!                          variables share grid 0, streamflow is on grid 3,
!                          and the run has no grids 1, 2, 4 or 5
!   alias <old> <new>      <old> is a deprecated name of <new>: same metadata,
!                          but listed as neither an input nor an output
program bmi_test_var_info
  use bmif_2_0, only: BMI_MAX_TYPE_NAME, BMI_MAX_UNITS_NAME, BMI_MAX_VAR_NAME
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  character(len=:), allocatable :: var

  call start_test()
  call initialize_model(m)
  select case (check_name)
  case ("type")
     var = test_arg(1)
     call check_type()
  case ("units")
     var = test_arg(1)
     call check_units(test_arg(2))
  case ("sizes")
     var = test_arg(1)
     call check_sizes()
  case ("grid")
     var = test_arg(1)
     call check_grid()
  case ("location")
     call check_location()
  case ("not_registered")
     var = test_arg(1)
     call check_not_registered()
  case ("grid_ids")
     call check_grid_ids()
  case ("alias")
     var = test_arg(1)
     call check_alias(test_arg(2))
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  function var_type() result(vtype)
    character(len=BMI_MAX_TYPE_NAME) :: vtype
    vtype = "(not set)"
    call assert_success(m%get_var_type(var, vtype), "get_var_type('" // var // "')")
    call assert_true(in_list(vtype, [character(len=16) :: "integer", "real", "double precision"]), &
         "get_var_type('" // var // "') = '" // trim(vtype) // &
         "', expected integer, real or double precision")
  end function var_type

  subroutine check_type()
    character(len=BMI_MAX_TYPE_NAME) :: vtype
    vtype = var_type()
    call test_note(var // " has type " // trim(vtype))
  end subroutine check_type

  subroutine check_units(expected)
    character(len=*), intent(in) :: expected
    character(len=BMI_MAX_UNITS_NAME) :: units
    units = "(not set)"
    call assert_success(m%get_var_units(var, units), "get_var_units('" // var // "')")
    if (expected == "-") then
       call assert_true(len_trim(units) > 0 .and. trim(units) /= "error", &
            "get_var_units('" // var // "') = '" // trim(units) // "', expected real units")
    else
       call assert_equal(units, expected, "get_var_units('" // var // "')")
    end if
  end subroutine check_units

  subroutine check_sizes()
    character(len=BMI_MAX_TYPE_NAME) :: vtype
    integer :: itemsize, nbytes, grid, n, expected_itemsize
    vtype = var_type()
    select case (trim(vtype))
    case ("integer")
       expected_itemsize = storage_size(1) / 8
    case ("real")
       expected_itemsize = storage_size(1.0) / 8
    case default
       expected_itemsize = storage_size(1d0) / 8
    end select
    call assert_success(m%get_var_itemsize(var, itemsize), "get_var_itemsize('" // var // "')")
    call assert_equal(itemsize, expected_itemsize, "get_var_itemsize('" // var // "')")
    call assert_success(m%get_var_grid(var, grid), "get_var_grid('" // var // "')")
    call assert_success(m%get_grid_size(grid, n), "get_grid_size(" // to_str(grid) // ")")
    call assert_success(m%get_var_nbytes(var, nbytes), "get_var_nbytes('" // var // "')")
    call assert_equal(nbytes, itemsize * n, "get_var_nbytes('" // var // "') vs. itemsize * grid size")
  end subroutine check_sizes

  ! the grid has a valid type, a rank, a positive size and, for structured
  ! grids, a shape whose product is the size
  subroutine check_grid()
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    integer :: grid, rank, n
    integer, allocatable :: grid_shape(:)
    call assert_success(m%get_var_grid(var, grid), "get_var_grid('" // var // "')")
    gtype = "(not set)"
    call assert_success(m%get_grid_type(grid, gtype), "get_grid_type(" // to_str(grid) // ")")
    call assert_true(in_list(gtype, VALID_GRID_TYPES), "grid type '" // trim(gtype) // &
         "' is not a BMI grid type")
    call assert_success(m%get_grid_rank(grid, rank), "get_grid_rank(" // to_str(grid) // ")")
    if (trim(gtype) == "scalar") then
       call assert_equal(rank, 0, "rank of a scalar grid")
    else
       call assert_true(rank >= 1, "get_grid_rank(" // to_str(grid) // ") = " // to_str(rank))
    end if
    call assert_success(m%get_grid_size(grid, n), "get_grid_size(" // to_str(grid) // ")")
    call assert_true(n > 0, "get_grid_size(" // to_str(grid) // ") = " // to_str(n))
    call test_note(var // ": grid " // to_str(grid) // ", " // trim(gtype) // ", rank " // &
         to_str(rank) // ", size " // to_str(n))
    if (in_list(gtype, [character(len=24) :: "uniform_rectilinear", "rectilinear", &
         "structured_quadrilateral"])) then
       allocate(grid_shape(rank))
       call assert_success(m%get_grid_shape(grid, grid_shape), "get_grid_shape(" // to_str(grid) // ")")
       call assert_equal(size(grid_shape), rank, "number of values from get_grid_shape")
       call assert_equal(product(grid_shape), n, "product of the grid shape [" // to_str(grid_shape) // &
            "] vs. grid size")
    end if
  end subroutine check_grid

  subroutine check_location()
    character(len=BMI_MAX_TYPE_NAME) :: location
    integer :: i
    do i = 1, size(EXPOSED_VARS)
       location = "(not set)"
       call assert_success(m%get_var_location(trim(EXPOSED_VARS(i)), location), &
            "get_var_location('" // trim(EXPOSED_VARS(i)) // "')")
       call assert_true(in_list(location, [character(len=4) :: "node", "edge", "face"]), &
            "get_var_location('" // trim(EXPOSED_VARS(i)) // "') = '" // trim(location) // &
            "', expected node, edge or face")
    end do
  end subroutine check_location

  ! a variable whose array does not exist in this configuration
  subroutine check_not_registered()
    integer :: grid
    call assert_failure(m%get_var_grid(var, grid), "get_var_grid('" // var // "')")
  end subroutine check_not_registered

  subroutine check_grid_ids()
    character(len=8), parameter :: LAND_VARS(4) = [character(len=8) :: "IVGTYP", "ISLTYP", "soldrain", "moddrain"]
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    integer :: i, grid
    do i = 1, size(LAND_VARS)
       call assert_success(m%get_var_grid(trim(LAND_VARS(i)), grid), "get_var_grid('" // trim(LAND_VARS(i)) // "')")
       call assert_equal(grid, 0, "get_var_grid('" // trim(LAND_VARS(i)) // "'), the land grid")
    end do
    call assert_success(m%get_var_grid("streamflow", grid), "get_var_grid('streamflow')")
    call assert_equal(grid, 3, "get_var_grid('streamflow'), the channel network")
    do grid = 1, 5
       if (grid == 3) cycle
       call assert_failure(m%get_grid_type(grid, gtype), "get_grid_type(" // to_str(grid) // &
            "), a grid without variables in this run")
    end do
  end subroutine check_grid_ids

  ! the same grid, type, units, location and sizes as the new name, and not listed
  subroutine check_alias(new)
    character(len=*), intent(in) :: new
    character(len=BMI_MAX_TYPE_NAME) :: old_text, new_text
    character(len=BMI_MAX_UNITS_NAME) :: old_units, new_units
    character(len=BMI_MAX_VAR_NAME), pointer :: names(:)
    integer :: old_value, new_value
    call assert_success(m%get_var_grid(var, old_value), "get_var_grid('" // var // "')")
    call assert_success(m%get_var_grid(new, new_value), "get_var_grid('" // new // "')")
    call assert_equal(old_value, new_value, "grid of '" // var // "' vs. '" // new // "'")
    call assert_success(m%get_var_type(var, old_text), "get_var_type('" // var // "')")
    call assert_success(m%get_var_type(new, new_text), "get_var_type('" // new // "')")
    call assert_equal(old_text, new_text, "type of '" // var // "' vs. '" // new // "'")
    call assert_success(m%get_var_units(var, old_units), "get_var_units('" // var // "')")
    call assert_success(m%get_var_units(new, new_units), "get_var_units('" // new // "')")
    call assert_equal(old_units, new_units, "units of '" // var // "' vs. '" // new // "'")
    call assert_success(m%get_var_location(var, old_text), "get_var_location('" // var // "')")
    call assert_success(m%get_var_location(new, new_text), "get_var_location('" // new // "')")
    call assert_equal(old_text, new_text, "location of '" // var // "' vs. '" // new // "'")
    call assert_success(m%get_var_nbytes(var, old_value), "get_var_nbytes('" // var // "')")
    call assert_success(m%get_var_nbytes(new, new_value), "get_var_nbytes('" // new // "')")
    call assert_equal(old_value, new_value, "bytes of '" // var // "' vs. '" // new // "'")
    names => null()
    call assert_success(m%get_input_var_names(names), "get_input_var_names")
    call assert_true(.not. in_list(var, names), "the deprecated name '" // var // "' is listed as an input")
    names => null()
    call assert_success(m%get_output_var_names(names), "get_output_var_names")
    call assert_true(.not. in_list(var, names), "the deprecated name '" // var // "' is listed as an output")
    call assert_true(in_list(new, names), "'" // new // "' is not listed as an output")
  end subroutine check_alias

end program bmi_test_var_info
