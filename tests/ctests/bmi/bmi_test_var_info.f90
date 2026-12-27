! BMI ctests: variable metadata (type, units, sizes, location, grid).
! usage: bmi_test_var_info <check> [<variable> [<expected units>]]
!   type <var>             the type is integer, real or double precision
!   units <var> <units>    the units equal <units>; "-" accepts any value
!                          except an empty string or "error"
!   sizes <var>            itemsize matches the type, nbytes = itemsize * size
!   grid <var>             the variable's grid is complete and consistent
!   location               every exposed variable has a node/edge/face location
!   not_registered <var>   the variable is unknown to the BMI (get_var_grid fails)
!   grid_ids [<grid>...]   the BMI's grid ids: every
!                          listed variable is on its grid (0 land, 1 soil,
!                          2 routing, 3 channel, 4 lakes, 5 groundwater
!                          buckets); the run has none of the grids given,
!                          and all the others, each with a listed variable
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
    ! the grid of each variable that the BMI can list
    character(len=13), parameter :: D2_VARS(34) = [character(len=13) :: &
         "IVGTYP", "ISLTYP", "soldrain", "moddrain", "GLACT", "infxsrt", "sfcheadrt", "SNEQV", &
         "SNOWH", "SFCRUNOFF", "UDRUNOFF", "ACCPRCP", "T2D", "Q2D", "U2D", "V2D", "PSFC", "LWDOWN", &
         "SWDOWN", "RAINRATE", &
         "SMOIS", "SH2O", "TSLB", &
         "sfcheadsubrt", "zwattablrt", &
         "streamflow", "HLINK", "velocity", "QLateral", &
         "RESHT", "QLAKEI", "QLAKEO", &
         "z_gwsubbas", "qout_gwsubbas"]
    integer, parameter :: D2_GRIDS(34) = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, &
         1, 1, 1, 2, 2, 3, 3, 3, 3, 4, 4, 4, 5, 5]
    character(len=BMI_MAX_TYPE_NAME) :: gtype
    character(len=BMI_MAX_VAR_NAME), pointer :: inputs(:), outputs(:)
    character(len=BMI_MAX_VAR_NAME), allocatable :: names(:)
    logical :: used(0:5), absent(0:5)
    integer :: i, k, grid
    inputs => null()
    outputs => null()
    call assert_success(m%get_input_var_names(inputs), "get_input_var_names")
    call assert_success(m%get_output_var_names(outputs), "get_output_var_names")
    names = [inputs, outputs]
    used = .false.
    do i = 1, size(names)
       k = findloc(D2_VARS, trim(names(i)), 1)
       call assert_true(k > 0, "'" // trim(names(i)) // "' is listed, but this check does not know its grid")
       call assert_success(m%get_var_grid(trim(names(i)), grid), "get_var_grid('" // trim(names(i)) // "')")
       call assert_equal(grid, D2_GRIDS(k), "get_var_grid('" // trim(names(i)) // "')")
       used(grid) = .true.
    end do
    absent = .false.
    do i = 1, command_argument_count() - 1
       grid = test_arg_int(i)
       call assert_true(grid >= 0 .and. grid <= 5, "grid " // to_str(grid) // " is not one of the BMI's grids, 0 to 5")
       absent(grid) = .true.
    end do
    do grid = 0, 5
       if (absent(grid)) then
          call assert_failure(m%get_grid_type(grid, gtype), "get_grid_type(" // to_str(grid) // &
               "), a grid this run does not have")
          call assert_true(.not. used(grid), "a listed variable is on grid " // to_str(grid) // &
               ", which this run should not have")
       else
          call assert_success(m%get_grid_type(grid, gtype), "get_grid_type(" // to_str(grid) // ")")
          call assert_true(used(grid), "no listed variable is on grid " // to_str(grid))
       end if
    end do
    call test_note(to_str(size(names)) // " variables, on grids [" // &
         to_str(pack([0, 1, 2, 3, 4, 5], used)) // "]")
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
