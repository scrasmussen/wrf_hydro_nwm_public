! BMI ctests: the component name and the input and output variable lists.
! usage: bmi_test_model_info <check>
!   component_name           the name starts with WRF-Hydro, before and after initialize
!   item_counts              the counts match the lists
!   names_unique             no list repeats a name
!   input_names_have_grids   every input has a grid
!   output_names_have_grids  every output has a grid
!   exposed_vars_listed      every variable in EXPOSED_VARS is listed
!   inputs_settable          set_value works for every input
!   outputs_readable         get_value fills the buffer for every output
!   outputs_read_only        set_value fails for every output that is not an input
program bmi_test_model_info
  use bmif_2_0, only: BMI_MAX_COMPONENT_NAME, BMI_MAX_VAR_NAME, BMI_MAX_TYPE_NAME, BMI_SUCCESS
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  character(len=BMI_MAX_VAR_NAME), pointer :: input_names(:), output_names(:)

  call start_test()
  select case (check_name)
  case ("component_name")
     call check_component_name()
  case ("item_counts")
     call check_item_counts()
  case ("names_unique")
     call get_names()
     call expect_unique(input_names, "input")
     call expect_unique(output_names, "output")
  case ("input_names_have_grids")
     call get_names()
     call expect_grids(input_names, "input")
  case ("output_names_have_grids")
     call get_names()
     call expect_grids(output_names, "output")
  case ("exposed_vars_listed")
     call check_exposed_vars_listed()
  case ("inputs_settable")
     call get_names()
     call check_inputs_settable()
  case ("outputs_readable")
     call get_names()
     call check_outputs_readable()
  case ("outputs_read_only")
     call get_names()
     call check_outputs_read_only()
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  ! the name is available before and after initialize
  subroutine check_component_name()
    character(len=BMI_MAX_COMPONENT_NAME), pointer :: name
    name => null()
    call assert_success(m%get_component_name(name), "get_component_name before initialize")
    call assert_true(associated(name), "get_component_name returned a null pointer")
    call assert_true(index(name, "WRF-Hydro") == 1, "component name '" // trim(name) // &
         "' does not start with 'WRF-Hydro'")
    call initialize_model(m)
    name => null()
    call assert_success(m%get_component_name(name), "get_component_name after initialize")
    call assert_true(index(name, "WRF-Hydro") == 1, "component name '" // trim(name) // &
         "' does not start with 'WRF-Hydro'")
  end subroutine check_component_name

  subroutine check_item_counts()
    integer :: n_in, n_out
    call get_names()
    call assert_success(m%get_input_item_count(n_in), "get_input_item_count")
    call assert_success(m%get_output_item_count(n_out), "get_output_item_count")
    call assert_equal(n_in, size(input_names), "input item count vs. input name list")
    call assert_equal(n_out, size(output_names), "output item count vs. output name list")
  end subroutine check_item_counts

  subroutine get_names()
    call initialize_model(m)
    input_names => null()
    output_names => null()
    call assert_success(m%get_input_var_names(input_names), "get_input_var_names")
    call assert_success(m%get_output_var_names(output_names), "get_output_var_names")
    call assert_true(associated(input_names), "get_input_var_names returned a null pointer")
    call assert_true(associated(output_names), "get_output_var_names returned a null pointer")
    call test_note(to_str(size(input_names)) // " input names, " // &
         to_str(size(output_names)) // " output names")
  end subroutine get_names

  subroutine expect_unique(names, which)
    character(len=*), intent(in) :: names(:), which
    integer :: i
    do i = 2, size(names)
       if (in_list(names(i), names(1:i-1))) &
            call test_fail(which // " name '" // trim(names(i)) // "' is listed more than once")
    end do
  end subroutine expect_unique

  ! every advertised name can be used: it has a grid
  subroutine expect_grids(names, which)
    character(len=*), intent(in) :: names(:), which
    integer :: i, grid, n_bad
    character(len=:), allocatable :: bad
    n_bad = 0
    bad = ""
    do i = 1, size(names)
       if (m%get_var_grid(trim(names(i)), grid) /= BMI_SUCCESS) then
          n_bad = n_bad + 1
          if (n_bad <= 5) bad = bad // " " // trim(names(i))
       end if
    end do
    if (n_bad > 0) call test_fail(to_str(n_bad) // " of " // to_str(size(names)) // " " // &
         which // " names have no grid (get_var_grid fails), e.g.:" // bad)
  end subroutine expect_grids

  ! every variable the BMI exposes can be found in one of the two lists
  subroutine check_exposed_vars_listed()
    integer :: i
    call get_names()
    do i = 1, size(EXPOSED_VARS)
       if (.not. (in_list(EXPOSED_VARS(i), input_names) .or. in_list(EXPOSED_VARS(i), output_names))) &
            call test_fail("'" // trim(EXPOSED_VARS(i)) // "' is in neither the input nor the output names")
    end do
  end subroutine check_exposed_vars_listed

  ! the type and number of values of a listed variable
  subroutine describe(name, vtype, n)
    character(len=*), intent(in) :: name
    character(len=BMI_MAX_TYPE_NAME), intent(out) :: vtype
    integer, intent(out) :: n
    integer :: grid
    call assert_success(m%get_var_type(name, vtype), "get_var_type('" // name // "')")
    call assert_success(m%get_var_grid(name, grid), "get_var_grid('" // name // "')")
    call assert_success(m%get_grid_size(grid, n), "get_grid_size(" // to_str(grid) // ")")
  end subroutine describe

  ! an input takes back the values it has
  subroutine check_inputs_settable()
    character(len=BMI_MAX_TYPE_NAME) :: vtype
    double precision, allocatable :: values(:)
    integer :: i, n, status, n_untouched
    do i = 1, size(input_names)
       call describe(trim(input_names(i)), vtype, n)
       call get_typed(m, trim(input_names(i)), trim(vtype), n, values, status, n_untouched)
       call assert_success(status, "get_value('" // trim(input_names(i)) // "')")
       call set_typed(m, trim(input_names(i)), trim(vtype), values, status)
       call assert_success(status, "set_value('" // trim(input_names(i)) // "'), an input")
    end do
  end subroutine check_inputs_settable

  subroutine check_outputs_readable()
    character(len=BMI_MAX_TYPE_NAME) :: vtype
    double precision, allocatable :: values(:)
    integer :: i, n, status, n_untouched
    do i = 1, size(output_names)
       call describe(trim(output_names(i)), vtype, n)
       call get_typed(m, trim(output_names(i)), trim(vtype), n, values, status, n_untouched)
       call assert_success(status, "get_value('" // trim(output_names(i)) // "'), an output")
       call assert_equal(n_untouched, 0, "values get_value('" // trim(output_names(i)) // "') left unwritten")
    end do
  end subroutine check_outputs_readable

  ! update computes an output, so a value set before it would not be used
  subroutine check_outputs_read_only()
    character(len=BMI_MAX_TYPE_NAME) :: vtype
    double precision, allocatable :: values(:), after(:)
    integer :: i, n, status, n_untouched
    do i = 1, size(output_names)
       if (in_list(output_names(i), input_names)) cycle
       call describe(trim(output_names(i)), vtype, n)
       call get_typed(m, trim(output_names(i)), trim(vtype), n, values, status, n_untouched)
       call assert_success(status, "get_value('" // trim(output_names(i)) // "')")
       call set_typed(m, trim(output_names(i)), trim(vtype), values + 1, status)
       call assert_failure(status, "set_value('" // trim(output_names(i)) // "'), an output only")
       call get_typed(m, trim(output_names(i)), trim(vtype), n, after, status, n_untouched)
       call assert_true(same_values(after, values), "a refused set_value changed '" // trim(output_names(i)) // "'")
    end do
  end subroutine check_outputs_read_only

end program bmi_test_model_info
