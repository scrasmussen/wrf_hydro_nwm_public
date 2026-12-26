! BMI ctests: getting and setting values.
! usage: bmi_test_get_set <check> <variable> <type> [arguments]
!   <type> is integer, real or double precision. It is given on the command
!   line, not read from get_var_type, so a metadata bug does not hide whether
!   the values themselves work.
!
!   get_value             get_value fills the whole buffer
!   get_value_at_indices  values at indices 1, 2 and n match get_value
!   set_value             get_value returns what set_value stored (inputs)
!   set_value_at_indices  only the given indices change (inputs)
!   set_value_refused     an output cannot be set: set_value and
!                         set_value_at_indices fail and change nothing
!   value_ptr             get_value_ptr gives a live view of the variable
!   alias <name>          the variable (a deprecated name) has the values of <name>
!   affects_update <mode> <file>
!                         run to the end of the run, with the variable (an
!                         input) perturbed first if <mode> is "perturbed", and
!                         write every output after every update to <file>.
!                         bmi_input_affects_update.sh runs this twice, with
!                         "unperturbed" and "perturbed", and compares the files.
program bmi_test_get_set
  use bmif_2_0, only: BMI_MAX_TYPE_NAME, BMI_MAX_VAR_NAME
  use bmi_wrf_hydro_nwm_mod, only: bmi_wrf_hydro_nwm
  use bmi_test_utils
  implicit none
  type(bmi_wrf_hydro_nwm) :: m
  character(len=:), allocatable :: var, vtype
  integer :: n, grid

  call start_test()
  var = test_arg(1)
  vtype = test_arg(2)
  if (.not. in_list(vtype, [character(len=16) :: "integer", "real", "double precision"])) &
       call test_fail("unknown type '" // vtype // "'")
  call initialize_model(m)
  call assert_success(m%get_var_grid(var, grid), "get_var_grid('" // var // "')")
  call assert_success(m%get_grid_size(grid, n), "get_grid_size(" // to_str(grid) // ")")
  call assert_true(n > 0, "get_grid_size(" // to_str(grid) // ") = " // to_str(n))
  call test_note(var // ": " // vtype // ", " // to_str(n) // " values")

  select case (check_name)
  case ("get_value")
     call check_get_value()
  case ("get_value_at_indices")
     call check_get_value_at_indices()
  case ("set_value")
     call check_set_value()
  case ("set_value_at_indices")
     call check_set_value_at_indices()
  case ("set_value_refused")
     call check_set_value_refused()
  case ("value_ptr")
     call check_value_ptr()
  case ("alias")
     call check_alias(test_arg(3))
  case ("affects_update")
     call check_affects_update(test_arg(3), test_arg(4))
  case default
     call test_fail("unknown check")
  end select
  call test_passed()

contains

  subroutine check_get_value()
    double precision, allocatable :: values(:)
    integer :: status, n_untouched
    call get_typed(m, var, vtype, n, values, status, n_untouched)
    call assert_success(status, "get_value('" // var // "')")
    call assert_equal(n_untouched, 0, "values get_value('" // var // "') left unwritten")
  end subroutine check_get_value

  subroutine check_get_value_at_indices()
    double precision, allocatable :: full(:), values(:)
    integer, allocatable :: inds(:)
    integer :: status
    full = all_values()
    inds = some_indices()
    call get_values_at_indices(inds, values, status)
    call assert_success(status, "get_value_at_indices('" // var // "', [" // to_str(inds) // "])")
    call assert_true(same_values(values, full(inds)), "get_value_at_indices('" // var // "', [" // &
         to_str(inds) // "]) differs from get_value at the same indices")
  end subroutine check_get_value_at_indices

  subroutine check_set_value()
    double precision, allocatable :: full(:), new(:), back(:)
    integer :: status
    full = all_values()
    new = full
    new(1) = full(1) + 1
    new(n) = full(n) + 2
    call set_typed(m, var, vtype, new, status)
    call assert_success(status, "set_value('" // var // "')")
    back = all_values()
    call assert_true(same_values(back, new), "get_value('" // var // "') after set_value " // &
         "does not return the values that were set")
  end subroutine check_set_value

  subroutine check_set_value_at_indices()
    double precision, allocatable :: full(:), expected(:), back(:)
    integer :: status
    full = all_values()
    expected = full
    expected(n) = full(n) + 3
    expected(1) = full(1) + 4
    call set_values_at_indices([n, 1], [expected(n), expected(1)], status)
    call assert_success(status, "set_value_at_indices('" // var // "', [" // to_str([n, 1]) // "])")
    back = all_values()
    call assert_true(same_values(back, expected), "get_value('" // var // "') after set_value_at_indices " // &
         "does not show exactly the values that were set")
  end subroutine check_set_value_at_indices

  ! update computes an output, so the BMI refuses to set it
  subroutine check_set_value_refused()
    double precision, allocatable :: full(:), back(:)
    integer :: status
    full = all_values()
    call set_typed(m, var, vtype, full + 1, status)
    call assert_failure(status, "set_value('" // var // "'), an output")
    call set_values_at_indices([1], [full(1) + 1], status)
    call assert_failure(status, "set_value_at_indices('" // var // "', [1]), an output")
    back = all_values()
    call assert_true(same_values(back, full), "a refused set_value changed '" // var // "'")
  end subroutine check_set_value_refused

  ! the pointer covers the whole variable, and a write through it is seen by get_value
  subroutine check_value_ptr()
    integer, pointer :: iptr(:)
    real, pointer :: rptr(:)
    double precision, pointer :: dptr(:)
    double precision, allocatable :: full(:), viewed(:), back(:)
    full = all_values()
    select case (vtype)
    case ("integer")
       iptr => null()
       call assert_success(m%get_value_ptr(var, iptr), "get_value_ptr('" // var // "')")
       call assert_true(associated(iptr), "get_value_ptr('" // var // "') returned a null pointer")
       viewed = dble(iptr)
       iptr(1) = iptr(1) + 1
    case ("real")
       rptr => null()
       call assert_success(m%get_value_ptr(var, rptr), "get_value_ptr('" // var // "')")
       call assert_true(associated(rptr), "get_value_ptr('" // var // "') returned a null pointer")
       viewed = dble(rptr)
       rptr(1) = rptr(1) + 1
    case default
       dptr => null()
       call assert_success(m%get_value_ptr(var, dptr), "get_value_ptr('" // var // "')")
       call assert_true(associated(dptr), "get_value_ptr('" // var // "') returned a null pointer")
       viewed = dptr
       dptr(1) = dptr(1) + 1
    end select
    call assert_equal(size(viewed), n, "number of values seen through get_value_ptr('" // var // "')")
    call assert_true(same_values(viewed, full), "values seen through get_value_ptr('" // var // &
         "') differ from get_value")
    back = all_values()
    call assert_true(back(1) == full(1) + 1, "a write through get_value_ptr('" // var // &
         "') is not seen by get_value")
  end subroutine check_value_ptr

  ! a deprecated name reads the same values as the name that replaced it
  subroutine check_alias(current)
    character(len=*), intent(in) :: current
    double precision, allocatable :: old_values(:), new_values(:)
    integer :: status, n_untouched
    old_values = all_values()
    call get_typed(m, current, vtype, n, new_values, status, n_untouched)
    call assert_success(status, "get_value('" // current // "')")
    call assert_true(same_values(old_values, new_values), "get_value('" // var // "') differs from get_value('" // &
         current // "')")
  end subroutine check_alias

  subroutine check_affects_update(mode, file)
    character(len=*), intent(in) :: mode, file
    character(len=BMI_MAX_VAR_NAME), pointer :: outputs(:)
    character(len=BMI_MAX_TYPE_NAME) :: otype
    double precision :: time, end_time
    double precision, allocatable :: values(:)
    integer :: unit, i, ogrid, on, status, n_untouched, n_updates
    select case (mode)
    case ("perturbed")
       call perturb()
    case ("unperturbed")
    case default
       call test_fail("unknown mode '" // mode // "'")
    end select
    outputs => null()
    call assert_success(m%get_output_var_names(outputs), "get_output_var_names")
    call assert_success(m%get_current_time(time), "get_current_time")
    call assert_success(m%get_end_time(end_time), "get_end_time")
    open(newunit=unit, file=file, access="stream", form="unformatted", status="replace")
    n_updates = 0
    do while (time < end_time)
       call assert_success(m%update(), "update")
       n_updates = n_updates + 1
       do i = 1, size(outputs)
          call assert_success(m%get_var_type(trim(outputs(i)), otype), "get_var_type('" // trim(outputs(i)) // "')")
          call assert_success(m%get_var_grid(trim(outputs(i)), ogrid), "get_var_grid('" // trim(outputs(i)) // "')")
          call assert_success(m%get_grid_size(ogrid, on), "get_grid_size(" // to_str(ogrid) // ")")
          call get_typed(m, trim(outputs(i)), trim(otype), on, values, status, n_untouched)
          call assert_success(status, "get_value('" // trim(outputs(i)) // "')")
          write(unit) values
       end do
       call assert_success(m%get_current_time(time), "get_current_time")
    end do
    close(unit)
    call test_note(mode // " run: wrote " // to_str(size(outputs)) // " outputs after each of " // &
         to_str(n_updates) // " updates to " // file)
  end subroutine check_affects_update

  ! Change an input before the first update. A category (an integer) at the
  ! cells of the most common category becomes the second most common one,
  ! so every value stays a category the domain already uses. Any other input
  ! gains 0.001 (1 mm/h for moddrain).
  subroutine perturb()
    double precision, allocatable :: values(:)
    integer, allocatable :: categories(:), distinct(:), counts(:)
    integer :: i, first, second, status
    values = all_values()
    if (vtype == "integer") then
       categories = nint(values)
       allocate(distinct(0))
       do i = 1, n
          if (.not. any(distinct == categories(i))) distinct = [distinct, categories(i)]
       end do
       if (size(distinct) < 2) call test_fail("cannot perturb '" // var // "': it has one value only")
       allocate(counts(size(distinct)))
       do i = 1, size(distinct)
          counts(i) = count(categories == distinct(i))
       end do
       first = maxloc(counts, 1)
       counts(first) = -1
       second = maxloc(counts, 1)
       call test_note("perturbed: " // var // " " // to_str(distinct(first)) // " becomes " // &
            to_str(distinct(second)) // " at " // to_str(count(categories == distinct(first))) // " cells")
       where (categories == distinct(first)) categories = distinct(second)
       values = dble(categories)
    else
       values = values + 0.001d0
       call test_note("perturbed: " // var // " + 0.001 at every node")
    end if
    call set_typed(m, var, vtype, values, status)
    call assert_success(status, "set_value('" // var // "')")
  end subroutine perturb

  ! indices 1, 2 and n (Fortran indices start at 1), without repeats
  function some_indices() result(inds)
    integer, allocatable :: inds(:)
    inds = [1]
    if (n >= 2) inds = [inds, 2]
    if (n >= 3) inds = [inds, n]
  end function some_indices

  function all_values() result(values)
    double precision, allocatable :: values(:)
    integer :: status, n_untouched
    call get_typed(m, var, vtype, n, values, status, n_untouched)
    call assert_success(status, "get_value('" // var // "')")
  end function all_values

  subroutine get_values_at_indices(inds, values, status)
    integer, intent(in) :: inds(:)
    double precision, allocatable, intent(out) :: values(:)
    integer, intent(out) :: status
    integer, allocatable :: ibuf(:)
    real, allocatable :: rbuf(:)
    double precision, allocatable :: dbuf(:)
    select case (vtype)
    case ("integer")
       allocate(ibuf(size(inds)), source=SENTINEL_INT)
       status = m%get_value_at_indices(var, ibuf, inds)
       values = dble(ibuf)
    case ("real")
       allocate(rbuf(size(inds)), source=SENTINEL_REAL)
       status = m%get_value_at_indices(var, rbuf, inds)
       values = dble(rbuf)
    case default
       allocate(dbuf(size(inds)), source=SENTINEL_DBLE)
       status = m%get_value_at_indices(var, dbuf, inds)
       values = dbuf
    end select
  end subroutine get_values_at_indices

  subroutine set_values_at_indices(inds, values, status)
    integer, intent(in) :: inds(:)
    double precision, intent(in) :: values(:)
    integer, intent(out) :: status
    select case (vtype)
    case ("integer")
       status = m%set_value_at_indices(var, inds, nint(values))
    case ("real")
       status = m%set_value_at_indices(var, inds, real(values))
    case default
       status = m%set_value_at_indices(var, inds, values)
    end select
  end subroutine set_values_at_indices

end program bmi_test_get_set
