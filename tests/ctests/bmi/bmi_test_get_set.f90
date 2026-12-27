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
!   value_ptr             get_value_ptr gives a live view of the variable,
!                         which still shows its values after update
!   value_ptr_refused     get_value_ptr fails: the model stores the variable in
!                         another order than get_value's (a soil variable)
!   matches_file <file> <file variable>
!                         after initialize, get_value gives the values of a
!                         variable of a netCDF file, such as the restart file
!                         the run starts from, in the order of the BMI's grid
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
  case ("value_ptr_refused")
     call check_value_ptr_refused()
  case ("matches_file")
     call check_matches_file(test_arg(3), test_arg(4))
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
    new = in_type(new)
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
    expected = in_type(expected)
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

  ! The pointer covers the whole variable, a write through it is seen by
  ! get_value, and after update it still shows the variable's values: the
  ! model computes them in the same memory.
  subroutine check_value_ptr()
    integer, pointer :: iptr(:)
    real, pointer :: rptr(:)
    double precision, pointer :: dptr(:)
    double precision, allocatable :: full(:), viewed(:), back(:), written(:)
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
    written = in_type([full(1) + 1])
    call assert_true(back(1) == written(1) .and. back(1) /= full(1), &
         "a write through get_value_ptr('" // var // "') is not seen by get_value")

    ! put the value back (adding 1 and taking it away again could round it),
    ! run a step, and look through the same pointer again
    select case (vtype)
    case ("integer")
       iptr(1) = nint(full(1))
    case ("real")
       rptr(1) = real(full(1))
    case default
       dptr(1) = full(1)
    end select
    call assert_success(m%update(), "update")
    back = all_values()
    select case (vtype)
    case ("integer")
       viewed = dble(iptr)
    case ("real")
       viewed = dble(rptr)
    case default
       viewed = dptr
    end select
    call assert_true(same_values(viewed, back), "after update, the values seen through the pointer " // &
         "that get_value_ptr('" // var // "') gave before it differ from get_value")
    call test_note(to_str(count(back /= full)) // " of the " // to_str(n) // " values changed in update")
  end subroutine check_value_ptr

  ! values as the variable's type holds them: a real variable rounds a sum
  ! such as 0.3 + 1 to single precision
  function in_type(values) result(rounded)
    double precision, intent(in) :: values(:)
    double precision, allocatable :: rounded(:)
    select case (vtype)
    case ("integer")
       rounded = dble(nint(values))
    case ("real")
       rounded = dble(real(values))
    case default
       rounded = values
    end select
  end function in_type

  ! A soil variable: the model stores it with the layers varying between x
  ! and y, so no pointer can show it in the order of
  ! get_value. get_value_ptr fails, and leaves the pointer null.
  subroutine check_value_ptr_refused()
    real, pointer :: rptr(:)
    double precision, pointer :: dptr(:)
    integer, pointer :: iptr(:)
    select case (vtype)
    case ("integer")
       iptr => null()
       call assert_failure(m%get_value_ptr(var, iptr), "get_value_ptr('" // var // "')")
       call assert_true(.not. associated(iptr), "the refused get_value_ptr('" // var // "') set the pointer")
    case ("real")
       rptr => null()
       call assert_failure(m%get_value_ptr(var, rptr), "get_value_ptr('" // var // "')")
       call assert_true(.not. associated(rptr), "the refused get_value_ptr('" // var // "') set the pointer")
    case default
       dptr => null()
       call assert_failure(m%get_value_ptr(var, dptr), "get_value_ptr('" // var // "')")
       call assert_true(.not. associated(dptr), "the refused get_value_ptr('" // var // "') set the pointer")
    end select
  end subroutine check_value_ptr_refused

  ! After initialize, the variable has the values of variable file_var of a
  ! netCDF file, such as the restart file that the run starts from, which
  ! the model has just read. The values must be the same, and in the same
  ! places: a file stores a grid with x varying fastest, then y, as the BMI
  ! gives it, but the land model's restart file stores a soil variable with
  ! the layers between x and y (dimensions west_east, soil_layers_stag,
  ! south_north), while the BMI gives it x, then y, then the layers.
  ! Dimensions of length 1, such as Time, are left out. A double precision
  ! variable is compared at the file's single precision. Where the file has
  ! a fill value (-1e33 in the land model's restart file, at water cells),
  ! the model puts values of its own, which are not checked.
  subroutine check_matches_file(file, file_var)
    use netcdf
    character(len=*), intent(in) :: file, file_var
    double precision, allocatable :: values(:), expected(:)
    real, allocatable :: raw(:)
    integer, allocatable :: dimids(:), lens(:), spatial(:)
    logical, allocatable :: filled(:)
    integer :: ncid, varid, ndims, i, j, l, k, nx, ny, nz, status, n_untouched, first
    call nc_check(nf90_open(file, NF90_NOWRITE, ncid), "nf90_open('" // file // "')")
    call nc_check(nf90_inq_varid(ncid, file_var, varid), "nf90_inq_varid('" // file_var // "') in " // file)
    call nc_check(nf90_inquire_variable(ncid, varid, ndims=ndims), "nf90_inquire_variable('" // file_var // "')")
    allocate(dimids(ndims), lens(ndims))
    call nc_check(nf90_inquire_variable(ncid, varid, dimids=dimids), "nf90_inquire_variable('" // file_var // "')")
    do i = 1, ndims
       call nc_check(nf90_inquire_dimension(ncid, dimids(i), len=lens(i)), "nf90_inquire_dimension")
    end do
    allocate(raw(product(lens)))
    call nc_check(nf90_get_var(ncid, varid, raw, start=[(1, i = 1, ndims)], count=lens), &
         "nf90_get_var('" // file_var // "')")
    call nc_check(nf90_close(ncid), "nf90_close('" // file // "')")
    call assert_equal(size(raw), n, "values of " // file_var // " in " // file // " vs. the grid size of " // var)
    spatial = pack(lens, lens > 1)
    if (size(spatial) == 3) then
       nx = spatial(1)
       nz = spatial(2)
       ny = spatial(3)
       allocate(expected(n))
       do l = 1, nz
          do j = 1, ny
             do i = 1, nx
                expected(i + nx * (j - 1) + nx * ny * (l - 1)) = raw(i + nx * (l - 1) + nx * nz * (j - 1))
             end do
          end do
       end do
       call test_note(file_var // ": " // to_str(nx) // " x, " // to_str(nz) // " layers, " // to_str(ny) // " y")
    else
       expected = dble(raw)
    end if
    call get_typed(m, var, vtype, n, values, status, n_untouched)
    call assert_success(status, "get_value('" // var // "')")
    if (vtype == "double precision") values = dble(real(values))
    filled = expected <= -1d30
    where (filled) values = expected
    if (.not. same_values(values, expected)) then
       first = findloc(values == expected .or. (values /= values .and. expected /= expected), .false., 1)
       call test_fail("get_value('" // var // "') differs from " // file_var // " of " // file // " at " // &
            to_str(count(.not. (values == expected))) // " of " // to_str(n) // " values; first at index " // &
            to_str(first) // ": " // to_str(values(first)) // ", expected " // to_str(expected(first)))
    end if
    ! how many of the values checked differ from the first of them: values
    ! that are all the same would match even out of place
    k = 0
    first = findloc(filled, .false., 1)
    if (first > 0) k = count(.not. filled .and. expected /= expected(first))
    call test_note(to_str(n - count(filled)) // " values match " // file_var // ", " // to_str(k) // &
         " of them differing from the first; " // to_str(count(filled)) // " fill values not checked")
  end subroutine check_matches_file

  subroutine nc_check(status, what)
    use netcdf, only: NF90_NOERR, nf90_strerror
    integer, intent(in) :: status
    character(len=*), intent(in) :: what
    if (status /= NF90_NOERR) call test_fail(what // ": " // trim(nf90_strerror(status)))
  end subroutine nc_check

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
    double precision :: time, end_time
    integer :: unit, n_outputs, n_updates
    select case (mode)
    case ("perturbed")
       call perturb()
    case ("unperturbed")
    case default
       call test_fail("unknown mode '" // mode // "'")
    end select
    call assert_success(m%get_current_time(time), "get_current_time")
    call assert_success(m%get_end_time(end_time), "get_end_time")
    open(newunit=unit, file=file, access="stream", form="unformatted", status="replace")
    n_updates = 0
    do while (time < end_time)
       call assert_success(m%update(), "update")
       n_updates = n_updates + 1
       call write_outputs(m, unit, n_outputs)
       call assert_success(m%get_current_time(time), "get_current_time")
    end do
    close(unit)
    call test_note(mode // " run: wrote " // to_str(n_outputs) // " outputs after each of " // &
         to_str(n_updates) // " updates to " // file)
  end subroutine check_affects_update

  ! Change an input before the first update. A category (an integer) at the
  ! cells of the most common category becomes the second most common one,
  ! so every value stays a category the domain already uses. Any other input
  ! gains 0.001 (1 mm/h for moddrain, 0.001 m3 m-3 for SMOIS and SH2O, 1 mK
  ! for TSLB).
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
