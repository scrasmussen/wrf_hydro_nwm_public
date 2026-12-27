! Helpers shared by the WRF-Hydro BMI ctests in tests/ctests/bmi.
!
! Each test program runs one named check, given as its first command-line
! argument; any further arguments (a variable name, expected values) follow
! it. A check that succeeds ends with test_passed(), which prints the line
! ctest looks for ("BMI TEST PASSED"). A failed assertion prints
! "BMI TEST FAILED: <check>: <reason>" and stops with a nonzero exit code, so
! the pass line never appears. These messages go to standard error. initialize
! leaves standard output (unit 6) alone, unless config_file asks for the
! files diag_hydro.<rank>: then unit 6 goes to diag_hydro.<rank>.
!
! A check that reproduces a known bug is registered in CMakeLists.txt with
! KNOWN_BUGS <id>, an id that names the bug. That sets WILL_FAIL, so the check
! "passes" while the bug is present and fails once the bug is fixed.
module bmi_test_utils
  use, intrinsic :: iso_fortran_env, only: error_unit
  use bmif_2_0, only: bmi, BMI_SUCCESS
  implicit none
  private

  public :: CONFIG_FILE, EXPOSED_VARS, FORCING_VARS, FORCING_UNITS, VALID_GRID_TYPES
  public :: SENTINEL_INT, SENTINEL_REAL, SENTINEL_DBLE
  public :: check_name, start_test, test_arg, test_arg_int, test_arg_dble
  public :: test_env_dble, test_env_str, test_fail, test_passed, test_note
  public :: assert_success, assert_failure, assert_true
  public :: assert_equal, assert_close
  public :: initialize_model, seconds_per_time_unit, in_list, to_str
  public :: get_typed, set_typed, same_values, write_outputs

  ! config_file passed to initialize(): the namelists are in the run directory
  character(len=*), parameter :: CONFIG_FILE = "namelist.hrldas"

  ! Variables the BMI lists for the Croton case Gridded. Left out: GLACT, only
  ! allocated when Crocus is on (crocus_opt /= 0), which Croton does not use;
  ! velocity, only computed by Muskingum-Cunge routing (channel_option 2),
  ! where Gridded uses diffusive wave (3); the forcing, only in the forcing
  ! mode; and qlink1, the deprecated name of streamflow, which works but is
  ! not listed.
  character(len=13), parameter :: EXPOSED_VARS(24) = [character(len=13) :: &
       "IVGTYP", "ISLTYP", "soldrain", "moddrain", "infxsrt", "sfcheadrt", "SNEQV", "SNOWH", &
       "SFCRUNOFF", "UDRUNOFF", "ACCPRCP", "SMOIS", "SH2O", "TSLB", "sfcheadsubrt", "zwattablrt", &
       "streamflow", "HLINK", "QLateral", "RESHT", "QLAKEI", "QLAKEO", "z_gwsubbas", "qout_gwsubbas"]

  ! The forcing of the forcing mode (setting forcing_from_bmi), with their
  ! units: inputs on the land grid, named as in the LDASIN files
  character(len=8), parameter :: FORCING_VARS(8) = [character(len=8) :: &
       "T2D", "Q2D", "U2D", "V2D", "PSFC", "LWDOWN", "SWDOWN", "RAINRATE"]
  character(len=8), parameter :: FORCING_UNITS(8) = [character(len=8) :: &
       "K", "kg kg-1", "m s-1", "m s-1", "Pa", "W m-2", "W m-2", "mm s-1"]

  ! Grid types defined by the BMI specification
  character(len=24), parameter :: VALID_GRID_TYPES(7) = [character(len=24) :: &
       "scalar", "points", "vector", "unstructured", &
       "structured_quadrilateral", "rectilinear", "uniform_rectilinear"]

  ! Values written into output buffers before a call, to see what it changed
  integer, parameter :: SENTINEL_INT = -987654321
  real, parameter :: SENTINEL_REAL = -9.87654e30
  double precision, parameter :: SENTINEL_DBLE = -9.87654d30

  character(len=:), allocatable, protected :: check_name

  interface assert_equal
     module procedure assert_equal_int, assert_equal_str, assert_equal_int_array
  end interface assert_equal

  interface to_str
     module procedure int_to_str, dble_to_str, int_array_to_str
  end interface to_str

contains

  ! Read the check name from the first command-line argument.
  subroutine start_test()
    character(len=256) :: arg
    if (command_argument_count() < 1) then
       check_name = "(none)"
       call test_fail("usage: <program> <check> [arguments]")
    end if
    call get_command_argument(1, arg)
    check_name = trim(arg)
    write(error_unit, '(a)') "BMI TEST START: " // check_name
  end subroutine start_test

  ! The i-th argument after the check name.
  function test_arg(i) result(arg)
    integer, intent(in) :: i
    character(len=:), allocatable :: arg
    character(len=1024) :: buf
    integer :: stat
    call get_command_argument(i + 1, buf, status=stat)
    if (stat /= 0 .or. len_trim(buf) == 0) &
         call test_fail("missing command-line argument " // to_str(i))
    arg = trim(buf)
  end function test_arg

  function test_arg_int(i) result(value)
    integer, intent(in) :: i
    integer :: value
    character(len=:), allocatable :: arg
    integer :: ios
    arg = test_arg(i)
    read(arg, *, iostat=ios) value
    if (ios /= 0) call test_fail("argument " // to_str(i) // " is not an integer: " // arg)
  end function test_arg_int

  function test_arg_dble(i) result(value)
    integer, intent(in) :: i
    double precision :: value
    character(len=:), allocatable :: arg
    integer :: ios
    arg = test_arg(i)
    read(arg, *, iostat=ios) value
    if (ios /= 0) call test_fail("argument " // to_str(i) // " is not a number: " // arg)
  end function test_arg_dble

  ! A numeric environment variable set for the test by CMakeLists.txt.
  function test_env_dble(name) result(value)
    character(len=*), intent(in) :: name
    double precision :: value
    character(len=64) :: buf
    integer :: stat, ios
    call get_environment_variable(name, buf, status=stat)
    if (stat /= 0) call test_fail("environment variable " // name // " is not set")
    read(buf, *, iostat=ios) value
    if (ios /= 0) call test_fail("environment variable " // name // " is not a number: " // trim(buf))
  end function test_env_dble

  ! A text environment variable set for the test (BMI_TEST_RUN_DIR, by
  ! bmi_rundir.sh).
  function test_env_str(name) result(value)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: value
    character(len=4096) :: buf
    integer :: stat
    call get_environment_variable(name, buf, status=stat)
    if (stat /= 0) call test_fail("environment variable " // name // " is not set")
    value = trim(buf)
  end function test_env_str

  subroutine test_fail(reason)
    character(len=*), intent(in) :: reason
    if (.not. allocated(check_name)) check_name = "(none)"
    write(error_unit, '(a)') "BMI TEST FAILED: " // check_name // ": " // reason
    flush(error_unit)
    error stop 1
  end subroutine test_fail

  subroutine test_passed()
    write(error_unit, '(a)') "BMI TEST PASSED: " // check_name
    flush(error_unit)
  end subroutine test_passed

  subroutine test_note(message)
    character(len=*), intent(in) :: message
    write(error_unit, '(a)') "  " // message
    flush(error_unit)
  end subroutine test_note

  subroutine assert_success(status, what)
    integer, intent(in) :: status
    character(len=*), intent(in) :: what
    if (status /= BMI_SUCCESS) call test_fail(what // " returned BMI_FAILURE")
  end subroutine assert_success

  subroutine assert_failure(status, what)
    integer, intent(in) :: status
    character(len=*), intent(in) :: what
    if (status == BMI_SUCCESS) &
         call test_fail(what // " returned BMI_SUCCESS, expected BMI_FAILURE")
  end subroutine assert_failure

  subroutine assert_true(condition, what)
    logical, intent(in) :: condition
    character(len=*), intent(in) :: what
    if (.not. condition) call test_fail(what)
  end subroutine assert_true

  subroutine assert_equal_int(actual, expected, what)
    integer, intent(in) :: actual, expected
    character(len=*), intent(in) :: what
    if (actual /= expected) &
         call test_fail(what // ": got " // to_str(actual) // ", expected " // to_str(expected))
  end subroutine assert_equal_int

  subroutine assert_equal_str(actual, expected, what)
    character(len=*), intent(in) :: actual, expected, what
    if (trim(actual) /= trim(expected)) &
         call test_fail(what // ": got '" // trim(actual) // "', expected '" // trim(expected) // "'")
  end subroutine assert_equal_str

  subroutine assert_equal_int_array(actual, expected, what)
    integer, intent(in) :: actual(:), expected(:)
    character(len=*), intent(in) :: what
    if (size(actual) /= size(expected)) then
       call test_fail(what // ": got " // to_str(size(actual)) // " values [" // &
            to_str(actual) // "], expected " // to_str(size(expected)) // " values [" // &
            to_str(expected) // "]")
    end if
    if (any(actual /= expected)) &
         call test_fail(what // ": got [" // to_str(actual) // "], expected [" // to_str(expected) // "]")
  end subroutine assert_equal_int_array

  ! |actual - expected| <= tolerance; a NaN always fails
  subroutine assert_close(actual, expected, tolerance, what)
    double precision, intent(in) :: actual, expected, tolerance
    character(len=*), intent(in) :: what
    if (.not. (abs(actual - expected) <= tolerance)) &
         call test_fail(what // ": got " // to_str(actual) // ", expected " // to_str(expected))
  end subroutine assert_close

  subroutine initialize_model(model)
    class(bmi), intent(inout) :: model
    call assert_success(model%initialize(CONFIG_FILE), "initialize")
  end subroutine initialize_model

  ! Seconds in one unit of time, or -1 for units this test does not know.
  function seconds_per_time_unit(units) result(seconds)
    character(len=*), intent(in) :: units
    double precision :: seconds
    select case (trim(adjustl(units)))
    case ("s", "sec", "second", "seconds")
       seconds = 1d0
    case ("min", "minute", "minutes")
       seconds = 60d0
    case ("h", "hr", "hour", "hours")
       seconds = 3600d0
    case ("d", "day", "days")
       seconds = 86400d0
    case default
       seconds = -1d0
    end select
  end function seconds_per_time_unit

  ! get_value of a variable of type vtype ("integer", "real" or "double
  ! precision") into a buffer of n values, filled with a sentinel first.
  ! Returns the values as doubles, and how many sentinels were left. (The
  ! abstract type bmi has no generic get_value, so these name the specific
  ! function for the type.)
  subroutine get_typed(model, var, vtype, n, values, status, n_untouched)
    class(bmi), intent(inout) :: model
    character(len=*), intent(in) :: var, vtype
    integer, intent(in) :: n
    double precision, allocatable, intent(out) :: values(:)
    integer, intent(out) :: status, n_untouched
    integer, allocatable :: ibuf(:)
    real, allocatable :: rbuf(:)
    double precision, allocatable :: dbuf(:)
    select case (vtype)
    case ("integer")
       allocate(ibuf(n), source=SENTINEL_INT)
       status = model%get_value_int(var, ibuf)
       n_untouched = count(ibuf == SENTINEL_INT)
       values = dble(ibuf)
    case ("real")
       allocate(rbuf(n), source=SENTINEL_REAL)
       status = model%get_value_float(var, rbuf)
       n_untouched = count(rbuf == SENTINEL_REAL)
       values = dble(rbuf)
    case ("double precision")
       allocate(dbuf(n), source=SENTINEL_DBLE)
       status = model%get_value_double(var, dbuf)
       n_untouched = count(dbuf == SENTINEL_DBLE)
       values = dbuf
    case default
       call test_fail("unknown type '" // vtype // "' of variable '" // var // "'")
    end select
  end subroutine get_typed

  ! set_value of a variable of type vtype, from values given as doubles
  subroutine set_typed(model, var, vtype, values, status)
    class(bmi), intent(inout) :: model
    character(len=*), intent(in) :: var, vtype
    double precision, intent(in) :: values(:)
    integer, intent(out) :: status
    select case (vtype)
    case ("integer")
       status = model%set_value_int(var, nint(values))
    case ("real")
       status = model%set_value_float(var, real(values))
    case ("double precision")
       status = model%set_value_double(var, values)
    case default
       call test_fail("unknown type '" // vtype // "' of variable '" // var // "'")
    end select
  end subroutine set_typed

  ! Write the values of every output variable, as doubles, to an open
  ! unformatted stream file, for bmi_input_affects_update.sh
  subroutine write_outputs(model, unit, n_outputs)
    use bmif_2_0, only: BMI_MAX_TYPE_NAME, BMI_MAX_VAR_NAME
    class(bmi), intent(inout) :: model
    integer, intent(in) :: unit
    integer, intent(out) :: n_outputs
    character(len=BMI_MAX_VAR_NAME), pointer :: outputs(:)
    character(len=BMI_MAX_TYPE_NAME) :: otype
    ! a variable, not associate (name => trim(...)): gfortran (12.5 and 14.3
    ! at least) frees twice the value of an associate name whose selector is
    ! a character expression, and the program aborts ("double free detected")
    character(len=:), allocatable :: name
    double precision, allocatable :: values(:)
    integer :: i, grid, n, status, n_untouched
    outputs => null()
    call assert_success(model%get_output_var_names(outputs), "get_output_var_names")
    n_outputs = size(outputs)
    do i = 1, n_outputs
       name = trim(outputs(i))
       call assert_success(model%get_var_type(name, otype), "get_var_type('" // name // "')")
       call assert_success(model%get_var_grid(name, grid), "get_var_grid('" // name // "')")
       call assert_success(model%get_grid_size(grid, n), "get_grid_size(" // to_str(grid) // ")")
       call get_typed(model, name, trim(otype), n, values, status, n_untouched)
       call assert_success(status, "get_value('" // name // "')")
       write(unit) values
    end do
  end subroutine write_outputs

  ! the arrays hold the same values, a NaN matching a NaN
  logical function same_values(a, b)
    double precision, intent(in) :: a(:), b(:)
    same_values = size(a) == size(b)
    if (same_values) same_values = all(a == b .or. (a /= a .and. b /= b))
  end function same_values

  logical function in_list(value, list)
    character(len=*), intent(in) :: value
    character(len=*), intent(in) :: list(:)
    integer :: i
    in_list = .false.
    do i = 1, size(list)
       if (trim(value) == trim(list(i))) in_list = .true.
    end do
  end function in_list

  function int_to_str(value) result(text)
    integer, intent(in) :: value
    character(len=:), allocatable :: text
    character(len=32) :: buf
    write(buf, '(i0)') value
    text = trim(buf)
  end function int_to_str

  function dble_to_str(value) result(text)
    double precision, intent(in) :: value
    character(len=:), allocatable :: text
    character(len=48) :: buf
    write(buf, '(g0)') value
    text = trim(adjustl(buf))
  end function dble_to_str

  function int_array_to_str(values) result(text)
    integer, intent(in) :: values(:)
    character(len=:), allocatable :: text
    integer :: i
    text = ""
    do i = 1, size(values)
       if (i > 1) text = text // ", "
       text = text // int_to_str(values(i))
    end do
  end function int_array_to_str

end module bmi_test_utils
