# WRF-Hydro BMI ctests

These tests check WRF-Hydro's Basic Model Interface (BMI) against the
[BMI 2.0 specification](https://bmi.csdms.io/en/stable/bmi.spec.html), using
the Croton NY test case: mostly its Gridded variant, Reach, ReachLakes and NWM
for the channel network with reach routing, lakes and groundwater buckets, and
Gridded_no_lakes for a run without lakes. They are built when WRF-Hydro is
configured with `-DBMI=ON`.

## Running them

```bash
cmake -S . -B build -DBMI=ON          # add -DBMI_RUNTIME_CHECKS=ON, see below,
                                      # and -DPython3_EXECUTABLE=<python>, see Python below
make -C build -j 4
cd build
ctest -L bmi                          # everything, about 15 minutes on one core
ctest -L bmi -j 4                     # the same, 4 at a time: about 4 minutes
ctest -L mpi                          # the tests on several MPI processes (below)
ctest -L c                            # the C binding
ctest -L python                       # the Python package (below)
ctest -L modflow                      # the MODFLOW wrapper, in a build with MODFLOW (below)
ctest -R bmi.time                     # one group of checks
ctest -R bmi.var_info.units.soldrain -V   # one check, showing its output
ctest -L xfail -N                     # list the checks that reproduce known bugs
ctest -L <id> -N                      # list the checks for one known bug
```

The first test, `bmi.setup.croton`, downloads the Croton case into
`build/tests` (it reuses `croton_NY_training_example_v5.4.tar.gz` if that file
is already there) and extracts it into `build/Run/example_case`. It does not
change the namelists in `build/Run`.

Each check runs in its own fresh run directory,
`build/tests/ctests/bmi/rundirs/<test name>`, made by `bmi_rundir.sh` from the
Gridded variant, or from another one for the checks whose names end in
`.reach`, `.reachlakes`, `.nwm` or `.gridded_no_lakes`. The run is 6 hours
long, unless the check asks for more. When a check
fails, its output (`ctest --output-on-failure`, or `-V`) has the model's
messages, and the run directory the model's output files.

## Known bugs

A check that reproduces a known bug is registered with `KNOWN_BUGS <id>...`
in `CMakeLists.txt`, with ids that name the bugs, such as issue numbers. That
marks it `WILL_FAIL` and gives it the labels `xfail` and the ids, so it passes
while the bug is there.

When a fix makes such a check pass, ctest reports it as failed. Remove its
`KNOWN_BUGS` entry then. No check has one at present: the BMI behaves as
these tests expect.

## The tests

| Program | Checks |
|---|---|
| `bmi_test_control.f90` | `initialize`, `update` and `finalize`; `config_file` names the run directory, `namelist.hrldas` or a file of settings, and must fail for anything else; the host's current directory stays its own, and the host may change it between calls |
| `bmi_test_time.f90` | start, end, step and units; `update` and `update_until`, including the calls that must fail |
| `bmi_test_model_info.f90` | component name, input and output names and counts |
| `bmi_test_var_info.f90` | type, units, item size, bytes, location and grid of each variable; each variable is on its grid, each grid of the run has a variable, and the grids a variant lacks fail |
| `bmi_test_get_set.f90` | `get_value`, `set_value`, the `*_at_indices` variants and `get_value_ptr`, whose pointer still shows the variable's values after `update`; outputs refuse `set_value`; the soil variables refuse `get_value_ptr`; after `initialize`, each variable has the values of the restart file the run starts from (`matches_file`, below); the deprecated name `qlink1` |
| `bmi_input_affects_update.sh` | an input set before `update` changes the outputs: runs `bmi_test_get_set affects_update`, or `bmi_test_forcing affects_update`, unchanged, unchanged again, and with the input changed, and compares the outputs they wrote |
| `bmi_test_forcing.f90` | the forcing mode, `forcing_from_bmi`: the forcing variables are listed only in it; `update` fails until every value is set; each forcing variable changes the outputs; and `replay`, for `bmi.forcing.replay_vs_standalone`, sets on each step the forcing of the LDASIN files, which it reads from the forcing directory, renamed so that the model cannot read it |
| `bmi_test_errors.f90` | bad names, grid ids, buffer sizes (also for the grid functions) and indices must give `BMI_FAILURE` |
| `bmi_test_grid.f90` | the land grid's shape, spacing, origin and coordinates, also without its coordinates file; the soil grid's shape and `x`, `y` and `z`; the routing grid's shape, spacing, origin and coordinates; the channel network's nodes, edges and coordinates, with gridded and with reach routing; the lakes and groundwater buckets, nodes without edges, and their longitudes and latitudes; the grid functions that do not apply to a grid fail |
| `bmi_test_parallel.f90` | a host program that owns MPI: it passes a communicator or not, keeps MPI after `finalize`, runs WRF-Hydro on some of its processes; `parallel_initialize` refuses bad calls; the partition functions are unsupported |
| `bmi_mpi_partition.sh` | on two MPI processes, each has a part of each grid of a run on one process (below) |
| `bmi_test_c_api.c` | the C binding, `libbmi_wrf_hydro_nwm_bind_c`, through `bmi_wrf_hydro_nwm.h`: every function is exported; the functions with the signatures of the C specification, including 0-based indices with a count, the type names `int`, `float` and `double`, the grids, among them the soil grid's `z`, and the calls that must fail; `finalize` returns; the host keeps its current directory and its floating-point mode |
| `bmi_test_python.py` | the Python package, `bmi_wrf_hydro_nwm`: `BmiWrfHydro` has `bmipy.Bmi`'s methods, with its arguments; the same checks as for C, with NumPy arrays; and bmi-tester, through `bmi_tester_adapter.py` (below) |
| `bmi_regression_vs_standalone.sh` | a full run: `wrf_hydro_bmi` must write exactly the files `wrf_hydro` writes, on one MPI process and on two; and so must the Python driver, `wrf_hydro_nwm_bmi_driver.py`, and `bmi_test_forcing replay`, which gives the model its forcing through the BMI. The environment variable `BMI_TEST_ARGS` gives the program its arguments |
| `bmi_test_modflow.f90` | only in a build with MODFLOW: the BMI wrapper of MODFLOW 6 (below) |

One more test, `bmi.spec.matches_upstream`, has no program: it checks that
`src/CPL/BMI_cpl/bmi.f90` is still an unmodified copy of version 2.0.3 of the
[Fortran specification](https://github.com/csdms/bmi-fortran/blob/v2.0.3/bmi.f90),
by its SHA-256. To move to a new release of the specification, copy its
`bmi.f90` there and change `bmi_upstream_sha256` in `CMakeLists.txt`.

Each program takes the check name as its first argument, followed by any
expected values. To add a check, add a `case` to the program and an
`add_bmi_check(...)` line to `CMakeLists.txt`. That line can also choose
another variant of the case (`CASE Reach`), the run length and time step,
options of `hydro.namelist` (`SET_HYDRO <name> <value>`), the number of MPI
processes (`PROCS <n>`), and running in the run directory's parent
(`FROM_PARENT`), to give `initialize` the run directory: the check finds it in
the environment variable `BMI_TEST_RUN_DIR`.

The programs write their messages to standard error, and the model writes its
own to standard output, as it does under the BMI unless `config_file` asks for
the files `diag_hydro.<rank>`.

`bmi_test_get_set matches_file <variable> <type> <file> <file variable>`
compares a variable, after `initialize`, with the restart file that the run
starts from: the model's own record of where each value belongs. The land
model's restart file holds a soil variable with the layers between `x` and `y`;
the check puts them in the BMI's order. It skips the file's fill values, such
as those of the soil variables at water cells, and compares a double-precision
variable in single precision. Its message says how many values differ from
the first: a comparison of values that are all the same would not notice
them in the wrong places. In Croton's files `infxsrt`, `SNEQV` and `SNOWH` are
0 everywhere. Two things decide how the checks run:

- the accumulated runoffs and precipitation start from 0 with `RSTRT_SWC = 1`,
  Croton's setting, so they are compared with `RSTRT_SWC = 0`;
- with gridded channel routing, the restart file holds the channel in the
  order of the whole domain's links, which the model maps to its own, so the
  channel variables are compared with reach routing, which keeps one order.

## Several MPI processes

The tests labelled `mpi`, whose names start with `bmi.mpi`, run on two or three
MPI processes, through `bmi_mpiexec.sh` and the `mpiexec` that CMake found
(`MPIEXEC_EXECUTABLE`). `bmi_mpiexec.sh` first runs `bmi_test_parallel probe`
on as many processes. If that fails, because `mpiexec` cannot start them here,
the test is skipped: ctest lists it as `Skipped` and counts it as neither
passed nor failed. Set `BMI_TEST_MPI_REQUIRED=1` to make that a failure, in CI
for example, and pass `MPIEXEC_PREFLAGS` to CMake for any options `mpiexec`
needs, such as `--oversubscribe` for Open MPI on a machine with too few
processors.

On Derecho, the `mpiexec` of cray-mpich works only inside a batch job, so on a
login node these tests are skipped. A build with Open MPI runs them on a login
node too:

```bash
module swap cray-mpich openmpi
cmake -S . -B build-openmpi -DBMI=ON
make -C build-openmpi -j 4
cd build-openmpi
ctest -L mpi -j 4                     # about 1.5 minutes
```

With Open MPI each test that starts a single process takes about a second
longer, so `ctest -L bmi -j 8` takes about 5.5 minutes.

`bmi_mpi_partition.sh` runs `bmi_test_parallel dump` on one process and on two,
with each variant of the Croton case. The dump lists every node of each grid
of a process, and every edge of the channel network, located by its
coordinates and with the values of the variables there. The script checks that
each land cell and each soil cell is on exactly one process, with the same
values as on one process, and that the channel nodes and edges are those of the
run on one process. With gridded routing a process also has the channel cells
of its halo, so some nodes are on both processes, with the same values; with
reach routing each reach is on one process, and the edges between processes
are missing. The routing grid's cells are each on one process or, in a halo, on
two, with the same values; each lake is on every process; and each groundwater
bucket on one process or more, with the same values.

## MODFLOW

When WRF-Hydro is configured with `-DMODFLOW=1`, and the environment variable
`MODFLOW_BMI` names the `srcbmi` directory of a MODFLOW 6 build (see the user
guide, appendix A20.7), the tests labelled `modflow` check `bmi_modflow`, the
BMI wrapper of MODFLOW 6 in `src/CPL/MODFLOW_cpl`. They run it on the small
MODFLOW model in `modflow_model`: one layer of 3 by 4 cells, with recharge and
two drains, for 3 hours. `bmi.modflow.setup` copies the model into
`build/tests/ctests/bmi/rundirs/bmi.modflow`; `bmi.modflow.grid` checks the
shapes of the wrapper's grids, the coordinates of its cell edges and
`get_grid_flipped`, and `bmi.modflow.time` its time functions. They do not
couple MODFLOW with WRF-Hydro.

```bash
export MODFLOW_BMI=[MODFLOW base directory]/builddir/srcbmi
cmake -S . -B build-modflow -DBMI=ON -DMODFLOW=1
make -C build-modflow -j 4
cd build-modflow
ctest -L modflow                      # a few seconds
```

## Python

The tests labelled `python` run `bmi_test_python.py`, and the Python driver,
with the Python 3 that CMake found, or the one given with
`-DPython3_EXECUTABLE`. They need NumPy, `bmi.python.bmipy_class` needs
[bmipy](https://github.com/csdms/bmi-python), and `bmi.python.bmi_tester`
needs [bmi-tester](https://github.com/csdms/bmi-tester). A test whose Python
lacks one of these exits with status 77, and ctest lists it as `Skipped`. So
with a Python without NumPy, all of them are skipped. On Derecho, CMake finds
a Python without NumPy; the `npl` conda environment has NumPy, and a virtual
environment on top of it can have the rest:

```bash
/glade/u/apps/opt/conda/envs/npl/bin/python3 -m venv --system-site-packages $SCRATCH/venv-bmi
$SCRATCH/venv-bmi/bin/python -m pip install bmipy bmi-tester
cmake -S . -B build -DBMI=ON -DPython3_EXECUTABLE=$SCRATCH/venv-bmi/bin/python
```

The tests load the library of the build tree: CMake gives its path in
`WRF_HYDRO_BMI_LIB`.

bmi-tester initializes a model in a new temporary directory for each of its
tests, and finalizes it after. WRF-Hydro can be initialized once in a process,
and needs its whole run directory. So `bmi_tester_adapter.py` gives bmi-tester
`BmiWrfHydroOnce`, which initializes the model once, in the run directory of
the test, and finalizes it when the process exits. bmi-tester's tests then see
the model where the earlier ones left it. bmi-tester 0.5.10 skips some of its
own tests: `test_initialize` and `test_update` (their dependencies name tests
that do not exist), the input names (it looks for BMI 1's
`get_input_var_name_count`), and the units, without `gimli.units`. Its warnings
about names that are not CSDMS standard names are expected.

## Runtime checks

Configure with `-DBMI_RUNTIME_CHECKS=ON` to compile the BMI layer and these
tests with array bounds, shape and pointer checks, tracebacks and compiler
warnings; in a build with MODFLOW, also its wrapper and the two coupled
drivers. The rest of the model is compiled as usual, with its warnings off
(`-w`).

With the checks, a bug that writes or reads past the end of an array shows up
as a runtime error, such as `forrtl: severe (408)` with exit status 152
(Intel), or `Fortran runtime error: Index ... out of bounds` (gfortran),
instead of a wrong status or a silent overwrite.

## Compilers and CI

The tests pass with ifx (Intel oneAPI 2025.2), with and without the runtime
checks, and with gfortran 14.3 and the runtime checks. gfortran (12.5 and
14.3 at least) frees
twice the value of an `associate` name whose selector is a character
expression, such as `associate (name => trim(names(i)))`, and the program
aborts with `free(): double free detected`; the tests use a character
variable there instead.

In GitHub Actions (`.github/workflows/test-pr.yml`), the `bmi` configuration
runs `ctest -L bmi -LE modflow` as its last step, on Ubuntu with gfortran and
Open MPI. It builds with `-DBMI_RUNTIME_CHECKS=ON`, gives CMake the Python
that has NumPy, bmipy and bmi-tester, passes `--oversubscribe` through
`MPIEXEC_PREFLAGS`, and sets `BMI_TEST_MPI_REQUIRED=1`, so that no test is
skipped. The workflow runs in `NCAR/wrf_hydro_nwm_public` only: on its pull
requests and pushes to `main`, except those that change only `docs/`, and
when started by hand.
