# WRF-Hydro BMI ctests

These tests check WRF-Hydro's Basic Model Interface (BMI) against the
[BMI 2.0 specification](https://bmi.csdms.io/en/stable/bmi.spec.html), using
the Croton NY test case: mostly its Gridded variant, and Reach, ReachLakes
and NWM for the channel network with reach routing. They are built when
WRF-Hydro is configured with `-DBMI=ON`.

## Running them

```bash
cmake -S . -B build -DBMI=ON          # add -DBMI_RUNTIME_CHECKS=ON, see below
make -C build -j 4
cd build
ctest -L bmi                          # everything, about 5 minutes on one core
ctest -L bmi -j 4                     # the same, 4 at a time: about 1.5 minutes
ctest -L mpi                          # the tests on several MPI processes (below)
ctest -R bmi.time                     # one group of checks
ctest -R bmi.var_info.units.soldrain -V   # one check, showing its output
ctest -L xfail -N                     # list the checks that reproduce known bugs
ctest -L F5 -N                        # list the checks for one bug
```

The first test, `bmi.setup.croton`, downloads the Croton case into
`build/tests` (it reuses `croton_NY_training_example_v5.4.tar.gz` if that file
is already there) and extracts it into `build/Run/example_case`. It does not
change the namelists in `build/Run`.

Each check runs in its own fresh run directory,
`build/tests/ctests/bmi/rundirs/<test name>`, made by `bmi_rundir.sh` from the
Gridded variant, or from another one for the checks whose names end in
`.reach`, `.reachlakes` or `.nwm`. The run is 6 hours long. When a check
fails, its output (`ctest --output-on-failure`, or `-V`) has the model's
messages, and the run directory the model's output files.

## Known bugs

The bug ids (F2, C1, M1, ...) are the ones in `PLAN.md` at the top of the
repository. A check that reproduces a known bug is registered with
`KNOWN_BUGS <id>...` in `CMakeLists.txt`. That marks it `WILL_FAIL` and gives it
the labels `xfail` and the ids, so it passes while the bug is there.

When a fix makes such a check pass, ctest reports it as failed. Remove its
`KNOWN_BUGS` entry then. When no `KNOWN_BUGS` entries are left, the BMI
behaves as these tests expect.

## The tests

| Program | Checks |
|---|---|
| `bmi_test_control.f90` | `initialize`, `update` and `finalize`; `config_file` names the run directory, `namelist.hrldas` or a file of settings, and must fail for anything else |
| `bmi_test_time.f90` | start, end, step and units; `update` and `update_until`, including the calls that must fail |
| `bmi_test_model_info.f90` | component name, input and output names and counts |
| `bmi_test_var_info.f90` | type, units, item size, bytes, location and grid of each variable |
| `bmi_test_get_set.f90` | `get_value`, `set_value`, the `*_at_indices` variants and `get_value_ptr`; outputs refuse `set_value`; the deprecated name `qlink1` |
| `bmi_input_affects_update.sh` | an input set before `update` changes the outputs: runs `bmi_test_get_set affects_update` unchanged, unchanged again, and with the input changed, and compares the outputs they wrote |
| `bmi_test_errors.f90` | bad names, grid ids, buffer sizes (also for the grid functions) and indices must give `BMI_FAILURE` |
| `bmi_test_grid.f90` | the land grid's shape, spacing, origin and coordinates, also without its coordinates file; the channel network's nodes, edges and coordinates, with gridded and with reach routing; the grid functions that do not apply to a grid fail |
| `bmi_test_parallel.f90` | a host program that owns MPI: it passes a communicator or not, keeps MPI after `finalize`, runs WRF-Hydro on some of its processes; `parallel_initialize` refuses bad calls; the partition functions are unsupported |
| `bmi_mpi_partition.sh` | on two MPI processes, each has a part of each grid of a run on one process (below) |
| `bmi_test_c_api.c` | the C binding, `libbmi_wrf_hydro_nwm_bind_c` |
| `bmi_regression_vs_standalone.sh` | a full run: `wrf_hydro_bmi` must write exactly the files `wrf_hydro` writes, on one MPI process and on two |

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
longer, so `ctest -L bmi -j 4` takes about 4 minutes.

`bmi_mpi_partition.sh` runs `bmi_test_parallel dump` on one process and on two,
with each variant of the Croton case. The dump lists every land cell, channel
node and edge of a process, located by its coordinates and with the values of
the variables there. The script checks that each land cell is on exactly one
process, with the same values as on one process, and that the channel nodes and
edges are those of the run on one process. With gridded routing a process also
has the channel cells of its halo, so some nodes are on both processes, with the
same values; with reach routing each reach is on one process, and the edges
between processes are missing.

## Runtime checks

Configure with `-DBMI_RUNTIME_CHECKS=ON` to compile the BMI layer and these
tests with array bounds, shape and pointer checks, tracebacks and compiler
warnings. The rest of the model is compiled as usual, with its warnings off
(`-w`).

With the checks, a bug that writes or reads past the end of an array shows up
as a runtime error, such as `forrtl: severe (408)` with exit status 152,
instead of a wrong status or a silent overwrite.

## Not covered yet

- The Python package in `src/CPL/BMI_cpl/bmi_wrf_hydro_nwm`, which needs numpy.

`PLAN.md` says when each of these is added.
