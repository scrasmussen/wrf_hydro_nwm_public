# WRF-Hydro BMI Coupling
The [Basic Model Interface](https://bmi.readthedocs.io/en/stable/) ([BMI](https://github.com/csdms/bmi)) is a standardized set of control and query functions.
This allows for different models to use the BMI functions to couple and interact together.

See [readthedocs BMI documentation](https://wrf-hydro.readthedocs.io/en/latest/appendices.html#a20-introduction-to-the-basic-model-interface-bmi)
  for instructions on building and running WRF-Hydro BMI.

`bmi.f90`, the BMI's Fortran specification (module `bmif_2_0`, MIT licensed
by CSDMS), is an unmodified copy of `bmi.f90` of
[csdms/bmi-fortran v2.0.3](https://github.com/csdms/bmi-fortran/blob/v2.0.3/bmi.f90),
so a host written against upstream's `bmif_2_0` can use WRF-Hydro's type. The
ctest `bmi.spec.matches_upstream` checks that it stays unmodified. To move to
a newer release, copy its `bmi.f90` and put its SHA-256 in
`tests/ctests/bmi/CMakeLists.txt`.


### Initialize, time and finalize
- `initialize(config_file)` takes the run directory, or a file in it:
  `namelist.hrldas`, or a file of BMI settings (below). An empty string, or
  the old placeholder `"no config file"`, means the current directory. The
  model reads `namelist.hrldas` and `hydro.namelist` in the run directory and
  writes its output files there. So `initialize`, `update` and `finalize` go
  to the run directory while they run, and back to the host's directory
  before they return: the host may change directory between calls.
- In the same way they run the model in `wrf_hydro`'s floating-point mode,
  and give the host its own back. Built with `-ftz`, as Intel builds are,
  `wrf_hydro`'s main program flushes denormal numbers to zero; a host's main
  program in C or Python need not. CMake defines `BMI_FLUSH_DENORMALS` for
  `bmi_wrf_hydro_nwm.f90` when the Fortran flags have `-ftz`.
- A settings file holds the namelist group `&wrf_hydro_bmi`, with two
  settings, both `.false.` by default:
  - `diag_files` sends the model's messages to the files `diag_hydro.<rank>`,
    as standalone `wrf_hydro` does. Without it they go to standard output,
    and the BMI leaves the host's standard output alone.
  - `forcing_from_bmi` starts the forcing mode (below): the land model takes
    its forcing from the host instead of the LDASIN files.

  ```
  &wrf_hydro_bmi
    diag_files = .true.
    forcing_from_bmi = .true.
  /
  ```
- Times are in seconds since the start of the run: `get_time_units` returns
  `s`. The start time is 0, the time step is `NOAH_TIMESTEP` of
  `namelist.hrldas`, and the end time is the run's number of land model steps
  times the step. `update_until` takes a time a whole number of steps ahead,
  up to the end time.
- A process holds one WRF-Hydro: the model keeps its state in module
  variables. A second `initialize`, even of another object, fails, and so
  does an `initialize` after `finalize`.
- On a fatal error, such as a missing input file, the model stops the
  process, as standalone `wrf_hydro` does. The BMI cannot turn those errors
  into `BMI_FAILURE`.

### MPI
WRF-Hydro always runs under MPI, on one process or several.
- Without `parallel_initialize`, WRF-Hydro runs on a copy of
  `MPI_COMM_WORLD`. If the host has not initialized MPI, `initialize` does,
  and `finalize` then finalizes it.
- `parallel_initialize(comm)`, before `initialize`, makes WRF-Hydro run on a
  copy of `comm`, which can hold some of the processes only. The host must
  have initialized MPI, and keeps it: `finalize` frees WRF-Hydro's copy and
  leaves MPI running. A host that uses `mpi_f08` passes `comm%MPI_VAL`.
- Each process's grids are its own part of the model's grids. The land grid
  is split into blocks of whole cells, each cell on one process, and the
  coordinates of a block tell where it lies; so is the soil grid. A process's
  part of the routing grid is its block and its halo, one routing cell wide
  along the sides it shares with another process: the halo's cells are on two
  processes, with the same values. With gridded routing a process also has
  the channel cells of its halo, which are likewise on two processes. With
  reach routing each reach is on one process, and the edges to reaches on
  other processes are missing. Every process has every lake. A groundwater
  bucket is on each process that has some of its basin, with the same values,
  or, with `UDMP_OPT = 1`, on the process of its reach.
- The partition functions of the parallel extension
  (`get_grid_partition_range`, `get_grid_global_node_nr` and the like) are not
  supported: no specification defines them. They return `BMI_FAILURE` and
  fill their outputs with -1. `get_grid_partition_size` is `get_grid_size`.


### C and Python
- `libbmi_wrf_hydro_nwm_bind_c.so` (`bmi_wrf_hydro_nwm_bind_c*.f90`) has the
  functions of the BMI C specification,
  [csdms/bmi-c](https://github.com/csdms/bmi-c), without their `self`: the
  library holds the process's one model. `bmi_wrf_hydro_nwm.h` declares them.
  Besides the generic `get_value`, `set_value`, `get_value_ptr` and
  `*_at_indices`, which take `void` pointers, there are typed variants:
  `get_value_int`, `get_value_float`, `get_value_double` and so on.
- C conventions: names are NUL-terminated strings. A string comes back in a
  buffer of `BMI_MAX_*_NAME` bytes, and `get_input_var_names` and
  `get_output_var_names` fill an array of `get_*_item_count` pointers, each to
  such a buffer. `get_var_type` gives `int`, `float` or `double`. Indices are
  0-based, and come with their number, `count`. `get_value_ptr` gives the
  address of the model's values, valid until `finalize`.
- The caller allocates every array, and the library writes exactly as many
  values as the result has, so the caller must size them as the C layer
  counts: `get_grid_rank` values for the shape, spacing and origin; for `x`
  and `y`, one per column or row of a rectilinear grid and one per node of
  others (`coordinate_count`); `2 * get_grid_edge_count` edge nodes; the sum
  of `get_grid_nodes_per_face` for the face connectivity
  (`face_connectivity_count`).
- The Python package `bmi_wrf_hydro_nwm` has the class `BmiWrfHydro`, which
  implements `bmipy.Bmi` (and subclasses it when `bmipy` is installed) on the
  library with `ctypes`. It needs NumPy. It works out each array's size as the
  C layer does, checks the caller's array, fills it and returns it; it raises
  `RuntimeError` when the model returns `BMI_FAILURE`. `get_var_type` gives
  NumPy's names: `int32`, `float32`, `float64`. The library is the file that
  `WRF_HYDRO_BMI_LIB` names, or `../lib`, the source tree's `build/lib`, or the
  loader's path.
- `parallel_initialize` is Fortran only: through C and Python, WRF-Hydro runs
  on a copy of `MPI_COMM_WORLD`.
- With Intel's compilers the library carries its own, hidden, copy of Intel's
  math library, `libimf.a` (see `CMakeLists.txt`). A shared library's calls to
  `sinf`, `expf`, `pow` and the like go to the first library in the process
  that defines them. A Python process has glibc's `libm` loaded before this
  library, and glibc's functions round some results differently from Intel's,
  which `wrf_hydro` uses: that alone changed a run from its first hour.


### Variables exposed to the BMI
The variables and grids are listed in one place, the registry in
`bmi_wrf_hydro_nwm_registry.f90`; every BMI function looks them up there. A
variable is available between `initialize` and `finalize`, and only if the
run allocates it.

| Name            | Grid | Type    | Units   | Role   | Model array |
|-----------------|------|---------|---------|--------|-------------|
| `IVGTYP`        | 0    | integer | none    | input  | land cover category, looked up on every land model step |
| `ISLTYP`        | 0    | integer | none    | input  | soil category, looked up on every land model step |
| `moddrain`      | 0    | real    | m h-1   | input  | water flux from a groundwater model into the bottom soil layer |
| `soldrain`      | 0    | real    | mm      | output | drainage out of the bottom of the soil column in the last step |
| `GLACT`         | 0    | real    | m       | output | glacier thickness, only with Crocus |
| `infxsrt`       | 0    | real    | mm      | output | infiltration excess: water the soil did not take in the last step |
| `sfcheadrt`     | 0    | real    | mm      | both   | surface water depth, which the land model takes in on its next step |
| `SNEQV`         | 0    | real    | mm      | output | snow water equivalent (`state%SNOW`) |
| `SNOWH`         | 0    | real    | m       | output | snow depth (`state%SNOWH`) |
| `SFCRUNOFF`     | 0    | real    | mm      | output | surface runoff, accumulated over the run: from 0, or from the restart file's value unless `RSTRT_SWC = 1` |
| `UDRUNOFF`      | 0    | real    | mm      | output | underground runoff, accumulated in the same way |
| `ACCPRCP`       | 0    | real    | mm      | output | precipitation, accumulated in the same way |
| `T2D`, `Q2D`, `U2D`, `V2D`, `PSFC`, `LWDOWN`, `SWDOWN`, `RAINRATE` | 0 | real | K, kg kg-1, m s-1, m s-1, Pa, W m-2, W m-2, mm s-1 | input | the forcing, only in the forcing mode: the driver's `bmi_T2D`, ... |
| `SMOIS`         | 1    | real    | m3 m-3  | both   | soil moisture, liquid and frozen, per layer |
| `SH2O`          | 1    | real    | m3 m-3  | both   | liquid soil moisture, per layer |
| `TSLB`          | 1    | real    | K       | both   | soil temperature, per layer |
| `sfcheadsubrt`  | 2    | real    | mm      | output | surface water depth on the routing grid, as in the RTOUT files |
| `zwattablrt`    | 2    | real    | m       | output | depth to the saturated soil, as in the RTOUT files |
| `streamflow`    | 3    | real    | m3 s-1  | output | channel flow, as in the CHRTOUT files: `RT_DOMAIN(1)%QLINK(:,1)` |
| `HLINK`         | 3    | real    | m       | output | channel water depth, CHRTOUT's `head`; with `channel_option` 2 or 3 |
| `velocity`      | 3    | real    | m s-1   | output | channel flow velocity; with Muskingum-Cunge routing (`channel_option` 2) only |
| `QLateral`      | 3    | real    | m3 s-1  | output | lateral inflow into the channel, CHRTOUT's `q_lateral` |
| `RESHT`         | 4    | double  | m       | output | lake water surface elevation, LAKEOUT's `water_sfc_elev` |
| `QLAKEI`        | 4    | real    | m3 s-1  | output | lake inflow |
| `QLAKEO`        | 4    | real    | m3 s-1  | output | lake outflow |
| `z_gwsubbas`    | 5    | real    | mm, or m | output | water level in the bucket, GWOUT's `depth`: metres with `UDMP_OPT = 1`, which keeps it in metres |
| `qout_gwsubbas` | 5    | real    | m3 s-1  | output | outflow from the bucket into the channel |

- An input can be set with `set_value` and is used by the next `update`. An
  output is computed by `update`, so `set_value` refuses it. A variable that
  is both is computed by `update` and read by the next one: a value set in
  between is used. `get_value` reads all of them, and `get_value_ptr` returns
  a pointer into the model array, but for the soil variables (below).
- An input is listed only if setting it changes what the next `update`
  computes; `bmi.get_set.affects_update.<name>` checks that. The others stay
  outputs: the snow states are layered, and a new `SNEQV` would not match
  its layers; lakes and buckets are shared between MPI processes after each
  step; `sfcheadsubrt` is overwritten from `sfcheadrt`, and `zwattablrt` is
  diagnostic.
- `moddrain` is a flux in metres per hour; negative values count as 0.
- `qlink1`, the old name of `streamflow`, still works for one release, with
  a warning the first time it is used. It is not listed. `qlink2` is gone: it
  held no more than `qlink1`.

| Grid | What            | Type                  | Rank | Geometry                                                    |
|------|-----------------|-----------------------|------|-------------------------------------------------------------|
| 0    | land model grid | `uniform_rectilinear` | 2    | shape `[south_north, west_east]`; spacing `[DY, DX]` in m; origin and `x`, `y` in projected m |
| 1    | soil layers     | `rectilinear`         | 3    | shape `[soil layers, south_north, west_east]`; the land grid's `x` and `y`; `z` the depth of each layer's middle, in m, negative down |
| 2    | routing grid    | `uniform_rectilinear` | 2    | the terrain routing grid of `Fulldom_hires.nc`, `AGGFACTRT` times finer than the land grid; spacing, origin and `x`, `y` in projected m |
| 3    | channel network | `unstructured`        | 2    | a node per channel cell (gridded routing) or reach (reach routing); `x`, `y` in degrees east and north; an edge from each node to the node downstream; no faces |
| 4    | lakes and reservoirs | `unstructured`   | 2    | a node per lake, at the longitude and latitude of `LAKEPARM`; no edges or faces |
| 5    | groundwater buckets | `unstructured`    | 2    | a node per bucket: at the middle of its basin in `GWBASINS.nc`, or with `UDMP_OPT = 1` at its reach; no edges or faces |

The ids are fixed, so variables on the same grid share an id. A run has a
grid only if it has a variable on it: grids 0 and 1 always, grid 2 with
subsurface or overland routing, grid 3 with channel routing, grid 4 with
lakes, grid 5 with groundwater buckets. Values come flattened, with
`west_east` varying fastest, then `south_north`, then the soil layers. The
`*_at_indices` functions take indices into the flattened values, counted
from 1 in Fortran and from 0 in C and Python.

- The land grid's nodes are the cell centres. `get_grid_origin` is `[y, x]`
  of the south-west one, and `get_grid_x` and `get_grid_y` give one
  ascending value per column and per row. The coordinates come from
  `LAND_SPATIAL_META_FLNM` in `hydro.namelist`, as for the LDASOUT files,
  and are in that file's projection. Without that file, `get_grid_spacing`
  still works, while the origin and the coordinates fail.
- The channel network's `get_grid_edge_nodes` gives, for each edge, the
  0-based ids of its upstream and downstream nodes. A node without an edge
  downstream is an outlet; with gridded routing, a channel cell that flows
  into a lake is one too. With reach routing and lakes, a reach that flows
  into a lake has its edge to the lake's outlet reach, as the model routes it.
- The soil variables are stored `(west_east, soil layer, south_north)`, the
  layers between `x` and `y`. `get_value` and the
  other functions put them in the grid's order, by computing each value's
  place in the model array (`storage_index` in the registry), and
  `get_value_ptr` fails for them: no pointer can show them in that order.
  The soil grid's `z` comes from the layer thicknesses, `soil_thick_input` of
  `namelist.hrldas` (the driver's `DZS`): -0.05, -0.25, -0.7 and -1.5 m for
  Croton's 0.1, 0.3, 0.6 and 1 m layers.
- The routing grid's coordinates come from the `x` and `y` of the file
  `GEO_FINEGRID_FLNM` (`Fulldom_hires.nc`), ascending as for the land grid;
  the file stores `y` north first. Its cells cover the land grid's exactly.
- Lakes and buckets are nodes without edges. BMI's documentation names a
  grid type `points`, but without defining it, and bmi-tester rejects it,
  while it accepts an `unstructured` grid without edges.
- A bucket's longitude and latitude are the middle of its basin's land cells
  (the mean of their unit vectors, from `lat_lsm` and `lon_lsm`), summed over
  the processes with `MPI_Allreduce`; with `UDMP_OPT = 1`, those of its reach.
- `get_grid_z` works for the soil grid and fails for the others. The shape is
  for the structured grids, the spacing and origin for the uniform ones, and
  the edge and face functions for the unstructured ones; elsewhere they
  fail. `get_grid_node_count` works for all.
- As with every function that fills an array, the caller allocates the
  arrays of `get_grid_shape` (`get_grid_rank` values), `get_grid_x`,
  `get_grid_y` and `get_grid_z`: for a structured grid, a value per column
  for `x`, per row for `y` and per layer for `z`; for an unstructured grid,
  a value per node. An array of another size gives `BMI_FAILURE`, and a
  function that fails fills its array with -1. (Before the BMI followed
  upstream's `bmif_2_0`, these functions allocated their arrays themselves.)
- Under MPI each process describes its own part of a grid. A process has
  the land and soil cells of its block, each on one process, and the
  routing cells of its block and of its halo, one routing cell wide; the
  halo's cells are on two processes, with the same values. A bucket whose
  basin spans processes is on each of them, with the same values. Every
  process has every lake.

### The forcing mode
With `forcing_from_bmi = .true.` in the settings file, the
land model takes its forcing from the host: the inputs `T2D`, `Q2D`, `U2D`,
`V2D`, `PSFC`, `LWDOWN`, `SWDOWN` and `RAINRATE`, named, and in the units of,
the fields of the LDASIN files. Without the setting the run has none of them.
- `initialize` allocates the driver's arrays `bmi_T2D` to `bmi_RAINRATE`
  (`module_NoahMP_hrldas_driver.F`), filled with `FORCING_UNSET`, and sets the
  driver's `forcing_from_bmi`. `land_driver_exe` then copies them where the
  file forcing goes, instead of reading the files, and goes on as after a
  read (`goto 991`): the same conversions follow, such as specific humidity
  to mixing ratio.
- `update` fails, without running, while a value of any of them is unset.
  The forcing keeps its values until the host sets it again.
- `RAINRATE` is all precipitation, liquid and frozen. The land model splits
  it into rain and snow by the air temperature (`PCP_PARTITION_OPTION` 1 to
  3). Option 4 takes the frozen part from the forcing, which the BMI has not:
  all of it falls as rain then, with a warning.
- The LDASIN files can also give LAI and the vegetation fraction; in the
  forcing mode the model keeps those it has, and does not read the
  supplementary precipitation files of `FORC_TYP` 5 to 7. With `FORC_TYP` 8,
  9 or 10 the land model does not run, so the setting is ignored, with a
  warning.
- With `FORC_TYP` 1, 2, 5, 6 or 7 the model keeps the precipitation it reads
  within 0 and 0.138889 mm s-1 (500 mm h-1); it takes the host's as it is.
- `bmi.forcing.replay_vs_standalone` checks the mode: a host that sets the
  forcing that the LDASIN files give, as the model reads them, gets exactly
  the files that `wrf_hydro` writes, with the forcing files moved out of the
  model's reach. Croton reads a file on every step (`FORCING_TIMESTEP` =
  `NOAH_TIMESTEP`). With a shorter land step, the standalone model converts
  the humidity again on each step without a file, so the
  two would differ.

### Exposing Additional Variables
To expose another WRF-Hydro variable, add one registry entry and one accessor
case:

1. Give the model array the `TARGET` attribute where it is declared, so the
   BMI can point into it. (A component of `RT_DOMAIN` needs none: the
   derived type's array is a target already.)
2. In `bmi_wrf_hydro_nwm_registry.f90`, add an entry to `VARIABLES` (name,
   grid, type, units as UDUNITS writes them, location, role, `.true.` to
   list it, and a description) and raise `N_VARS`.
3. In the same file, add a `case` for the name to `var_values`, pointing the
   view at the model array when it is allocated. A soil variable stored
   `(x, layer, y)` also sets the view's `xzy_shape`, as `SMOIS` does.

Its metadata, the input and output lists, `get_value`, `set_value`, the
`*_at_indices` functions and `get_value_ptr` then all work for it. A variable
on a grid the registry does not have yet also needs the grid: an id, and a
case in `describe_grids`.

Then add the variable to the tables here and in the user guide
(`docs/userguide/appendices.rest`, section A20.5), and to the BMI tests:
`EXPOSED_VARS` in `tests/ctests/bmi/bmi_test_utils.f90`; `bmi_inputs` or
`bmi_outputs` in `tests/ctests/bmi/CMakeLists.txt` (and `bmi_reordered` for
a soil variable), a units check there, and a `matches_file` check if a
restart file holds it; and `INPUTS` or `OUTPUTS`, and `UNITS`, in
`tests/ctests/bmi/bmi_test_python.py`.


## License
BMI is open source software released under the [MIT License](LICENSE.txt).
