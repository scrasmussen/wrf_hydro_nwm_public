# WRF-Hydro BMI Coupling
The [Basic Model Interface](https://bmi.readthedocs.io/en/stable/) ([BMI](https://github.com/csdms/bmi)) is a standardized set of control and query functions.
This allows for different models to use the BMI functions to couple and interact together.

See [readthedocs BMI documentation](https://wrf-hydro.readthedocs.io/en/latest/appendices.html#a20-introduction-to-the-basic-model-interface-bmi)
  for instructions on building and running WRF-Hydro BMI.


### Initialize, time and finalize
- `initialize(config_file)` takes the run directory, or a file in it:
  `namelist.hrldas`, or a file of BMI settings (below). An empty string, or
  the old placeholder `"no config file"`, means the current directory. The
  model reads `namelist.hrldas` and `hydro.namelist` in the run directory and
  writes its output files there, so `initialize` makes the run directory the
  current directory of the whole process, and leaves it so.
- A settings file holds the namelist group `&wrf_hydro_bmi`. Its one setting,
  `diag_files` (default `.false.`), sends the model's messages to the files
  `diag_hydro.<rank>`, as standalone `wrf_hydro` does. Without it they go to
  standard output, and the BMI leaves the host's standard output alone.

  ```
  &wrf_hydro_bmi
    diag_files = .true.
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
  coordinates of a block tell where it lies. With gridded routing a process
  also has the channel cells of its halo, one routing cell wide along the
  sides it shares with another process: those nodes are on two processes,
  with the same values. With reach routing each reach is on one process, and
  the edges to reaches on other processes are missing.
- The partition functions of the parallel extension
  (`get_grid_partition_range`, `get_grid_global_node_nr` and the like) are not
  supported: no specification defines them. They return `BMI_FAILURE` and
  fill their outputs with -1. `get_grid_partition_size` is `get_grid_size`.


### Variables exposed to the BMI
The variables and grids are listed in one place, the registry in
`bmi_wrf_hydro_nwm_registry.f90`; every BMI function looks them up there. A
variable is available between `initialize` and `finalize`, and only if the
run allocates it.

| Name         | Grid | Type    | Units  | Role   | Model array                                                  |
|--------------|------|---------|--------|--------|--------------------------------------------------------------|
| `IVGTYP`     | 0    | integer | none   | input  | land cover category, looked up on every land model step      |
| `ISLTYP`     | 0    | integer | none   | input  | soil category, looked up on every land model step            |
| `moddrain`   | 0    | real    | m h-1  | input  | water flux from a groundwater model into the bottom soil layer |
| `soldrain`   | 0    | real    | mm     | output | drainage out of the bottom of the soil column in the last step |
| `GLACT`      | 0    | real    | m      | output | glacier thickness, only with Crocus                          |
| `streamflow` | 3    | real    | m3 s-1 | output | channel flow, as in the CHRTOUT files: `RT_DOMAIN(1)%QLINK(:,1)`, one value per channel node |

- An input can be set with `set_value` and is used by the next `update`. An
  output is computed by `update`, so `set_value` refuses it. `get_value`
  reads both, and `get_value_ptr` returns a pointer into the model array.
- `moddrain` is a flux in metres per hour; negative values count as 0.
- `qlink1`, the old name of `streamflow`, still works for one release, with
  a warning the first time it is used. It is not listed. `qlink2` is gone: it
  held no more than `qlink1`.

| Grid | What            | Type                  | Rank | Geometry                                                    |
|------|-----------------|-----------------------|------|-------------------------------------------------------------|
| 0    | land model grid | `uniform_rectilinear` | 2    | shape `[south_north, west_east]`; spacing `[DY, DX]` in m; origin and `x`, `y` in projected m |
| 3    | channel network | `unstructured`        | 2    | a node per channel cell (gridded routing) or reach (reach routing); `x`, `y` in degrees east and north; an edge from each node to the node downstream; no faces |

The ids are fixed, so variables on the same grid share an id. Ids 1, 2, 4
and 5 are kept for the soil layers, the routing grid, lakes and reservoirs,
and the groundwater buckets. Values come flattened, with `west_east` varying
fastest.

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
- No grid has a `z`, so `get_grid_z` fails. The shape, spacing and origin
  are for the land grid, the edge and face functions for the channel
  network; elsewhere they fail. `get_grid_node_count` works for both.
- Under MPI each process describes its own part of a grid.

### Exposing Additional Variables
To expose another WRF-Hydro variable, add one registry entry and one accessor
case:

1. Give the model array the `TARGET` attribute where it is declared, so the
   BMI can point into it.
2. In `bmi_wrf_hydro_nwm_registry.f90`, add an entry to `VARIABLES` (name,
   grid, type, units as UDUNITS writes them, location, role, `.true.` to
   list it, and a description) and raise `N_VARS`.
3. In the same file, add a `case` for the name to `var_values`, pointing the
   view at the model array when it is allocated.

Its metadata, the input and output lists, `get_value`, `set_value`, the
`*_at_indices` functions and `get_value_ptr` then all work for it. A variable
on a grid the registry does not have yet also needs the grid: an id, and a
case in `describe_grids`.

Then add the variable to the tables here and in the user guide
(`docs/userguide/appendices.rest`, section A20.5), and to the BMI tests:
`EXPOSED_VARS` in `tests/ctests/bmi/bmi_test_utils.f90`, `bmi_inputs` or
`bmi_outputs` in `tests/ctests/bmi/CMakeLists.txt`, and a units check there.


## License
BMI is open source software released under the [MIT License](LICENSE.txt).
