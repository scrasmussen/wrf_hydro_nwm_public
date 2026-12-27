"""BMI ctests: the Python package bmi_wrf_hydro_nwm, class BmiWrfHydro.

usage: python3 bmi_test_python.py <check> [<expected value>...]

Like the other BMI test programs, it runs in a run directory (bmi_rundir.sh),
or in its parent for the checks registered FROM_PARENT, and prints
"BMI TEST PASSED: <check>" or "BMI TEST FAILED: <check>: <reason>". It finds
the package in src/CPL/BMI_cpl of this source tree, and the package finds the
C binding where WRF_HYDRO_BMI_LIB says. It exits with status 77, which ctest
counts as skipped, when numpy is missing, or bmipy or bmi-tester for the
checks that need them.
"""
import glob
import inspect
import os
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
PACKAGE_DIR = os.path.normpath(os.path.join(HERE, "..", "..", "..", "src", "CPL", "BMI_cpl"))
sys.path.insert(0, PACKAGE_DIR)

SKIPPED = 77
check_name = sys.argv[1] if len(sys.argv) > 1 else ""


def skip(reason):
    print(f"BMI TEST SKIPPED: {check_name}: {reason}", flush=True)
    sys.exit(SKIPPED)


try:
    import numpy as np
except ImportError:
    skip(f"{sys.executable} has no numpy")

from bmi_wrf_hydro_nwm import BmiWrfHydro  # noqa: E402

# The variables of the Croton NY case Gridded, with their types and units.
# The variables that update reads and computes are inputs and outputs.
INOUTS = {"sfcheadrt": "float32", "SMOIS": "float32", "SH2O": "float32", "TSLB": "float32"}
INPUTS = {"IVGTYP": "int32", "ISLTYP": "int32", "moddrain": "float32", **INOUTS}
OUTPUTS = {"soldrain": "float32", "infxsrt": "float32", "SNEQV": "float32", "SNOWH": "float32",
           "SFCRUNOFF": "float32", "UDRUNOFF": "float32", "ACCPRCP": "float32",
           "sfcheadsubrt": "float32", "zwattablrt": "float32", "streamflow": "float32",
           "HLINK": "float32", "QLateral": "float32", "RESHT": "float64", "QLAKEI": "float32",
           "QLAKEO": "float32", "z_gwsubbas": "float32", "qout_gwsubbas": "float32", **INOUTS}
UNITS = {"IVGTYP": "none", "ISLTYP": "none", "moddrain": "m h-1", "soldrain": "mm",
         "infxsrt": "mm", "sfcheadrt": "mm", "SNEQV": "mm", "SNOWH": "m", "SFCRUNOFF": "mm",
         "UDRUNOFF": "mm", "ACCPRCP": "mm", "SMOIS": "m3 m-3", "SH2O": "m3 m-3", "TSLB": "K",
         "sfcheadsubrt": "mm", "zwattablrt": "m", "streamflow": "m3 s-1", "HLINK": "m",
         "QLateral": "m3 s-1", "RESHT": "m", "QLAKEI": "m3 s-1", "QLAKEO": "m3 s-1",
         "z_gwsubbas": "mm", "qout_gwsubbas": "m3 s-1"}
UNKNOWN = "NOT_A_VARIABLE"


def fail(reason):
    print(f"BMI TEST FAILED: {check_name}: {reason}", flush=True)
    sys.exit(1)


def expect(condition, reason):
    if not condition:
        fail(reason)


def expect_raises(error, function, *args):
    """function(*args) raises error"""
    call = f"{function.__name__}{args!r}" if len(repr(args)) < 80 else function.__name__
    try:
        function(*args)
    except error:
        return
    except Exception as other:  # noqa: BLE001
        fail(f"{call} raised {type(other).__name__} ({other}), not {error.__name__}")
    fail(f"{call} did not raise {error.__name__}")


def arg(i, kind=float):
    try:
        return kind(sys.argv[2 + i])
    except (IndexError, ValueError):
        fail(f"expected value {i + 1} is missing or not a {kind.__name__}")


def initialized():
    model = BmiWrfHydro()
    model.initialize("")
    return model


def var_size(model, name):
    return model.get_grid_size(model.get_var_grid(name))


def land_shape(model):
    grid = model.get_var_grid("IVGTYP")
    return tuple(model.get_grid_shape(grid, np.empty(model.get_grid_rank(grid), np.int32)))


# --- the class ---

def check_bmipy_class():
    """BmiWrfHydro is a bmipy.Bmi, with all its methods and their arguments"""
    try:
        import bmipy
    except ImportError:
        skip(f"{sys.executable} has no bmipy")
    expect(issubclass(BmiWrfHydro, bmipy.Bmi), "BmiWrfHydro is not a bmipy.Bmi")
    expect(not BmiWrfHydro.__abstractmethods__,
           f"BmiWrfHydro does not implement {sorted(BmiWrfHydro.__abstractmethods__)}")
    for method in sorted(bmipy.Bmi.__abstractmethods__):
        ours = list(inspect.signature(getattr(BmiWrfHydro, method)).parameters)
        theirs = list(inspect.signature(getattr(bmipy.Bmi, method)).parameters)
        expect(ours == theirs, f"{method} takes {ours}, bmipy's takes {theirs}")
    BmiWrfHydro()


def check_component_name():
    """the name, before initialize"""
    name = BmiWrfHydro().get_component_name()
    expect(isinstance(name, str) and name.startswith("WRF-Hydro"),
           f"get_component_name gave {name!r}")


def check_var_names():
    model = initialized()
    for kind, expected in (("input", INPUTS), ("output", OUTPUTS)):
        names = getattr(model, f"get_{kind}_var_names")()
        count = getattr(model, f"get_{kind}_item_count")()
        expect(isinstance(names, tuple) and all(isinstance(n, str) for n in names),
               f"get_{kind}_var_names gave {names!r}, not a tuple of str")
        expect(len(names) == count, f"get_{kind}_var_names gave {len(names)} names, "
               f"get_{kind}_item_count {count}")
        expect(set(names) == set(expected), f"get_{kind}_var_names gave {names}")


def check_var_info():
    model = initialized()
    for name, dtype in {**INPUTS, **OUTPUTS}.items():
        var_type = model.get_var_type(name)
        expect(var_type == dtype, f"get_var_type('{name}') is {var_type!r}, not {dtype!r}")
        itemsize = model.get_var_itemsize(name)
        expect(itemsize == np.dtype(var_type).itemsize,
               f"get_var_itemsize('{name}') is {itemsize}, but a {var_type} has "
               f"{np.dtype(var_type).itemsize} bytes")
        nbytes = model.get_var_nbytes(name)
        expect(nbytes == itemsize * var_size(model, name),
               f"get_var_nbytes('{name}') is {nbytes}, not a value per node of its grid")
        expect(model.get_var_units(name) == UNITS[name],
               f"get_var_units('{name}') is {model.get_var_units(name)!r}")
        expect(model.get_var_location(name) == "node",
               f"get_var_location('{name}') is {model.get_var_location(name)!r}")
        expect(isinstance(model.get_var_grid(name), int), f"get_var_grid('{name}') is not an int")


def check_time():
    model = initialized()
    start, end = model.get_start_time(), model.get_end_time()
    step, units = model.get_time_step(), model.get_time_units()
    hours = float(os.environ["BMI_TEST_RUN_HOURS"])
    expect(all(isinstance(t, float) for t in (start, end, step)), "the times are not floats")
    expect(start == 0.0 and units == "s", f"the start time is {start} {units}, not 0 s")
    expect(end == start + hours * 3600, f"the end time is {end}, not {hours} hours after the start")
    expect(model.get_current_time() == start, "the current time is not the start time")
    model.update()
    expect(model.get_current_time() == start + step, "update did not advance one step")
    model.update_until(start + 3 * step)
    expect(model.get_current_time() == start + 3 * step, "update_until did not reach its time")
    expect_raises(RuntimeError, model.update_until, start + 3.5 * step)
    model.update_until(end)
    expect(model.get_current_time() == end, "update_until(end) did not reach the end")
    expect_raises(RuntimeError, model.update)


# --- values ---

def check_get_value():
    """get_value fills the array it is given, and returns it"""
    model = initialized()
    n = var_size(model, "IVGTYP")
    shape = land_shape(model)
    flat = np.full(n, -99, np.int32)
    expect(model.get_value("IVGTYP", flat) is flat, "get_value did not return dest")
    expect(np.all(flat != -99), "get_value did not fill dest")
    # a C-ordered array of the grid's shape holds the same values
    land = np.empty(shape, np.int32)
    expect(model.get_value("IVGTYP", land) is land, "get_value did not return a 2-D dest")
    expect(np.array_equal(land.reshape(-1), flat), "a 2-D dest got other values")
    # an array of another layout or a wider type is filled through a copy
    fortran = np.empty(shape, np.int32, order="F")
    expect(model.get_value("IVGTYP", fortran) is fortran, "get_value did not return dest")
    expect(np.array_equal(fortran, land), "a Fortran-ordered dest got its values in another order")
    wide = np.empty(n, np.int64)
    expect(model.get_value("IVGTYP", wide) is wide and np.array_equal(wide, flat),
           "an int64 dest did not get the values")
    drain = model.get_value("moddrain", np.empty(n, np.float32))
    as_double = model.get_value("moddrain", np.empty(n, np.float64))
    expect(np.array_equal(as_double, drain), "a float64 dest did not get the float32 values")
    # what does not fit fails before anything is written
    expect_raises(ValueError, model.get_value, "IVGTYP", np.empty(n - 1, np.int32))
    expect_raises(TypeError, model.get_value, "moddrain", np.empty(n, np.int32))
    expect_raises(TypeError, model.get_value, "IVGTYP", [0] * n)
    expect_raises(RuntimeError, model.get_value, UNKNOWN, flat)


def check_get_value_ptr():
    """get_value_ptr gives the model's own values: they are what get_value
    gives, writing to them changes the model's, and they follow update"""
    model = initialized()
    model.update()
    for name in ("IVGTYP", "moddrain", "streamflow"):
        values = model.get_value_ptr(name)
        n = var_size(model, name)
        expect(isinstance(values, np.ndarray) and values.shape == (n,)
               and values.dtype == np.dtype(model.get_var_type(name)),
               f"get_value_ptr('{name}') is not a flat array of the variable's type and size")
        expect(np.array_equal(values, model.get_value(name, np.empty(n, values.dtype))),
               f"get_value_ptr('{name}') and get_value('{name}') differ")
    drain = model.get_value_ptr("moddrain")
    saved = drain.copy()
    drain[:] = 0.25
    expect(np.all(model.get_value("moddrain", np.empty_like(saved)) == 0.25),
           "a value written to get_value_ptr's array is not in get_value")
    drain[:] = saved
    flow = model.get_value_ptr("streamflow")
    model.update()
    expect(np.array_equal(flow, model.get_value("streamflow", np.empty_like(flow))),
           "get_value_ptr's array of streamflow does not follow update")
    expect_raises(RuntimeError, model.get_value_ptr, UNKNOWN)
    # the model stores a soil variable in another order than get_value's
    expect_raises(RuntimeError, model.get_value_ptr, "SMOIS")


def check_at_indices():
    """0-based indices, as many values as indices"""
    model = initialized()
    n = var_size(model, "IVGTYP")
    full = model.get_value("IVGTYP", np.empty(n, np.int32))
    inds = np.array([0, 5, n - 1])
    dest = np.empty(3, np.int32)
    expect(model.get_value_at_indices("IVGTYP", dest, inds) is dest,
           "get_value_at_indices did not return dest")
    expect(np.array_equal(dest, full[inds]), "get_value_at_indices gave other values")
    some = model.get_value_at_indices("IVGTYP", np.empty(2, np.int32), [n - 1, 0])
    expect(np.array_equal(some, full[[n - 1, 0]]), "a list of indices gave other values")
    expect(model.get_value_at_indices("IVGTYP", np.empty(0, np.int32), []).size == 0,
           "no indices gave values")
    drain = model.get_value("moddrain", np.empty(n, np.float32))
    expect(np.array_equal(model.get_value_at_indices("moddrain", np.empty(3, np.float32), inds),
                          drain[inds]), "get_value_at_indices of a real variable gave other values")

    model.set_value_at_indices("IVGTYP", inds, full[inds] + 1)
    expected = full.copy()
    expected[inds] += 1
    expect(np.array_equal(model.get_value("IVGTYP", np.empty(n, np.int32)), expected),
           "set_value_at_indices did not set exactly the values at the indices")
    model.set_value_at_indices("IVGTYP", inds, full[inds])

    dest = np.full(1, -99, np.int32)
    for bad in ([n], [-1]):
        expect_raises(RuntimeError, model.get_value_at_indices, "IVGTYP", dest, bad)
        expect_raises(RuntimeError, model.set_value_at_indices, "IVGTYP", bad, [1])
    expect(dest[0] == -99, "a call with a bad index wrote to dest")
    expect(np.array_equal(model.get_value("IVGTYP", np.empty(n, np.int32)), full),
           "a call with a bad index changed the values")
    expect_raises(ValueError, model.get_value_at_indices, "IVGTYP", np.empty(2, np.int32), [0])
    expect_raises(ValueError, model.set_value_at_indices, "IVGTYP", [0, 1], [1])
    expect_raises(TypeError, model.get_value_at_indices, "IVGTYP", dest, [0.5])
    expect_raises(IndexError, model.get_value_at_indices, "IVGTYP", dest, [2 ** 40])
    expect_raises(RuntimeError, model.set_value_at_indices, "soldrain", [0], [1.0])


def check_set_value():
    model = initialized()
    n = var_size(model, "moddrain")
    saved = model.get_value("moddrain", np.empty(n, np.float32))
    model.set_value("moddrain", saved + 1)
    expect(np.array_equal(model.get_value("moddrain", np.empty(n, np.float32)), saved + 1),
           "set_value did not set the values")
    model.set_value("moddrain", np.full(n, 0.5))  # float64 values, stored as float32
    expect(np.all(model.get_value("moddrain", np.empty(n, np.float32)) == 0.5),
           "set_value did not store float64 values")
    model.set_value("moddrain", saved.reshape(land_shape(model)))
    expect(np.array_equal(model.get_value("moddrain", np.empty(n, np.float32)), saved),
           "set_value of a 2-D array of the grid's shape did not set the values")
    expect_raises(ValueError, model.set_value, "moddrain", saved[:-1])
    expect_raises(TypeError, model.set_value, "IVGTYP", np.full(n, 1.5))
    expect_raises(RuntimeError, model.set_value, "soldrain", np.zeros(n, np.float32))
    expect_raises(RuntimeError, model.set_value, UNKNOWN, saved)


# --- grids ---

def check_grid_land():
    """args: ny nx y0 x0 dy dx"""
    ny, nx = arg(0, int), arg(1, int)
    y0, x0, dy, dx = arg(2), arg(3), arg(4), arg(5)
    model = initialized()
    grid = model.get_var_grid("IVGTYP")
    expect(model.get_grid_type(grid) == "uniform_rectilinear", "the land grid is not uniform_rectilinear")
    expect(model.get_grid_rank(grid) == 2, "the land grid's rank is not 2")
    expect(model.get_grid_size(grid) == ny * nx, "get_grid_size is not ny * nx")
    for function, array, expected in (
            ("get_grid_shape", np.empty(2, np.int32), [ny, nx]),
            ("get_grid_shape", np.empty(2, np.int64), [ny, nx]),
            ("get_grid_spacing", np.empty(2), [dy, dx]),
            ("get_grid_origin", np.empty(2), [y0, x0]),
            ("get_grid_x", np.empty(nx), x0 + dx * np.arange(nx)),
            ("get_grid_y", np.empty(ny), y0 + dy * np.arange(ny))):
        result = getattr(model, function)(grid, array)
        expect(result is array, f"{function} did not return its array")
        expect(np.allclose(array, expected, rtol=0, atol=1e-3),
               f"{function} gave {array[:4]}..., expected {np.asarray(expected)[:4]}...")
    expect(model.get_grid_node_count(grid) == ny * nx, "get_grid_node_count is not ny * nx")
    # a grid of rank 2 has no z, and a rectilinear grid no edges or faces
    expect_raises(RuntimeError, model.get_grid_z, grid, np.empty(ny))
    expect_raises(RuntimeError, model.get_grid_edge_count, grid)
    expect_raises(RuntimeError, model.get_grid_edge_nodes, grid, np.empty(2, np.int32))
    expect_raises(RuntimeError, model.get_grid_nodes_per_face, grid, np.empty(0, np.int32))
    expect_raises(ValueError, model.get_grid_shape, grid, np.empty(3, np.int32))
    expect_raises(TypeError, model.get_grid_shape, grid, [0, 0])


def check_grid_channel():
    """args: n_nodes n_edges lat_min lat_max lon_min lon_max"""
    n_nodes, n_edges = arg(0, int), arg(1, int)
    lat_min, lat_max, lon_min, lon_max = arg(2), arg(3), arg(4), arg(5)
    model = initialized()
    grid = model.get_var_grid("streamflow")
    expect(model.get_grid_type(grid) == "unstructured", "the channel network is not unstructured")
    expect(model.get_grid_rank(grid) == 2, "the channel network's rank is not 2")
    expect(model.get_grid_size(grid) == n_nodes, "get_grid_size is not n_nodes")
    expect(model.get_grid_node_count(grid) == n_nodes, "get_grid_node_count is not n_nodes")
    expect(model.get_grid_edge_count(grid) == n_edges, "get_grid_edge_count is not n_edges")
    expect(model.get_grid_face_count(grid) == 0, "the channel network has faces")
    edge_nodes = np.full(2 * n_edges, -10, np.int32)
    expect(model.get_grid_edge_nodes(grid, edge_nodes) is edge_nodes,
           "get_grid_edge_nodes did not return its array")
    expect(np.all((edge_nodes >= 0) & (edge_nodes < n_nodes)),
           f"edge nodes range from {edge_nodes.min()} to {edge_nodes.max()}, not 0 to {n_nodes - 1}")
    x = np.full(n_nodes, np.nan)
    y = np.full(n_nodes, np.nan)
    expect(model.get_grid_x(grid, x) is x and model.get_grid_y(grid, y) is y,
           "get_grid_x or get_grid_y did not return its array")
    expect(np.all((x >= lon_min) & (x <= lon_max) & (y >= lat_min) & (y <= lat_max)),
           "a node is outside the basin")
    nodes_per_face = np.empty(0, np.int32)
    expect(model.get_grid_nodes_per_face(grid, nodes_per_face) is nodes_per_face,
           "get_grid_nodes_per_face did not return its array")
    expect(model.get_grid_face_nodes(grid, np.empty(0, np.int32)).size == 0, "face nodes without faces")
    expect_raises(RuntimeError, model.get_grid_z, grid, np.empty(n_nodes))
    expect_raises(RuntimeError, model.get_grid_shape, grid, np.empty(2, np.int32))


def check_grid_soil():
    """args: nz ny nx z...: the land grid's x and y, a z per layer"""
    nz, ny, nx = arg(0, int), arg(1, int), arg(2, int)
    z_expected = [arg(3 + k) for k in range(nz)]
    model = initialized()
    grid, land = model.get_var_grid("SMOIS"), model.get_var_grid("IVGTYP")
    expect(model.get_grid_type(grid) == "rectilinear", "the soil grid is not rectilinear")
    expect(model.get_grid_rank(grid) == 3, "the soil grid's rank is not 3")
    expect(model.get_grid_size(grid) == nz * ny * nx, "get_grid_size is not nz * ny * nx")
    shape = model.get_grid_shape(grid, np.empty(3, np.int32))
    expect(list(shape) == [nz, ny, nx], f"get_grid_shape gave {shape}, not [{nz}, {ny}, {nx}]")
    x, y, z = np.full(nx, np.nan), np.full(ny, np.nan), np.full(nz, np.nan)
    expect(model.get_grid_x(grid, x) is x and model.get_grid_y(grid, y) is y
           and model.get_grid_z(grid, z) is z, "get_grid_x, _y or _z did not return its array")
    expect(np.array_equal(x, model.get_grid_x(land, np.empty(nx))), "x differs from the land grid's")
    expect(np.array_equal(y, model.get_grid_y(land, np.empty(ny))), "y differs from the land grid's")
    expect(np.allclose(z, z_expected, rtol=0, atol=1e-6), f"get_grid_z gave {z}, not {z_expected}")
    expect_raises(RuntimeError, model.get_grid_spacing, grid, np.empty(3))
    expect_raises(RuntimeError, model.get_grid_origin, grid, np.empty(3))
    # get_value fills an array of the grid's shape, the layers first
    soil = model.get_value("SMOIS", np.empty((nz, ny, nx), np.float32))
    expect(soil.shape == (nz, ny, nx), "get_value did not fill a 3-D dest")
    flat = model.get_value("SMOIS", np.empty(nz * ny * nx, np.float32))
    expect(np.array_equal(soil.reshape(-1), flat, equal_nan=True), "a 3-D dest differs from a flat one")


# --- errors and the model's life ---

def check_errors():
    model = BmiWrfHydro()
    for function in (model.get_current_time, model.get_end_time, model.get_input_item_count,
                     model.get_input_var_names, model.update):
        expect_raises(RuntimeError, function)
    expect_raises(RuntimeError, model.get_var_grid, "IVGTYP")
    model.initialize("")
    for function in (model.get_var_grid, model.get_var_type, model.get_var_units,
                     model.get_var_itemsize, model.get_var_nbytes, model.get_var_location):
        expect_raises(RuntimeError, function, UNKNOWN)
    for function in (model.get_grid_rank, model.get_grid_size, model.get_grid_type,
                     model.get_grid_node_count):
        expect_raises(RuntimeError, function, 99)
    expect_raises(RuntimeError, model.get_grid_shape, 99, np.empty(2, np.int32))
    expect_raises(RuntimeError, model.get_grid_x, -1, np.empty(2))


def check_finalize():
    """finalize returns, and the process goes on without the model"""
    model = initialized()
    model.update()
    expect(model.finalize() is None, "finalize returned a value")
    expect_raises(RuntimeError, model.update)
    expect_raises(RuntimeError, BmiWrfHydro().initialize, "")


def check_config_file():
    """FROM_PARENT: the model runs in its run directory, wherever the host is"""
    run_dir = os.environ["BMI_TEST_RUN_DIR"]
    host = os.getcwd()
    run_path = os.path.join(host, run_dir)

    def outputs():
        return len(glob.glob(os.path.join(run_path, "*.LDASOUT_DOMAIN1")))

    model = BmiWrfHydro()
    expect_raises(RuntimeError, model.initialize, "no_such_directory")
    expect(os.getcwd() == host, "a failed initialize changed the current directory")
    model.initialize(run_dir)
    expect(os.getcwd() == host, "initialize changed the current directory")
    n_outputs = outputs()
    model.update()
    expect(os.getcwd() == host, "update changed the current directory")
    expect(outputs() == n_outputs + 1, "update did not write its output in the run directory")
    # the host may change directory between calls, as bmi-tester does
    os.chdir("/")
    model.update()
    expect(os.getcwd() == "/", "update changed the current directory")
    expect(outputs() == n_outputs + 2, "update called from / did not write in the run directory")
    model.finalize()
    expect(os.getcwd() == "/", "finalize changed the current directory")


def check_bmi_tester():
    """bmi-tester (https://github.com/csdms/bmi-tester) passes, through
    bmi_tester_adapter.BmiWrfHydroOnce"""
    try:
        import bmi_tester  # noqa: F401
    except ImportError:
        skip(f"{sys.executable} has no bmi_tester")
    run_dir = os.getcwd()
    os.makedirs("bmi_tester_tmp", exist_ok=True)
    os.makedirs("bmi_tester_manifest", exist_ok=True)  # an empty manifest
    env = dict(os.environ)
    env["PYTHONPATH"] = os.pathsep.join(
        [PACKAGE_DIR, HERE] + ([env["PYTHONPATH"]] if env.get("PYTHONPATH") else []))
    env["WRF_HYDRO_BMI_RUN_DIR"] = run_dir
    env["TMPDIR"] = os.path.join(run_dir, "bmi_tester_tmp")  # pytest's temporary directories
    env["PYTEST_ADDOPTS"] = "-p no:cacheprovider"
    env["PYTHONDONTWRITEBYTECODE"] = "1"
    command = [sys.executable, "-m", "bmi_tester", "bmi_tester_adapter:BmiWrfHydroOnce",
               "--root-dir", ".", "--config-file", "namelist.hrldas",
               "--manifest", "bmi_tester_manifest"]
    print("running", " ".join(command), flush=True)
    status = subprocess.run(command, env=env).returncode
    expect(status == 0, f"bmi-tester exited with status {status}")


CHECKS = {name[len("check_"):]: function for name, function in globals().items()
          if name.startswith("check_")}

if __name__ == "__main__":
    if check_name not in CHECKS:
        fail(f"unknown check; the checks are {', '.join(sorted(CHECKS))}")
    print(f"BMI TEST START: {check_name}", flush=True)
    CHECKS[check_name]()
    print(f"BMI TEST PASSED: {check_name}", flush=True)
