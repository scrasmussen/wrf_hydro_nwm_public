"""Python access to WRF-Hydro's BMI through its C binding.

The functions call libbmi_wrf_hydro_nwm_bind_c.so with ctypes. Each raises
RuntimeError when the model returns BMI_FAILURE.

The library is the file named by the environment variable WRF_HYDRO_BMI_LIB
if that is set. Otherwise it is looked for in ../lib (relative to the current
directory, as when running from build/Run), in build/lib of the source tree
that holds this package, and on the dynamic loader's path (LD_LIBRARY_PATH).

Values come as flat arrays in Fortran order (x varies fastest); get_value
returns them reshaped to the grid shape, slowest dimension first. Indices for
the *_at_indices functions are 1-based flat indices into such a flat array.
"""
from . import bmi
import ctypes as ct
import os
import numpy as np
import sys
if sys.version_info.major == 2:
    raise RuntimeError("BMI WRF-Hydro/NWM requires Python 3 or higher.")

LIBRARY_NAME = 'libbmi_wrf_hydro_nwm_bind_c.so'


def _load_library():
    path = os.environ.get('WRF_HYDRO_BMI_LIB')
    if path:
        return ct.CDLL(path)
    package_dir = os.path.dirname(os.path.abspath(__file__))
    candidates = [
        os.path.join(os.getcwd(), '..', 'lib', LIBRARY_NAME),
        os.path.join(package_dir, '..', '..', '..', '..', 'build', 'lib', LIBRARY_NAME),
        LIBRARY_NAME,
    ]
    errors = []
    for candidate in candidates:
        try:
            return ct.CDLL(candidate)
        except OSError as error:
            errors.append(str(error))
    raise OSError("cannot load the WRF-Hydro BMI library " + LIBRARY_NAME +
                  "; set WRF_HYDRO_BMI_LIB to its path. Tried:\n  " +
                  "\n  ".join(errors))


wrf_h = _load_library()


def _check(status, function):
    if status != bmi.BMI_SUCCESS:
        raise RuntimeError(f"WRF-Hydro BMI: {function} failed")


def _name_buffer(name):
    """A variable name as the NUL-terminated buffer the binding expects."""
    var_name = ct.create_string_buffer(bmi.BMI_MAX_VAR_NAME)
    var_name.value = name.encode()
    return var_name


# Variable types as get_var_type reports them, with the numpy type of each
_INTEGER_TYPES = ('integer', 'int')
_FLOAT_TYPES = ('real', 'float')
_DOUBLE_TYPES = ('double precision', 'double')


def _value_array(array, dtype, size, what):
    """Check that a caller's array can be written in place as size values."""
    if not isinstance(array, np.ndarray) or array.dtype != dtype or \
       not array.flags.c_contiguous or array.size != size:
        raise ValueError(f"{what}: expected a contiguous numpy array of {size} "
                         f"values of type {np.dtype(dtype).name}")
    return array


def _inds_with_count(inds):
    """The binding's index array: the number of indices, then the indices."""
    inds = np.asarray(inds, dtype=np.intc).ravel()
    return np.concatenate(([inds.size], inds)).astype(np.intc)


def show_details(arr: np.ndarray):
    first_col_width = 20
    details = f"{'array':<{first_col_width}s}: {np.array_str(arr).replace(chr(10),',')}\n"\
             +f"{'flags':<{first_col_width}s}: {arr.flags.f_contiguous = }, {arr.flags.c_contiguous = }\n"\
             +f"{'array interface':<{first_col_width}s}: {arr.__array_interface__}\n" \
             +f"{'strides':<{first_col_width}s}: {arr.strides}\n" \
             +f"{'datatype':<{first_col_width}s}: {arr.dtype}\n" \
             +f"{'base':<{first_col_width}s}: {np.array_str(arr.base).replace(chr(10),',') if arr.base is not None else '-'}\n"\
             +f"{'base flags':<{first_col_width}s}: " + (f"{arr.base.flags.f_contiguous = }, {arr.base.flags.c_contiguous = }\n" if arr.base is not None else "-")
    return details

# ---------------------------------
# --- Implemented BMI Functions ---
# ---------------------------------

# Perform startup tasks for the model. config_file is the run directory, or a
# file in it: namelist.hrldas, or a file with the BMI's settings in a namelist
# group &wrf_hydro_bmi. "" means the current directory. WRF-Hydro reads its
# namelists in the run directory, and initialize makes it the current
# directory of the whole process.
wrf_h.initialize.argtypes = [ct.c_char_p]
wrf_h.initialize.restype = ct.c_int
def initialize(config_file=""):
    _check(wrf_h.initialize(config_file.encode()), "initialize")

# Advance the model one time step.
wrf_h.update.argtypes = []
wrf_h.update.restype = ct.c_int
def update():
    _check(wrf_h.update(), "update")

# Advance the model until the given time.
wrf_h.update_until.argtypes = [ct.POINTER(ct.c_double)]
wrf_h.update_until.restype = ct.c_int
def update_until(time):
    time = ct.c_double(time)
    _check(wrf_h.update_until(ct.byref(time)), "update_until")

# Perform teardown tasks for the model.
wrf_h.finalize.argtypes = []
wrf_h.finalize.restype = ct.c_int
def finalize():
    _check(wrf_h.finalize(), "finalize")

# Get the name of the model.
wrf_h.get_component_name.argtypes = \
    [ct.POINTER(ct.c_char * bmi.BMI_MAX_COMPONENT_NAME)]
wrf_h.get_component_name.restype = ct.c_int
def get_component_name():
    model_name = (ct.c_char * bmi.BMI_MAX_COMPONENT_NAME)()
    _check(wrf_h.get_component_name(ct.byref(model_name)), "get_component_name")
    return model_name.value.decode()

# Count a model's input variables.
wrf_h.get_input_item_count.argtypes = [ct.POINTER(ct.c_int)]
wrf_h.get_input_item_count.restype = ct.c_int
def get_input_item_count():
    input_item_count = ct.c_int()
    _check(wrf_h.get_input_item_count(ct.byref(input_item_count)), "get_input_item_count")
    return input_item_count.value

# Count a model's output variables.
wrf_h.get_output_item_count.argtypes = [ct.POINTER(ct.c_int)]
wrf_h.get_output_item_count.restype = ct.c_int
def get_output_item_count():
    output_item_count = ct.c_int()
    _check(wrf_h.get_output_item_count(ct.byref(output_item_count)), "get_output_item_count")
    return output_item_count.value

# The binding returns the names one per BMI_MAX_VAR_NAME bytes.
def _var_names(function, count, what):
    names = (ct.c_char * (bmi.BMI_MAX_VAR_NAME * count))()
    function.argtypes = [ct.POINTER(ct.c_char * (bmi.BMI_MAX_VAR_NAME * count))]
    function.restype = ct.c_int
    _check(function(ct.byref(names)), what)
    raw = bytes(names)
    slots = (raw[i * bmi.BMI_MAX_VAR_NAME:(i + 1) * bmi.BMI_MAX_VAR_NAME]
             for i in range(count))
    return tuple(slot.split(b'\0', 1)[0].decode() for slot in slots)

# List a model's input variables.
def get_input_var_names():
    return _var_names(wrf_h.get_input_var_names, get_input_item_count(),
                      "get_input_var_names")

# List a model's output variables.
def get_output_var_names():
    return _var_names(wrf_h.get_output_var_names, get_output_item_count(),
                      "get_output_var_names")

# Get the grid identifier for the given variable.
wrf_h.get_var_grid.argtypes = \
    [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
     ct.POINTER(ct.c_int)]
wrf_h.get_var_grid.restype = ct.c_int
def get_var_grid(name):
    var_name = _name_buffer(name)
    grid = ct.c_int()
    _check(wrf_h.get_var_grid(ct.byref(var_name), ct.byref(grid)), f"get_var_grid('{name}')")
    return grid.value

# Get the data type of the given variable as a string.
wrf_h.get_var_type.argtypes = \
    [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
     ct.POINTER(ct.c_char * bmi.BMI_MAX_TYPE_NAME)]
wrf_h.get_var_type.restype = ct.c_int
def get_var_type(name):
    var_name = _name_buffer(name)
    var_type = ct.create_string_buffer(bmi.BMI_MAX_TYPE_NAME)
    _check(wrf_h.get_var_type(ct.byref(var_name), ct.byref(var_type)), f"get_var_type('{name}')")
    return var_type.value.decode()

# Get the units of the given variable.
wrf_h.get_var_units.argtypes = \
    [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
     ct.POINTER(ct.c_char * bmi.BMI_MAX_UNITS_NAME)]
wrf_h.get_var_units.restype = ct.c_int
def get_var_units(name):
    var_name = _name_buffer(name)
    units = ct.create_string_buffer(bmi.BMI_MAX_UNITS_NAME)
    _check(wrf_h.get_var_units(ct.byref(var_name), ct.byref(units)), f"get_var_units('{name}')")
    return units.value.decode()

# Get memory use per array element, in bytes.
wrf_h.get_var_itemsize.argtypes = \
    [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
     ct.POINTER(ct.c_int)]
wrf_h.get_var_itemsize.restype = ct.c_int
def get_var_itemsize(name):
    var_name = _name_buffer(name)
    var_size = ct.c_int()
    _check(wrf_h.get_var_itemsize(ct.byref(var_name), ct.byref(var_size)),
           f"get_var_itemsize('{name}')")
    return var_size.value

# Get size of the given variable, in bytes.
wrf_h.get_var_nbytes.argtypes = \
    [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
     ct.POINTER(ct.c_int)]
wrf_h.get_var_nbytes.restype = ct.c_int
def get_var_nbytes(name):
    var_name = _name_buffer(name)
    nbytes = ct.c_int()
    _check(wrf_h.get_var_nbytes(ct.byref(var_name), ct.byref(nbytes)), f"get_var_nbytes('{name}')")
    return nbytes.value

# todo: needs to implemented in Fortran
# Describe where a variable is located: node, edge, or face.
# wrf_h.get_var_location.argtypes = [ct.POINTER(ct.)]
# wrf_h.get_var_location.restype = ct.c_int
# def get_var_location(name):
#     var_name = ct.create_string_buffer(bmi.BMI_MAX_VAR_NAME)
#     var_name.value = name.encode()
#     location = ct.create_string_buffer(bmi.BMI_MAX_TYPE_NAME)
#     wrf_h.get_var_location(ct.byref(name), ct.byref(location))
#     return location.value.decode()

# Current time of the model.
wrf_h.get_current_time.argtypes = [ct.POINTER(ct.c_double)]
wrf_h.get_current_time.restype = ct.c_int
def get_current_time():
    current_time = ct.c_double()
    _check(wrf_h.get_current_time(ct.byref(current_time)), "get_current_time")
    return current_time.value

# Start time of the model.
wrf_h.get_start_time.argtypes = [ct.POINTER(ct.c_double)]
wrf_h.get_start_time.restype = ct.c_int
def get_start_time():
    start_time = ct.c_double()
    _check(wrf_h.get_start_time(ct.byref(start_time)), "get_start_time")
    return start_time.value

# End time of the model.
wrf_h.get_end_time.argtypes = [ct.POINTER(ct.c_double)]
wrf_h.get_end_time.restype = ct.c_int
def get_end_time():
    end_time = ct.c_double()
    _check(wrf_h.get_end_time(ct.byref(end_time)), "get_end_time")
    return end_time.value

# Time units of the model.
wrf_h.get_time_units.argtypes = \
    [ct.POINTER(ct.c_char * bmi.BMI_MAX_UNITS_NAME)]
wrf_h.get_time_units.restype = ct.c_int
def get_time_units():
    var_units = ct.create_string_buffer(bmi.BMI_MAX_UNITS_NAME)
    _check(wrf_h.get_time_units(ct.byref(var_units)), "get_time_units")
    return var_units.value.decode()

# Time step of the model.
wrf_h.get_time_step.argtypes = [ct.POINTER(ct.c_double)]
wrf_h.get_time_step.restype = ct.c_int
def get_time_step():
    time_step = ct.c_double()
    _check(wrf_h.get_time_step(ct.byref(time_step)), "get_time_step")
    return time_step.value

def get_value(name, dest):
    var_type = get_var_type(name)
    if var_type in _INTEGER_TYPES:
        return get_value_int(name, dest)
    if var_type in _FLOAT_TYPES:
        return get_value_float(name, dest)
    if var_type in _DOUBLE_TYPES:
        return get_value_double(name, dest)
    raise RuntimeError(f"WRF-Hydro BMI: get_value('{name}'): unknown type '{var_type}'")

def _get_value(function, ctype, dtype, name, dest):
    grid = get_var_grid(name)
    grid_size = get_grid_size(grid)
    _value_array(dest, dtype, grid_size, f"get_value('{name}')")
    function.argtypes = \
        [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
         ct.POINTER(ctype * grid_size)]
    function.restype = ct.c_int
    _check(function(ct.byref(_name_buffer(name)), dest.ctypes.data_as(ct.POINTER(ctype * grid_size))),
           f"get_value('{name}')")
    if get_grid_type(grid) in ('uniform_rectilinear', 'rectilinear', 'structured_quadrilateral'):
        return np.reshape(dest, get_grid_shape(grid))
    return dest

# Get a copy of values (flattened!) of the given integer variable.
def get_value_int(name, dest: np.ndarray):
    return _get_value(wrf_h.get_value_int, ct.c_int, np.intc, name, dest)

# Get a copy of values (flattened!) of the given float variable.
def get_value_float(name, dest: np.ndarray):
    return _get_value(wrf_h.get_value_float, ct.c_float, np.float32, name, dest)

# Get a copy of values (flattened!) of the given double variable.
def get_value_double(name, dest: np.ndarray):
    return _get_value(wrf_h.get_value_double, ct.c_double, np.float64, name, dest)

# todo: get_value_ptr_int
# todo: get_value_ptr_float
# todo: get_value_ptr_double

def get_value_at_indices(name, dest, inds):
    var_type = get_var_type(name)
    if var_type in _INTEGER_TYPES:
        return get_value_at_indices_int(name, dest, inds)
    if var_type in _FLOAT_TYPES:
        return get_value_at_indices_float(name, dest, inds)
    if var_type in _DOUBLE_TYPES:
        return get_value_at_indices_double(name, dest, inds)
    raise RuntimeError(f"WRF-Hydro BMI: get_value_at_indices('{name}'): unknown type '{var_type}'")

def _get_value_at_indices(function, ctype, dtype, name, dest, inds):
    inds_w_len = _inds_with_count(inds)
    n_inds = inds_w_len.size - 1
    _value_array(dest, dtype, n_inds, f"get_value_at_indices('{name}')")
    function.argtypes = \
        [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
         ct.POINTER(ctype * n_inds),
         ct.POINTER(ct.c_int * (n_inds + 1))]
    function.restype = ct.c_int
    _check(function(ct.byref(_name_buffer(name)),
                    dest.ctypes.data_as(ct.POINTER(ctype * n_inds)),
                    inds_w_len.ctypes.data_as(ct.POINTER(ct.c_int * (n_inds + 1)))),
           f"get_value_at_indices('{name}')")
    return dest

# Get integer values at particular (1-based, flat) indices.
def get_value_at_indices_int(name, dest, inds):
    return _get_value_at_indices(wrf_h.get_value_at_indices_int, ct.c_int, np.intc,
                                 name, dest, inds)

# Get float values at particular (1-based, flat) indices.
def get_value_at_indices_float(name, dest, inds):
    return _get_value_at_indices(wrf_h.get_value_at_indices_float, ct.c_float, np.float32,
                                 name, dest, inds)

# Get double values at particular (1-based, flat) indices.
def get_value_at_indices_double(name, dest, inds):
    return _get_value_at_indices(wrf_h.get_value_at_indices_double, ct.c_double, np.float64,
                                 name, dest, inds)

# dest holds the values to set (the argument names are kept as they were)
def set_value(name, dest):
    var_type = get_var_type(name)
    if var_type in _INTEGER_TYPES:
        return set_value_int(name, dest)
    if var_type in _FLOAT_TYPES:
        return set_value_float(name, dest)
    if var_type in _DOUBLE_TYPES:
        return set_value_double(name, dest)
    raise RuntimeError(f"WRF-Hydro BMI: set_value('{name}'): unknown type '{var_type}'")

def _set_value(function, ctype, dtype, name, src):
    grid_size = get_grid_size(get_var_grid(name))
    values = np.ascontiguousarray(src, dtype=dtype).ravel()
    if values.size != grid_size:
        raise ValueError(f"set_value('{name}'): expected {grid_size} values, got {values.size}")
    function.argtypes = \
        [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
         ct.POINTER(ctype * grid_size)]
    function.restype = ct.c_int
    _check(function(ct.byref(_name_buffer(name)), values.ctypes.data_as(ct.POINTER(ctype * grid_size))),
           f"set_value('{name}')")

# Set new values for the given integer variable.
def set_value_int(name, dest):
    _set_value(wrf_h.set_value_int, ct.c_int, np.intc, name, dest)

# Set new values for the given float variable.
def set_value_float(name, dest):
    _set_value(wrf_h.set_value_float, ct.c_float, np.float32, name, dest)

# Set new values for the given double variable.
def set_value_double(name, dest):
    _set_value(wrf_h.set_value_double, ct.c_double, np.float64, name, dest)

# todo: set_value_ptr_int
# todo: set_value_ptr_float
# todo: set_value_ptr_double

# dest holds the values to set, one per index (the argument order is kept as
# it was, and differs from bmipy's set_value_at_indices(name, inds, src))
def set_value_at_indices(name, dest, inds):
    var_type = get_var_type(name)
    if var_type in _INTEGER_TYPES:
        return set_value_at_indices_int(name, dest, inds)
    if var_type in _FLOAT_TYPES:
        return set_value_at_indices_float(name, dest, inds)
    if var_type in _DOUBLE_TYPES:
        return set_value_at_indices_double(name, dest, inds)
    raise RuntimeError(f"WRF-Hydro BMI: set_value_at_indices('{name}'): unknown type '{var_type}'")

def _set_value_at_indices(function, ctype, dtype, name, inds, src):
    inds_w_len = _inds_with_count(inds)
    n_inds = inds_w_len.size - 1
    values = np.ascontiguousarray(src, dtype=dtype).ravel()
    if values.size != n_inds:
        raise ValueError(f"set_value_at_indices('{name}'): {n_inds} indices but {values.size} values")
    function.argtypes = \
        [ct.POINTER(ct.c_char * bmi.BMI_MAX_VAR_NAME),
         ct.POINTER(ct.c_int * (n_inds + 1)),
         ct.POINTER(ctype * n_inds)]
    function.restype = ct.c_int
    _check(function(ct.byref(_name_buffer(name)),
                    inds_w_len.ctypes.data_as(ct.POINTER(ct.c_int * (n_inds + 1))),
                    values.ctypes.data_as(ct.POINTER(ctype * n_inds))),
           f"set_value_at_indices('{name}')")

# Set integer values at particular (1-based, flat) indices.
def set_value_at_indices_int(name, dest, inds):
    _set_value_at_indices(wrf_h.set_value_at_indices_int, ct.c_int, np.intc, name, inds, dest)

# Set float values at particular (1-based, flat) indices.
def set_value_at_indices_float(name, dest, inds):
    _set_value_at_indices(wrf_h.set_value_at_indices_float, ct.c_float, np.float32, name, inds, dest)

# Set double values at particular (1-based, flat) indices.
def set_value_at_indices_double(name, dest, inds):
    _set_value_at_indices(wrf_h.set_value_at_indices_double, ct.c_double, np.float64, name, inds, dest)

# Get number of dimensions of the computational grid.
wrf_h.get_grid_rank.argtypes = \
    [ct.POINTER(ct.c_int), ct.POINTER(ct.c_int)]
wrf_h.get_grid_rank.restype = ct.c_int
def get_grid_rank(grid):
    var_grid = ct.c_int(grid)
    rank = ct.c_int()
    _check(wrf_h.get_grid_rank(ct.byref(var_grid), ct.byref(rank)), f"get_grid_rank({grid})")
    return rank.value

# Get the total number of elements in the computational grid.
wrf_h.get_grid_size.argtypes = \
    [ct.POINTER(ct.c_int), ct.POINTER(ct.c_int)]
wrf_h.get_grid_size.restype = ct.c_int
def get_grid_size(grid):
    var_grid = ct.c_int(grid)
    size = ct.c_int()
    _check(wrf_h.get_grid_size(ct.byref(var_grid), ct.byref(size)), f"get_grid_size({grid})")
    return size.value

# Get the grid type as a string.
wrf_h.get_grid_type.argtypes = \
    [ct.POINTER(ct.c_int),
     ct.POINTER(ct.c_char * bmi.BMI_MAX_TYPE_NAME)]
wrf_h.get_grid_type.restype = ct.c_int
def get_grid_type(grid):
    var_grid = ct.c_int(grid)
    grid_type = ct.create_string_buffer(bmi.BMI_MAX_TYPE_NAME)
    _check(wrf_h.get_grid_type(ct.byref(var_grid), ct.byref(grid_type)), f"get_grid_type({grid})")
    return grid_type.value.decode()

# Get the dimensions of the computational grid, slowest-varying first.
wrf_h.get_grid_shape.restype = ct.c_int
def get_grid_shape(grid):
    rank = get_grid_rank(grid)
    var_grid = ct.c_int(grid)
    shape = np.zeros(rank, dtype=np.intc)
    wrf_h.get_grid_shape.argtypes = \
        [ct.POINTER(ct.c_int),
         ct.POINTER(ct.c_int * rank)]
    _check(wrf_h.get_grid_shape(ct.byref(var_grid), shape.ctypes.data_as(ct.POINTER(ct.c_int * rank))),
           f"get_grid_shape({grid})")
    return shape


# todo: get_grid_spacing
# todo: get_grid_origin
# todo: get_grid_x
# todo: get_grid_y
# todo: get_grid_z
# todo: get_grid_node_count
# todo: get_grid_edge_count
# todo: get_grid_face_count
# todo: get_grid_edge_nodes
# todo: get_grid_face_nodes
# todo: get_grid_nodes_per_face


# Template for BMI Python C function definitions
# wrf_h..argtypes = [ct.POINTER(ct.)]
# wrf_h..restype = ct.c_int
