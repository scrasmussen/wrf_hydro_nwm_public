"""WRF-Hydro's Basic Model Interface (BMI 2.0) for Python.

BmiWrfHydro implements the Python BMI, bmipy.Bmi, through WRF-Hydro's C
binding, libbmi_wrf_hydro_nwm_bind_c.so (see bmi_wrf_hydro_nwm.h), with
ctypes. It needs numpy; it subclasses bmipy.Bmi when bmipy is installed.

    from bmi_wrf_hydro_nwm import BmiWrfHydro

    model = BmiWrfHydro()
    model.initialize("path/to/run_directory")
    while model.get_current_time() < model.get_end_time():
        model.update()
    model.finalize()

Each method raises RuntimeError when the model returns BMI_FAILURE. WRF-Hydro
prints a warning that says why.

The library is the file the environment variable WRF_HYDRO_BMI_LIB names, if
it is set. Otherwise it is looked for in ../lib (relative to the current
directory, as when running from build/Run), in build/lib of the source tree
that holds this package, and on the dynamic loader's path (LD_LIBRARY_PATH).

Conventions:

- A process has one WRF-Hydro model. WRF-Hydro keeps its state in global
  variables, so every BmiWrfHydro of a process drives the same model, which
  can be initialized once.
- The values of a variable are a flat array, in the order of the model's
  array: x varies fastest. A C-ordered array of the grid's shape (from
  get_grid_shape, slowest dimension first) holds them in place.
- Indices are 0-based indices into that flat array.
- get_var_type gives numpy's name for the type: int32, float32 or float64.
- A method that fills an array (get_value, get_grid_shape, get_grid_x, ...)
  fills the array it is given and returns it. The array must have as many
  elements as the result. One of another type or memory layout is filled
  through a copy.
- get_value_ptr gives a numpy array on the model's own memory, valid until
  finalize.
- The model runs in its run directory, but each call returns to the current
  directory it was called from.
"""
from __future__ import annotations

import ctypes as ct
import os

import numpy as np

from .bmi import (BMI_SUCCESS, BMI_MAX_COMPONENT_NAME, BMI_MAX_VAR_NAME,
                  BMI_MAX_TYPE_NAME, BMI_MAX_UNITS_NAME, BMI_MAX_LOCATION_NAME)

try:
    from bmipy import Bmi as _BmiBase
except ImportError:  # bmipy is optional
    _BmiBase = object

__all__ = ["BmiWrfHydro", "LIBRARY_NAME", "load_library"]

LIBRARY_NAME = "libbmi_wrf_hydro_nwm_bind_c.so"

# The C types of the variables, as get_var_type in C names them, with numpy's
_DTYPES = {
    "int": np.dtype(np.intc),
    "float": np.dtype(np.float32),
    "double": np.dtype(np.float64),
}
_CTYPES = {
    np.dtype(np.intc): ct.c_int,
    np.dtype(np.float32): ct.c_float,
    np.dtype(np.float64): ct.c_double,
}

_INT_P = ct.POINTER(ct.c_int)
_DOUBLE_P = ct.POINTER(ct.c_double)

# The arguments of the C functions (bmi_wrf_hydro_nwm.h). Arrays are passed
# as addresses, c_void_p: the methods check their type and size.
_SIGNATURES = {
    "initialize": [ct.c_char_p],
    "update": [],
    "update_until": [ct.c_double],
    "finalize": [],
    "get_component_name": [ct.c_char_p],
    "get_input_item_count": [_INT_P],
    "get_output_item_count": [_INT_P],
    "get_input_var_names": [ct.POINTER(ct.c_char_p)],
    "get_output_var_names": [ct.POINTER(ct.c_char_p)],
    "get_var_grid": [ct.c_char_p, _INT_P],
    "get_var_type": [ct.c_char_p, ct.c_char_p],
    "get_var_units": [ct.c_char_p, ct.c_char_p],
    "get_var_itemsize": [ct.c_char_p, _INT_P],
    "get_var_nbytes": [ct.c_char_p, _INT_P],
    "get_var_location": [ct.c_char_p, ct.c_char_p],
    "get_current_time": [_DOUBLE_P],
    "get_start_time": [_DOUBLE_P],
    "get_end_time": [_DOUBLE_P],
    "get_time_units": [ct.c_char_p],
    "get_time_step": [_DOUBLE_P],
    "get_value": [ct.c_char_p, ct.c_void_p],
    "get_value_ptr": [ct.c_char_p, ct.POINTER(ct.c_void_p)],
    "get_value_at_indices": [ct.c_char_p, ct.c_void_p, ct.c_void_p, ct.c_int],
    "set_value": [ct.c_char_p, ct.c_void_p],
    "set_value_at_indices": [ct.c_char_p, ct.c_void_p, ct.c_int, ct.c_void_p],
    "get_grid_rank": [ct.c_int, _INT_P],
    "get_grid_size": [ct.c_int, _INT_P],
    "get_grid_type": [ct.c_int, ct.c_char_p],
    "get_grid_shape": [ct.c_int, ct.c_void_p],
    "get_grid_spacing": [ct.c_int, ct.c_void_p],
    "get_grid_origin": [ct.c_int, ct.c_void_p],
    "get_grid_x": [ct.c_int, ct.c_void_p],
    "get_grid_y": [ct.c_int, ct.c_void_p],
    "get_grid_z": [ct.c_int, ct.c_void_p],
    "get_grid_node_count": [ct.c_int, _INT_P],
    "get_grid_edge_count": [ct.c_int, _INT_P],
    "get_grid_face_count": [ct.c_int, _INT_P],
    "get_grid_edge_nodes": [ct.c_int, ct.c_void_p],
    "get_grid_face_edges": [ct.c_int, ct.c_void_p],
    "get_grid_face_nodes": [ct.c_int, ct.c_void_p],
    "get_grid_nodes_per_face": [ct.c_int, ct.c_void_p],
}

_library = None


def load_library():
    """The C binding, loaded once and declared for ctypes."""
    global _library
    if _library is None:
        library = _open_library()
        for function, argtypes in _SIGNATURES.items():
            getattr(library, function).argtypes = argtypes
            getattr(library, function).restype = ct.c_int
        _library = library
    return _library


def _open_library():
    path = os.environ.get("WRF_HYDRO_BMI_LIB")
    if path:
        return ct.CDLL(path)
    package_dir = os.path.dirname(os.path.abspath(__file__))
    candidates = [
        os.path.join(os.getcwd(), "..", "lib", LIBRARY_NAME),
        os.path.join(package_dir, "..", "..", "..", "..", "build", "lib", LIBRARY_NAME),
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


def _c_name(name):
    return os.fsencode(name) if isinstance(name, str) else bytes(name)


class BmiWrfHydro(_BmiBase):
    """WRF-Hydro, through the Basic Model Interface: see the module's
    documentation."""

    def __init__(self):
        self._lib = load_library()

    # --- calls into the C binding ---

    def _call(self, function, *args, what=None):
        if getattr(self._lib, function)(*args) != BMI_SUCCESS:
            raise RuntimeError(f"WRF-Hydro BMI: {what or function} failed")

    def _int(self, function, *args, what=None):
        value = ct.c_int()
        self._call(function, *args, ct.byref(value), what=what)
        return value.value

    def _double(self, function):
        value = ct.c_double()
        self._call(function, ct.byref(value))
        return value.value

    def _string(self, function, size, *args, what=None):
        buffer = ct.create_string_buffer(size)
        self._call(function, *args, buffer, what=what)
        return buffer.value.decode()

    def _names(self, function, count):
        buffers = [ct.create_string_buffer(BMI_MAX_VAR_NAME) for _ in range(count)]
        pointers = (ct.c_char_p * count)(*(ct.cast(b, ct.c_char_p) for b in buffers))
        self._call(function, pointers)
        return tuple(b.value.decode() for b in buffers)

    def _fill(self, array, dtype, count, what, call):
        """Let call(address) write count values of dtype, into the caller's
        array, and return the array."""
        if not isinstance(array, np.ndarray):
            raise TypeError(f"{what}: expected a numpy array, not {type(array).__name__}")
        if array.size != count:
            if count == 0:
                # a function that does not apply to the grid has no values:
                # its failure is the error to report
                empty = np.empty(0, dtype=dtype)
                call(empty.ctypes.data)
            raise ValueError(f"{what}: the array has {array.size} elements, "
                             f"but the result has {count}")
        if array.dtype == dtype and array.flags.c_contiguous and array.flags.writeable:
            call(array.ctypes.data)
        else:
            if not np.can_cast(dtype, array.dtype, casting="same_kind"):
                raise TypeError(f"{what}: the result is {dtype.name}, "
                                f"which an array of {array.dtype.name} cannot hold")
            buffer = np.empty(count, dtype=dtype)
            call(buffer.ctypes.data)
            np.copyto(array, buffer.reshape(array.shape))
        return array

    @staticmethod
    def _values(values, dtype, what):
        """The caller's values as a flat, contiguous array of dtype."""
        values = np.asarray(values)
        if not np.can_cast(values.dtype, dtype, casting="same_kind"):
            raise TypeError(f"{what}: values of {values.dtype.name} cannot be "
                            f"stored in a variable of {dtype.name}")
        return np.ascontiguousarray(values, dtype=dtype).reshape(-1)

    @staticmethod
    def _indices(inds, what):
        """The caller's indices as a flat, contiguous array of C ints."""
        inds = np.asarray(inds)
        if inds.size and inds.dtype.kind not in "iu":
            raise TypeError(f"{what}: indices must be integers, not {inds.dtype.name}")
        limits = np.iinfo(np.intc)
        if inds.size and (inds.min() < limits.min or inds.max() > limits.max):
            raise IndexError(f"{what}: an index does not fit in a C int")
        return np.ascontiguousarray(inds, dtype=np.intc).reshape(-1)

    def _dtype(self, name):
        c_type = self._string("get_var_type", BMI_MAX_TYPE_NAME, _c_name(name),
                              what=f"get_var_type('{name}')")
        try:
            return _DTYPES[c_type]
        except KeyError:
            raise RuntimeError(f"WRF-Hydro BMI: variable '{name}' has the type "
                               f"'{c_type}', which numpy has no name for") from None

    def _var_size(self, name):
        return self.get_grid_size(self.get_var_grid(name))

    # The number of values the grid functions write, worked out as the C
    # binding works it out (coordinate_count and face_connectivity_count in
    # bmi_wrf_hydro_nwm_bind_c.f90)

    def _coordinate_count(self, grid, dim):
        rank = self.get_grid_rank(grid)
        if dim > rank:
            return 0
        if self.get_grid_type(grid) in ("uniform_rectilinear", "rectilinear"):
            shape = self.get_grid_shape(grid, np.empty(rank, dtype=np.intc))
            return int(shape[rank - dim])
        return self.get_grid_node_count(grid)

    def _face_connectivity_count(self, grid):
        nodes_per_face = np.empty(self.get_grid_face_count(grid), dtype=np.intc)
        return int(self.get_grid_nodes_per_face(grid, nodes_per_face).sum())

    def _grid_array(self, function, grid, array, dtype, count):
        return self._fill(array, np.dtype(dtype), count, f"{function}({grid})",
                          lambda address: self._call(function, grid, address,
                                                     what=f"{function}({grid})"))

    # --- initialize, run, finalize ---

    def initialize(self, config_file: str = "") -> None:
        """Start the model. config_file is the run directory, or a file in
        it: namelist.hrldas, or a file with the BMI's settings in a namelist
        group &wrf_hydro_bmi. "" (or None) means the current directory."""
        config = os.fsencode(os.fspath(config_file)) if config_file else b""
        self._call("initialize", config, what=f"initialize('{config.decode()}')")

    def update(self) -> None:
        self._call("update")

    def update_until(self, time: float) -> None:
        self._call("update_until", float(time), what=f"update_until({time})")

    def finalize(self) -> None:
        self._call("finalize")

    # --- model information ---

    def get_component_name(self) -> str:
        return self._string("get_component_name", BMI_MAX_COMPONENT_NAME)

    def get_input_item_count(self) -> int:
        return self._int("get_input_item_count")

    def get_output_item_count(self) -> int:
        return self._int("get_output_item_count")

    def get_input_var_names(self) -> tuple[str, ...]:
        return self._names("get_input_var_names", self.get_input_item_count())

    def get_output_var_names(self) -> tuple[str, ...]:
        return self._names("get_output_var_names", self.get_output_item_count())

    # --- variable information ---

    def get_var_grid(self, name: str) -> int:
        return self._int("get_var_grid", _c_name(name), what=f"get_var_grid('{name}')")

    def get_var_type(self, name: str) -> str:
        return self._dtype(name).name

    def get_var_units(self, name: str) -> str:
        return self._string("get_var_units", BMI_MAX_UNITS_NAME, _c_name(name),
                            what=f"get_var_units('{name}')")

    def get_var_itemsize(self, name: str) -> int:
        return self._int("get_var_itemsize", _c_name(name), what=f"get_var_itemsize('{name}')")

    def get_var_nbytes(self, name: str) -> int:
        return self._int("get_var_nbytes", _c_name(name), what=f"get_var_nbytes('{name}')")

    def get_var_location(self, name: str) -> str:
        return self._string("get_var_location", BMI_MAX_LOCATION_NAME, _c_name(name),
                            what=f"get_var_location('{name}')")

    # --- time ---

    def get_current_time(self) -> float:
        return self._double("get_current_time")

    def get_start_time(self) -> float:
        return self._double("get_start_time")

    def get_end_time(self) -> float:
        return self._double("get_end_time")

    def get_time_units(self) -> str:
        return self._string("get_time_units", BMI_MAX_UNITS_NAME)

    def get_time_step(self) -> float:
        return self._double("get_time_step")

    # --- values ---

    def get_value(self, name: str, dest: np.ndarray) -> np.ndarray:
        """Copy the variable's values into dest, which has a value per node
        of its grid, and return dest."""
        what = f"get_value('{name}')"
        return self._fill(dest, self._dtype(name), self._var_size(name), what,
                          lambda address: self._call("get_value", _c_name(name), address,
                                                     what=what))

    def get_value_ptr(self, name: str) -> np.ndarray:
        """A flat numpy array on the variable's values in the model's memory,
        valid until finalize. Writing to it changes the model's values."""
        what = f"get_value_ptr('{name}')"
        dtype = self._dtype(name)
        count = self._var_size(name)
        address = ct.c_void_p()
        self._call("get_value_ptr", _c_name(name), ct.byref(address), what=what)
        if not address.value:
            if count > 0:
                raise RuntimeError(f"WRF-Hydro BMI: {what} gave NULL for {count} values")
            return np.empty(0, dtype=dtype)
        return np.ctypeslib.as_array((_CTYPES[dtype] * count).from_address(address.value))

    def get_value_at_indices(self, name: str, dest: np.ndarray, inds: np.ndarray) -> np.ndarray:
        """Copy the values at the 0-based indices inds into dest, which has a
        value per index, and return dest."""
        what = f"get_value_at_indices('{name}')"
        inds = self._indices(inds, what)
        return self._fill(dest, self._dtype(name), inds.size, what,
                          lambda address: self._call("get_value_at_indices", _c_name(name),
                                                     address, inds.ctypes.data, inds.size,
                                                     what=what))

    def set_value(self, name: str, src: np.ndarray) -> None:
        """Set the variable's values: src has a value per node of its grid."""
        what = f"set_value('{name}')"
        values = self._values(src, self._dtype(name), what)
        count = self._var_size(name)
        if values.size != count:
            raise ValueError(f"{what}: {values.size} values for a variable of {count}")
        self._call("set_value", _c_name(name), values.ctypes.data, what=what)

    def set_value_at_indices(self, name: str, inds: np.ndarray, src: np.ndarray) -> None:
        """Set the values at the 0-based indices inds: src has a value per
        index."""
        what = f"set_value_at_indices('{name}')"
        inds = self._indices(inds, what)
        values = self._values(src, self._dtype(name), what)
        if values.size != inds.size:
            raise ValueError(f"{what}: {inds.size} indices but {values.size} values")
        self._call("set_value_at_indices", _c_name(name), inds.ctypes.data, inds.size,
                   values.ctypes.data, what=what)

    # --- grids ---

    def get_grid_rank(self, grid: int) -> int:
        return self._int("get_grid_rank", grid, what=f"get_grid_rank({grid})")

    def get_grid_size(self, grid: int) -> int:
        return self._int("get_grid_size", grid, what=f"get_grid_size({grid})")

    def get_grid_type(self, grid: int) -> str:
        return self._string("get_grid_type", BMI_MAX_TYPE_NAME, grid,
                            what=f"get_grid_type({grid})")

    def get_grid_shape(self, grid: int, shape: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_shape", grid, shape, np.intc,
                                self.get_grid_rank(grid))

    def get_grid_spacing(self, grid: int, spacing: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_spacing", grid, spacing, np.float64,
                                self.get_grid_rank(grid))

    def get_grid_origin(self, grid: int, origin: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_origin", grid, origin, np.float64,
                                self.get_grid_rank(grid))

    def get_grid_x(self, grid: int, x: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_x", grid, x, np.float64,
                                self._coordinate_count(grid, 1))

    def get_grid_y(self, grid: int, y: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_y", grid, y, np.float64,
                                self._coordinate_count(grid, 2))

    def get_grid_z(self, grid: int, z: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_z", grid, z, np.float64,
                                self._coordinate_count(grid, 3))

    def get_grid_node_count(self, grid: int) -> int:
        return self._int("get_grid_node_count", grid, what=f"get_grid_node_count({grid})")

    def get_grid_edge_count(self, grid: int) -> int:
        return self._int("get_grid_edge_count", grid, what=f"get_grid_edge_count({grid})")

    def get_grid_face_count(self, grid: int) -> int:
        return self._int("get_grid_face_count", grid, what=f"get_grid_face_count({grid})")

    def get_grid_edge_nodes(self, grid: int, edge_nodes: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_edge_nodes", grid, edge_nodes, np.intc,
                                2 * self.get_grid_edge_count(grid))

    def get_grid_face_edges(self, grid: int, face_edges: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_face_edges", grid, face_edges, np.intc,
                                self._face_connectivity_count(grid))

    def get_grid_face_nodes(self, grid: int, face_nodes: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_face_nodes", grid, face_nodes, np.intc,
                                self._face_connectivity_count(grid))

    def get_grid_nodes_per_face(self, grid: int, nodes_per_face: np.ndarray) -> np.ndarray:
        return self._grid_array("get_grid_nodes_per_face", grid, nodes_per_face, np.intc,
                                self.get_grid_face_count(grid))
