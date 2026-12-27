/* WRF-Hydro's Basic Model Interface for C: libbmi_wrf_hydro_nwm_bind_c.
 *
 * These are the functions of the BMI 2.0 C binding, bmi.h of csdms/bmi-c
 * (https://github.com/csdms/bmi-c), without its argument Bmi *self.
 * WRF-Hydro keeps its state in module variables, so a process holds one
 * model, and these functions drive it. Each returns BMI_SUCCESS or
 * BMI_FAILURE; a failure prints a warning that says why.
 *
 * - Strings that go in end with a NUL. A string that comes back ends with a
 *   NUL, in a buffer of BMI_MAX_*_NAME bytes that the caller allocates.
 *   get_input_var_names and get_output_var_names fill an array of
 *   get_*_item_count pointers to such buffers.
 * - The caller allocates every array that comes back, with as many values
 *   as the result has. A variable has a value per node of its grid
 *   (get_grid_size). For a grid:
 *     get_grid_shape, get_grid_spacing, get_grid_origin: get_grid_rank values;
 *     get_grid_x, get_grid_y, get_grid_z: for a rectilinear grid, a value
 *       per column, row and layer (the last, second last and third last
 *       values of get_grid_shape); for another grid, a value per node;
 *     get_grid_edge_nodes: 2 per edge, the 0-based ids of its nodes;
 *     get_grid_nodes_per_face: a value per face;
 *     get_grid_face_edges, get_grid_face_nodes: the sum of
 *       get_grid_nodes_per_face.
 *   A grid function that fails fills its array with -1, or writes nothing
 *   when the grid does not exist or the function does not apply to it.
 * - get_var_type gives int, float or double.
 * - Indices are 0-based, into the values in the order get_value gives them.
 * - get_value, get_value_ptr, get_value_at_indices, set_value and
 *   set_value_at_indices take values of the variable's type. The variants
 *   whose names end in _int, _float and _double take typed arrays, and fail
 *   for a variable of another type.
 * - get_value_ptr gives the address of the model's own values, valid until
 *   finalize, or NULL for a variable without values.
 * - initialize takes the run directory, or a file in it. The model works in
 *   that directory: initialize, update, update_until and finalize go there
 *   while they run, and come back before they return.
 *
 * The user guide, appendix A20, describes the variables and grids. */
#ifndef BMI_WRF_HYDRO_NWM_H
#define BMI_WRF_HYDRO_NWM_H

#if defined(__cplusplus)
extern "C" {
#endif

/* bmi.h of csdms/bmi-c defines these too: include it, if at all, before
 * this file */
#ifndef BMI_H
#define BMI_SUCCESS (0)
#define BMI_FAILURE (1)
#endif

#define BMI_MAX_UNITS_NAME (2048)
#define BMI_MAX_TYPE_NAME (2048)
#define BMI_MAX_COMPONENT_NAME (2048)
#define BMI_MAX_VAR_NAME (2048)
#define BMI_MAX_LOCATION_NAME (2048)

/* Initialize, run, finalize */
int initialize(const char *config_file);
int update(void);
int update_until(double time);
int finalize(void);

/* Exchange items */
int get_component_name(char *name);
int get_input_item_count(int *count);
int get_output_item_count(int *count);
int get_input_var_names(char **names);
int get_output_var_names(char **names);

/* Variable information */
int get_var_grid(const char *name, int *grid);
int get_var_type(const char *name, char *type);
int get_var_units(const char *name, char *units);
int get_var_itemsize(const char *name, int *size);
int get_var_nbytes(const char *name, int *nbytes);
int get_var_location(const char *name, char *location);

/* Time information */
int get_current_time(double *time);
int get_start_time(double *time);
int get_end_time(double *time);
int get_time_units(char *units);
int get_time_step(double *time_step);

/* Getters */
int get_value(const char *name, void *dest);
int get_value_ptr(const char *name, void **dest_ptr);
int get_value_at_indices(const char *name, void *dest, const int *inds, int count);

/* Setters */
int set_value(const char *name, const void *src);
int set_value_at_indices(const char *name, const int *inds, int count, const void *src);

/* Getters and setters for one type */
int get_value_int(const char *name, int *dest);
int get_value_float(const char *name, float *dest);
int get_value_double(const char *name, double *dest);
int get_value_ptr_int(const char *name, int **dest_ptr);
int get_value_ptr_float(const char *name, float **dest_ptr);
int get_value_ptr_double(const char *name, double **dest_ptr);
int get_value_at_indices_int(const char *name, int *dest, const int *inds, int count);
int get_value_at_indices_float(const char *name, float *dest, const int *inds, int count);
int get_value_at_indices_double(const char *name, double *dest, const int *inds, int count);
int set_value_int(const char *name, const int *src);
int set_value_float(const char *name, const float *src);
int set_value_double(const char *name, const double *src);
int set_value_at_indices_int(const char *name, const int *inds, int count, const int *src);
int set_value_at_indices_float(const char *name, const int *inds, int count, const float *src);
int set_value_at_indices_double(const char *name, const int *inds, int count, const double *src);

/* Grid information */
int get_grid_rank(int grid, int *rank);
int get_grid_size(int grid, int *size);
int get_grid_type(int grid, char *type);

/* Uniform rectilinear */
int get_grid_shape(int grid, int *shape);
int get_grid_spacing(int grid, double *spacing);
int get_grid_origin(int grid, double *origin);

/* Non-uniform rectilinear, curvilinear */
int get_grid_x(int grid, double *x);
int get_grid_y(int grid, double *y);
int get_grid_z(int grid, double *z);

/* Unstructured */
int get_grid_node_count(int grid, int *count);
int get_grid_edge_count(int grid, int *count);
int get_grid_face_count(int grid, int *count);
int get_grid_edge_nodes(int grid, int *edge_nodes);
int get_grid_face_edges(int grid, int *face_edges);
int get_grid_face_nodes(int grid, int *face_nodes);
int get_grid_nodes_per_face(int grid, int *nodes_per_face);

#if defined(__cplusplus)
}
#endif

#endif
