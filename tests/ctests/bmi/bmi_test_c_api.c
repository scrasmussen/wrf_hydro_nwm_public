/* BMI ctests: the C binding, libbmi_wrf_hydro_nwm_bind_c.
 * usage: bmi_test_c_api <path to libbmi_wrf_hydro_nwm_bind_c> <check> [<expected value>...]
 *
 * The library is opened with dlopen and every function is looked up with
 * dlsym, so a missing symbol fails one check instead of the whole build.
 * The functions are called through their prototypes in bmi_wrf_hydro_nwm.h
 * (the BMI macro), so the checks also hold the header to the library. Most
 * checks pass names in buffers of BMI_MAX_VAR_NAME bytes; short_names passes
 * them as plain C strings.
 *
 * Arrays the library fills get N_GUARD more values than the result has, set
 * to a sentinel, and the checks fail if any of those changes: the library
 * must write exactly as many values as it says.
 *
 * Prints "BMI TEST PASSED: <check>" on success, like the Fortran checks. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#if defined(__x86_64__) || defined(__i386__)
#include <xmmintrin.h>
#endif

#include "bmi_wrf_hydro_nwm.h"

#define SENTINEL_INT (-987654321)
#define SENTINEL_FLOAT (-9.87654e30f)
#define SENTINEL_DOUBLE (-9.87654e300)
#define N_GUARD 4
#define CONFIG_FILE "namelist.hrldas"

/* a function of the library, with the type of its prototype in the header */
#define BMI(function) ((__typeof__(&function))symbol(#function))

static const char *check_name = "(none)";
static void *lib = NULL;
static int n_args = 0;
static char **args = NULL;

static void test_fail(const char *reason) {
    printf("BMI TEST FAILED: %s: %s\n", check_name, reason);
    fflush(stdout);
    exit(1);
}

static void *symbol(const char *name) {
    void *address = dlsym(lib, name);
    if (address == NULL) {
        char reason[256];
        snprintf(reason, sizeof reason, "the library does not export '%s'", name);
        test_fail(reason);
    }
    return address;
}

static void expect_success(int status, const char *what) {
    if (status != BMI_SUCCESS) {
        char reason[512];
        snprintf(reason, sizeof reason, "%s returned BMI_FAILURE (%d)", what, status);
        test_fail(reason);
    }
}

static void expect_failure(int status, const char *what) {
    if (status != BMI_FAILURE) {
        char reason[512];
        snprintf(reason, sizeof reason, "%s returned %d, not BMI_FAILURE", what, status);
        test_fail(reason);
    }
}

static void expect_true(int condition, const char *what) {
    if (!condition) test_fail(what);
}

/* the expected values given after the check name */
static double arg_double(int i) {
    if (i >= n_args) test_fail("an expected value is missing from the command line");
    return atof(args[i]);
}

static int arg_int(int i) { return (int)arg_double(i); }

static void *checked_malloc(size_t size) {
    void *p = malloc(size > 0 ? size : 1);
    if (p == NULL) test_fail("out of memory");
    return p;
}

/* arrays of n values plus N_GUARD, all set to the sentinel */
static int *int_buffer(int n) {
    int i, *p = checked_malloc((size_t)(n + N_GUARD) * sizeof *p);
    for (i = 0; i < n + N_GUARD; i++) p[i] = SENTINEL_INT;
    return p;
}

static float *float_buffer(int n) {
    int i;
    float *p = checked_malloc((size_t)(n + N_GUARD) * sizeof *p);
    for (i = 0; i < n + N_GUARD; i++) p[i] = SENTINEL_FLOAT;
    return p;
}

static double *double_buffer(int n) {
    int i;
    double *p = checked_malloc((size_t)(n + N_GUARD) * sizeof *p);
    for (i = 0; i < n + N_GUARD; i++) p[i] = SENTINEL_DOUBLE;
    return p;
}

/* values from..to-1 of an array are still the sentinel */
static void expect_untouched_ints(const int *p, int from, int to, const char *what) {
    int i;
    char reason[512];
    for (i = from; i < to; i++)
        if (p[i] != SENTINEL_INT) {
            snprintf(reason, sizeof reason, "%s wrote value %d (%d), past the %d it has", what, i, p[i], from);
            test_fail(reason);
        }
}

static void expect_untouched_floats(const float *p, int from, int to, const char *what) {
    int i;
    char reason[512];
    for (i = from; i < to; i++)
        if (p[i] != SENTINEL_FLOAT) {
            snprintf(reason, sizeof reason, "%s wrote value %d (%g), past the %d it has", what, i, p[i], from);
            test_fail(reason);
        }
}

static void expect_untouched_doubles(const double *p, int from, int to, const char *what) {
    int i;
    char reason[512];
    for (i = from; i < to; i++)
        if (p[i] != SENTINEL_DOUBLE) {
            snprintf(reason, sizeof reason, "%s wrote value %d (%g), past the %d it has", what, i, p[i], from);
            test_fail(reason);
        }
}

static void expect_close(double value, double expected, double tolerance, const char *what) {
    if (!(fabs(value - expected) <= tolerance)) {
        char reason[512];
        snprintf(reason, sizeof reason, "%s is %.10g, expected %.10g", what, value, expected);
        test_fail(reason);
    }
}

static void expect_string(const char *value, const char *expected, const char *what) {
    if (strcmp(value, expected) != 0) {
        char reason[512];
        snprintf(reason, sizeof reason, "%s is '%.64s', expected '%s'", what, value, expected);
        test_fail(reason);
    }
}

/* a name in a BMI_MAX_VAR_NAME buffer */
static char *name_buffer(const char *name) {
    char *buffer = calloc(BMI_MAX_VAR_NAME, 1);
    if (buffer == NULL) test_fail("out of memory");
    strncpy(buffer, name, BMI_MAX_VAR_NAME - 1);
    return buffer;
}

/* a copy of a string whose NUL is the last byte of a page, with a page that
 * cannot be read after it: reading past the end of the string crashes */
static const char *guarded_string(const char *string) {
    long page = sysconf(_SC_PAGESIZE);
    size_t length = strlen(string) + 1;
    char *pages;
    if (page <= 0 || length > (size_t)page) test_fail("guarded_string: bad page size");
    pages = mmap(NULL, 2 * (size_t)page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (pages == MAP_FAILED) test_fail("guarded_string: mmap failed");
    if (mprotect(pages + page, (size_t)page, PROT_NONE) != 0) test_fail("guarded_string: mprotect failed");
    memcpy(pages + page - length, string, length);
    return pages + page - length;
}

static void initialize_model(void) {
    char *config = name_buffer(CONFIG_FILE);
    expect_success(BMI(initialize)(config), "initialize");
    free(config);
}

static double current_time(void) {
    double time = NAN;
    expect_success(BMI(get_current_time)(&time), "get_current_time");
    return time;
}

/* length of one step, measured by taking one */
static double measured_step(double *start) {
    expect_success(BMI(get_start_time)(start), "get_start_time");
    expect_success(BMI(update)(), "update");
    return current_time() - *start;
}

static int var_grid(const char *name) {
    char *var = name_buffer(name);
    int grid = -1;
    expect_success(BMI(get_var_grid)(var, &grid), "get_var_grid");
    free(var);
    return grid;
}

/* number of values of a variable: the size of its grid */
static int var_size(const char *name) {
    int size = -1;
    expect_success(BMI(get_grid_size)(var_grid(name), &size), "get_grid_size");
    if (size <= 0) test_fail("get_grid_size returned a size <= 0");
    return size;
}

static int grid_rank(int grid) {
    int rank = -1;
    expect_success(BMI(get_grid_rank)(grid, &rank), "get_grid_rank");
    return rank;
}

/* ---------------------------------------------------------------------- */

static void check_component_name(void) {
    char name[BMI_MAX_COMPONENT_NAME];
    memset(name, 0, sizeof name);
    expect_success(BMI(get_component_name)(name), "get_component_name");
    if (strncmp(name, "WRF-Hydro", 9) != 0) test_fail("component name does not start with 'WRF-Hydro'");
}

/* every function of bmi_wrf_hydro_nwm.h is exported, under its name */
static void check_exports(void) {
    static const char *const functions[] = {
        "initialize", "update", "update_until", "finalize",
        "get_component_name", "get_input_item_count", "get_output_item_count",
        "get_input_var_names", "get_output_var_names",
        "get_var_grid", "get_var_type", "get_var_units", "get_var_itemsize",
        "get_var_nbytes", "get_var_location",
        "get_current_time", "get_start_time", "get_end_time", "get_time_units", "get_time_step",
        "get_value", "get_value_ptr", "get_value_at_indices", "set_value", "set_value_at_indices",
        "get_value_int", "get_value_float", "get_value_double",
        "get_value_ptr_int", "get_value_ptr_float", "get_value_ptr_double",
        "get_value_at_indices_int", "get_value_at_indices_float", "get_value_at_indices_double",
        "set_value_int", "set_value_float", "set_value_double",
        "set_value_at_indices_int", "set_value_at_indices_float", "set_value_at_indices_double",
        "get_grid_rank", "get_grid_size", "get_grid_type",
        "get_grid_shape", "get_grid_spacing", "get_grid_origin",
        "get_grid_x", "get_grid_y", "get_grid_z",
        "get_grid_node_count", "get_grid_edge_count", "get_grid_face_count",
        "get_grid_edge_nodes", "get_grid_face_edges", "get_grid_face_nodes",
        "get_grid_nodes_per_face"};
    size_t i;
    for (i = 0; i < sizeof functions / sizeof functions[0]; i++) symbol(functions[i]);
    printf("  %zu functions exported\n", sizeof functions / sizeof functions[0]);
}

static void check_initialize_update(void) {
    double start;
    initialize_model();
    if (!(measured_step(&start) > 0)) test_fail("update did not advance the current time");
}

/* get_time_step equals the time one update advances */
static void check_time_step(void) {
    double start, step, reported = NAN;
    initialize_model();
    step = measured_step(&start);
    expect_success(BMI(get_time_step)(&reported), "get_time_step");
    expect_close(reported, step, 1e-9 * fabs(step), "get_time_step");
}

/* update_until takes the time by value */
static void check_update_until(void) {
    double start, step, target;
    initialize_model();
    step = measured_step(&start);
    target = start + 3 * step;
    expect_success(BMI(update_until)(target), "update_until");
    expect_close(current_time(), target, 1e-9 * fabs(target), "the current time after update_until");
}

/* the names come in buffers that names[i] points to, NUL-terminated */
static void check_var_names(__typeof__(&get_input_item_count) count_function,
                            __typeof__(&get_input_var_names) names_function, const char *what) {
    int count = -1, i;
    char **names, *buffers;
    char reason[512];
    initialize_model();
    expect_success(count_function(&count), "the item count");
    if (count <= 0) test_fail("item count <= 0");
    buffers = checked_malloc((size_t)count * BMI_MAX_VAR_NAME);
    memset(buffers, 'X', (size_t)count * BMI_MAX_VAR_NAME);
    names = checked_malloc((size_t)count * sizeof *names);
    for (i = 0; i < count; i++) names[i] = buffers + (size_t)i * BMI_MAX_VAR_NAME;
    expect_success(names_function(names), what);
    for (i = 0; i < count; i++) {
        if (memchr(names[i], '\0', BMI_MAX_VAR_NAME) == NULL || names[i][0] == '\0') {
            snprintf(reason, sizeof reason, "%s: name %d is empty or not NUL-terminated", what, i);
            test_fail(reason);
        }
        printf("  %s: %s\n", what, names[i]);
    }
    free(names);
    free(buffers);
}

/* the types C names them, with their sizes */
static void check_var_type(void) {
    static const char *const vars[] = {"IVGTYP", "ISLTYP", "moddrain", "soldrain", "streamflow", "SMOIS",
                                       "RESHT"};
    static const char *const types[] = {"int", "int", "float", "float", "float", "float", "double"};
    static const int sizes[] = {sizeof(int), sizeof(int), sizeof(float), sizeof(float), sizeof(float),
                                sizeof(float), sizeof(double)};
    char type[BMI_MAX_TYPE_NAME];
    int i, itemsize, nbytes;
    initialize_model();
    for (i = 0; i < (int)(sizeof vars / sizeof *vars); i++) {
        char *var = name_buffer(vars[i]);
        expect_success(BMI(get_var_type)(var, type), "get_var_type");
        expect_string(type, types[i], vars[i]);
        expect_success(BMI(get_var_itemsize)(var, &itemsize), "get_var_itemsize");
        expect_true(itemsize == sizes[i], "get_var_itemsize is not the size of the C type");
        expect_success(BMI(get_var_nbytes)(var, &nbytes), "get_var_nbytes");
        expect_true(nbytes == itemsize * var_size(vars[i]), "get_var_nbytes is not itemsize times the size");
        free(var);
    }
}

static void check_var_location(void) {
    char location[BMI_MAX_LOCATION_NAME];
    char *var = name_buffer("IVGTYP");
    initialize_model();
    memset(location, 'X', sizeof location);
    expect_success(BMI(get_var_location)(var, location), "get_var_location");
    if (memchr(location, '\0', sizeof location) == NULL)
        test_fail("get_var_location did not NUL-terminate the location");
    expect_string(location, "node", "get_var_location('IVGTYP')");
    free(var);
}

static void check_get_value_int(void) {
    int n, *values;
    char *var = name_buffer("IVGTYP");
    initialize_model();
    n = var_size("IVGTYP");
    values = int_buffer(n);
    expect_success(BMI(get_value_int)(var, values), "get_value_int");
    expect_true(values[0] != SENTINEL_INT && values[n - 1] != SENTINEL_INT, "get_value_int left values unwritten");
    expect_untouched_ints(values, n, n + N_GUARD, "get_value_int");
    free(values);
    free(var);
}

/* a real output, on the channel network: after an update the Croton
 * channels carry water */
static void check_get_value_float(void) {
    int n, i, n_flowing = 0;
    float *values;
    char *var = name_buffer("streamflow");
    char reason[256];
    initialize_model();
    expect_success(BMI(update)(), "update");
    n = var_size("streamflow");
    values = float_buffer(n);
    expect_success(BMI(get_value_float)(var, values), "get_value_float");
    for (i = 0; i < n; i++) {
        if (values[i] == SENTINEL_FLOAT) test_fail("get_value_float left values unwritten");
        if (!isfinite(values[i])) {
            snprintf(reason, sizeof reason, "streamflow value %d is not finite", i);
            test_fail(reason);
        }
        if (values[i] > 0) n_flowing++;
    }
    expect_untouched_floats(values, n, n + N_GUARD, "get_value_float");
    if (n_flowing == 0) test_fail("streamflow is 0 everywhere after an update");
    printf("  streamflow: %d values, %d of them > 0\n", n, n_flowing);
    free(values);
    free(var);
}

/* get_value, for a value of any type, gives what get_value_<type> gives */
static void check_get_value(void) {
    static const char *const vars[] = {"IVGTYP", "soldrain", "streamflow"};
    int i, n;
    initialize_model();
    expect_success(BMI(update)(), "update");
    for (i = 0; i < 3; i++) {
        char *var = name_buffer(vars[i]);
        n = var_size(vars[i]);
        if (i == 0) {
            int *typed = int_buffer(n), *any = int_buffer(n);
            expect_success(BMI(get_value_int)(var, typed), "get_value_int");
            expect_success(BMI(get_value)(var, any), "get_value");
            expect_true(memcmp(typed, any, (size_t)n * sizeof *any) == 0, "get_value differs from get_value_int");
            expect_untouched_ints(any, n, n + N_GUARD, "get_value");
            free(typed);
            free(any);
        } else {
            float *typed = float_buffer(n), *any = float_buffer(n);
            expect_success(BMI(get_value_float)(var, typed), "get_value_float");
            expect_success(BMI(get_value)(var, any), "get_value");
            expect_true(memcmp(typed, any, (size_t)n * sizeof *any) == 0, "get_value differs from get_value_float");
            expect_untouched_floats(any, n, n + N_GUARD, "get_value");
            free(typed);
            free(any);
        }
        free(var);
    }
}

/* get_value_ptr points at the model's own values: they are what get_value
 * gives, writing through it changes them, and they follow update */
static void check_get_value_ptr(void) {
    int n, old, *ivgtyp = NULL, *values;
    float *flow = NULL, *copy;
    void *any = NULL;
    char *var = name_buffer("IVGTYP"), *qvar = name_buffer("streamflow");
    char *unknown = name_buffer("NOT_A_VARIABLE");
    initialize_model();
    expect_success(BMI(update)(), "update");

    n = var_size("IVGTYP");
    values = int_buffer(n);
    expect_success(BMI(get_value_ptr_int)(var, &ivgtyp), "get_value_ptr_int");
    expect_true(ivgtyp != NULL, "get_value_ptr_int gave NULL");
    expect_success(BMI(get_value_ptr)(var, &any), "get_value_ptr");
    expect_true(any == (void *)ivgtyp, "get_value_ptr and get_value_ptr_int point at different values");
    expect_success(BMI(get_value_int)(var, values), "get_value_int");
    expect_true(memcmp(ivgtyp, values, (size_t)n * sizeof *values) == 0,
                "the values at get_value_ptr_int are not those of get_value_int");
    old = ivgtyp[n - 1];
    ivgtyp[n - 1] = old + 1;
    expect_success(BMI(get_value_int)(var, values), "get_value_int");
    expect_true(values[n - 1] == old + 1, "a value written through get_value_ptr_int is not in get_value_int");
    ivgtyp[n - 1] = old;

    n = var_size("streamflow");
    copy = float_buffer(n);
    expect_success(BMI(get_value_ptr_float)(qvar, &flow), "get_value_ptr_float");
    expect_true(flow != NULL, "get_value_ptr_float gave NULL");
    expect_success(BMI(update)(), "update");
    expect_success(BMI(get_value_float)(qvar, copy), "get_value_float");
    expect_true(memcmp(flow, copy, (size_t)n * sizeof *copy) == 0,
                "after update, the values at get_value_ptr_float are not those of get_value_float");

    any = (void *)var;
    expect_failure(BMI(get_value_ptr)(unknown, &any), "get_value_ptr('NOT_A_VARIABLE')");
    expect_true(any == NULL, "a failed get_value_ptr did not give NULL");
    expect_failure(BMI(get_value_ptr_float)(var, &flow), "get_value_ptr_float('IVGTYP'), an integer");
    free(values);
    free(copy);
    free(var);
    free(qvar);
    free(unknown);
}

/* 0-based indices and a count */
static void check_get_value_at_indices_standard(void) {
    int n, *full, *dest, inds[2];
    float *fdest;
    char *var = name_buffer("IVGTYP"), *qvar = name_buffer("streamflow");
    char reason[256];
    initialize_model();
    n = var_size("IVGTYP");
    full = int_buffer(n);
    expect_success(BMI(get_value_int)(var, full), "get_value_int");
    inds[0] = 0;
    inds[1] = n - 1;
    dest = int_buffer(2);
    expect_success(BMI(get_value_at_indices_int)(var, dest, inds, 2),
                   "get_value_at_indices_int(name, dest, {0, n-1}, 2)");
    if (dest[0] != full[0] || dest[1] != full[n - 1]) {
        snprintf(reason, sizeof reason, "got {%d, %d} at indices {0, %d}, expected {%d, %d}",
                 dest[0], dest[1], n - 1, full[0], full[n - 1]);
        test_fail(reason);
    }
    expect_untouched_ints(dest, 2, 2 + N_GUARD, "get_value_at_indices_int");
    free(dest);
    dest = int_buffer(2);
    expect_success(BMI(get_value_at_indices)(var, dest, inds, 2), "get_value_at_indices(name, dest, {0, n-1}, 2)");
    expect_true(dest[0] == full[0] && dest[1] == full[n - 1], "get_value_at_indices differs from get_value");
    expect_untouched_ints(dest, 2, 2 + N_GUARD, "get_value_at_indices");

    /* count 0: nothing to get */
    expect_success(BMI(get_value_at_indices_int)(var, dest + 2, inds, 0), "get_value_at_indices_int with count 0");
    expect_untouched_ints(dest, 2, 2 + N_GUARD, "get_value_at_indices_int with count 0");

    /* a real variable, through the untyped function */
    expect_success(BMI(update)(), "update");
    n = var_size("streamflow");
    inds[0] = n - 1;
    inds[1] = 0;
    fdest = float_buffer(2);
    expect_success(BMI(get_value_at_indices)(qvar, fdest, inds, 2), "get_value_at_indices('streamflow')");
    {
        float *flow = float_buffer(n);
        expect_success(BMI(get_value_float)(qvar, flow), "get_value_float");
        expect_true(fdest[0] == flow[n - 1] && fdest[1] == flow[0],
                    "get_value_at_indices('streamflow') differs from get_value_float");
        free(flow);
    }
    expect_untouched_floats(fdest, 2, 2 + N_GUARD, "get_value_at_indices('streamflow')");
    free(full);
    free(dest);
    free(fdest);
    free(var);
    free(qvar);
}

/* set_value_at_indices, 0-based, typed and untyped */
static void check_set_value_at_indices(void) {
    int n, i, *full, *after, inds[3], src[3];
    float fsrc[2] = {1.5f, 2.5f}, fget[2];
    char *var = name_buffer("IVGTYP"), *mvar = name_buffer("moddrain");
    initialize_model();
    n = var_size("IVGTYP");
    full = int_buffer(n);
    after = int_buffer(n);
    expect_success(BMI(get_value_int)(var, full), "get_value_int");
    inds[0] = 0;
    inds[1] = 5;
    inds[2] = n - 1;
    for (i = 0; i < 3; i++) src[i] = full[inds[i]] + 1;
    expect_success(BMI(set_value_at_indices_int)(var, inds, 3, src), "set_value_at_indices_int");
    expect_success(BMI(get_value_int)(var, after), "get_value_int");
    for (i = 0; i < n; i++) {
        int expected = full[i];
        if (i == inds[0]) expected = src[0];
        if (i == inds[1]) expected = src[1];
        if (i == inds[2]) expected = src[2];
        expect_true(after[i] == expected, "set_value_at_indices_int did not set exactly the values at the indices");
    }
    /* back, through the untyped function */
    for (i = 0; i < 3; i++) src[i] = full[inds[i]];
    expect_success(BMI(set_value_at_indices)(var, inds, 3, src), "set_value_at_indices");
    expect_success(BMI(get_value_int)(var, after), "get_value_int");
    expect_true(memcmp(after, full, (size_t)n * sizeof *full) == 0, "set_value_at_indices did not restore the values");
    /* count 0 changes nothing */
    expect_success(BMI(set_value_at_indices_int)(var, inds, 0, src), "set_value_at_indices_int with count 0");
    /* a real input */
    inds[0] = 1;
    inds[1] = 2;
    expect_success(BMI(set_value_at_indices)(mvar, inds, 2, fsrc), "set_value_at_indices('moddrain')");
    expect_success(BMI(get_value_at_indices_float)(mvar, fget, inds, 2), "get_value_at_indices_float('moddrain')");
    expect_true(fget[0] == fsrc[0] && fget[1] == fsrc[1], "moddrain does not have the values set at the indices");
    free(full);
    free(after);
    free(var);
    free(mvar);
}

/* set_value, typed and untyped; an output refuses it */
static void check_set_value(void) {
    int n, *full, *changed, *after;
    float *drain, *drain_after;
    char *var = name_buffer("IVGTYP"), *out = name_buffer("soldrain");
    initialize_model();
    n = var_size("IVGTYP");
    full = int_buffer(n);
    changed = int_buffer(n);
    after = int_buffer(n);
    expect_success(BMI(get_value_int)(var, full), "get_value_int");
    memcpy(changed, full, (size_t)n * sizeof *full);
    changed[0] = full[0] + 1;
    expect_success(BMI(set_value)(var, changed), "set_value");
    expect_success(BMI(get_value_int)(var, after), "get_value_int");
    expect_true(memcmp(after, changed, (size_t)n * sizeof *after) == 0, "get_value does not give what set_value set");
    expect_success(BMI(set_value_int)(var, full), "set_value_int");
    expect_success(BMI(get_value_int)(var, after), "get_value_int");
    expect_true(memcmp(after, full, (size_t)n * sizeof *after) == 0, "get_value does not give what set_value_int set");

    n = var_size("soldrain");
    drain = float_buffer(n);
    drain_after = float_buffer(n);
    expect_success(BMI(get_value_float)(out, drain), "get_value_float('soldrain')");
    drain[0] += 1;
    expect_failure(BMI(set_value)(out, drain), "set_value('soldrain'), an output");
    expect_failure(BMI(set_value_float)(out, drain), "set_value_float('soldrain'), an output");
    drain[0] -= 1;
    expect_success(BMI(get_value_float)(out, drain_after), "get_value_float('soldrain')");
    expect_true(memcmp(drain, drain_after, (size_t)n * sizeof *drain) == 0, "soldrain changed");
    free(full);
    free(changed);
    free(after);
    free(drain);
    free(drain_after);
    free(var);
    free(out);
}

/* the land grid: arguments ny nx y0 x0 dy dx (as bmi.grid.x_y.IVGTYP) */
static void check_grid_land(void) {
    int ny = arg_int(0), nx = arg_int(1);
    double y0 = arg_double(2), x0 = arg_double(3), dy = arg_double(4), dx = arg_double(5);
    int grid, i, count, *shape;
    double *spacing, *origin, *x, *y, *z;
    char type[BMI_MAX_TYPE_NAME];
    initialize_model();
    grid = var_grid("IVGTYP");
    expect_success(BMI(get_grid_type)(grid, type), "get_grid_type");
    expect_string(type, "uniform_rectilinear", "get_grid_type");
    expect_true(grid_rank(grid) == 2, "get_grid_rank is not 2");
    expect_true(var_size("IVGTYP") == ny * nx, "get_grid_size is not ny * nx");
    expect_success(BMI(get_grid_node_count)(grid, &count), "get_grid_node_count");
    expect_true(count == ny * nx, "get_grid_node_count is not ny * nx");

    shape = int_buffer(2);
    expect_success(BMI(get_grid_shape)(grid, shape), "get_grid_shape");
    expect_true(shape[0] == ny && shape[1] == nx, "get_grid_shape is not [ny, nx]");
    expect_untouched_ints(shape, 2, 2 + N_GUARD, "get_grid_shape");
    spacing = double_buffer(2);
    expect_success(BMI(get_grid_spacing)(grid, spacing), "get_grid_spacing");
    expect_close(spacing[0], dy, 1e-6, "get_grid_spacing[0]");
    expect_close(spacing[1], dx, 1e-6, "get_grid_spacing[1]");
    expect_untouched_doubles(spacing, 2, 2 + N_GUARD, "get_grid_spacing");
    origin = double_buffer(2);
    expect_success(BMI(get_grid_origin)(grid, origin), "get_grid_origin");
    expect_close(origin[0], y0, 1.0, "get_grid_origin[0], y");
    expect_close(origin[1], x0, 1.0, "get_grid_origin[1], x");
    expect_untouched_doubles(origin, 2, 2 + N_GUARD, "get_grid_origin");

    x = double_buffer(nx);
    y = double_buffer(ny);
    expect_success(BMI(get_grid_x)(grid, x), "get_grid_x");
    expect_success(BMI(get_grid_y)(grid, y), "get_grid_y");
    expect_close(x[0], x0, 1.0, "x[0]");
    expect_close(y[0], y0, 1.0, "y[0]");
    for (i = 1; i < nx; i++) expect_close(x[i] - x[i - 1], dx, 1.0, "the step between x values");
    for (i = 1; i < ny; i++) expect_close(y[i] - y[i - 1], dy, 1.0, "the step between y values");
    expect_untouched_doubles(x, nx, nx + N_GUARD, "get_grid_x");
    expect_untouched_doubles(y, ny, ny + N_GUARD, "get_grid_y");

    /* no z, edges or faces */
    z = double_buffer(0);
    expect_failure(BMI(get_grid_z)(grid, z), "get_grid_z of the land grid");
    expect_untouched_doubles(z, 0, N_GUARD, "get_grid_z of the land grid");
    expect_failure(BMI(get_grid_edge_count)(grid, &count), "get_grid_edge_count of the land grid");
    expect_failure(BMI(get_grid_face_count)(grid, &count), "get_grid_face_count of the land grid");
    free(shape);
    free(spacing);
    free(origin);
    free(x);
    free(y);
    free(z);
}

/* the soil grid: arguments nz ny nx z... (as bmi.grid.rectilinear.SMOIS and
 * bmi.grid.soil_axes.SMOIS). The binding works out how many values to write
 * from the grid's type and shape: x, y and z have nx, ny and nz. */
static void check_grid_soil(void) {
    int nz = arg_int(0), ny = arg_int(1), nx = arg_int(2);
    int grid, land, i, *shape;
    double *x, *y, *z, *land_x, *land_y, *spacing, *origin;
    char type[BMI_MAX_TYPE_NAME];
    initialize_model();
    grid = var_grid("SMOIS");
    land = var_grid("IVGTYP");
    expect_success(BMI(get_grid_type)(grid, type), "get_grid_type");
    expect_string(type, "rectilinear", "get_grid_type");
    expect_true(grid_rank(grid) == 3, "get_grid_rank is not 3");
    expect_true(var_size("SMOIS") == nz * ny * nx, "get_grid_size is not nz * ny * nx");
    shape = int_buffer(3);
    expect_success(BMI(get_grid_shape)(grid, shape), "get_grid_shape");
    expect_true(shape[0] == nz && shape[1] == ny && shape[2] == nx, "get_grid_shape is not [nz, ny, nx]");
    expect_untouched_ints(shape, 3, 3 + N_GUARD, "get_grid_shape");

    x = double_buffer(nx);
    y = double_buffer(ny);
    z = double_buffer(nz);
    land_x = double_buffer(nx);
    land_y = double_buffer(ny);
    expect_success(BMI(get_grid_x)(grid, x), "get_grid_x");
    expect_success(BMI(get_grid_y)(grid, y), "get_grid_y");
    expect_success(BMI(get_grid_z)(grid, z), "get_grid_z");
    expect_untouched_doubles(x, nx, nx + N_GUARD, "get_grid_x");
    expect_untouched_doubles(y, ny, ny + N_GUARD, "get_grid_y");
    expect_untouched_doubles(z, nz, nz + N_GUARD, "get_grid_z");
    expect_success(BMI(get_grid_x)(land, land_x), "get_grid_x of the land grid");
    expect_success(BMI(get_grid_y)(land, land_y), "get_grid_y of the land grid");
    expect_true(memcmp(x, land_x, (size_t)nx * sizeof *x) == 0, "x differs from the land grid's");
    expect_true(memcmp(y, land_y, (size_t)ny * sizeof *y) == 0, "y differs from the land grid's");
    for (i = 0; i < nz; i++) expect_close(z[i], arg_double(3 + i), 1e-6, "a z value");

    /* a rectilinear grid has no spacing or origin */
    spacing = double_buffer(3);
    origin = double_buffer(3);
    expect_failure(BMI(get_grid_spacing)(grid, spacing), "get_grid_spacing of the soil grid");
    expect_failure(BMI(get_grid_origin)(grid, origin), "get_grid_origin of the soil grid");
    expect_untouched_doubles(spacing, 3, 3 + N_GUARD, "get_grid_spacing");
    expect_untouched_doubles(origin, 3, 3 + N_GUARD, "get_grid_origin");
    free(shape);
    free(x);
    free(y);
    free(z);
    free(land_x);
    free(land_y);
    free(spacing);
    free(origin);
}

/* the channel network: arguments n_nodes n_edges lat_min lat_max lon_min
 * lon_max (as bmi.grid.unstructured.streamflow and bmi.grid.lon_lat) */
static void check_grid_channel(void) {
    int n_nodes = arg_int(0), n_edges = arg_int(1);
    double lat_min = arg_double(2), lat_max = arg_double(3), lon_min = arg_double(4), lon_max = arg_double(5);
    int grid, i, count, *edge_nodes, *nodes_per_face, *face_edges, *face_nodes, *shape;
    double *x, *y, *spacing, *origin, *z;
    char type[BMI_MAX_TYPE_NAME];
    char reason[256];
    initialize_model();
    grid = var_grid("streamflow");
    expect_success(BMI(get_grid_type)(grid, type), "get_grid_type");
    expect_string(type, "unstructured", "get_grid_type");
    expect_true(grid_rank(grid) == 2, "get_grid_rank is not 2");
    expect_success(BMI(get_grid_node_count)(grid, &count), "get_grid_node_count");
    expect_true(count == n_nodes && var_size("streamflow") == n_nodes, "the node count or the size is not n_nodes");
    expect_success(BMI(get_grid_edge_count)(grid, &count), "get_grid_edge_count");
    expect_true(count == n_edges, "get_grid_edge_count is not n_edges");
    expect_success(BMI(get_grid_face_count)(grid, &count), "get_grid_face_count");
    expect_true(count == 0, "get_grid_face_count is not 0");

    edge_nodes = int_buffer(2 * n_edges);
    expect_success(BMI(get_grid_edge_nodes)(grid, edge_nodes), "get_grid_edge_nodes");
    for (i = 0; i < 2 * n_edges; i++)
        if (edge_nodes[i] < 0 || edge_nodes[i] >= n_nodes) {
            snprintf(reason, sizeof reason, "edge node id %d is %d, not in [0, %d)", i, edge_nodes[i], n_nodes);
            test_fail(reason);
        }
    expect_untouched_ints(edge_nodes, 2 * n_edges, 2 * n_edges + N_GUARD, "get_grid_edge_nodes");

    x = double_buffer(n_nodes);
    y = double_buffer(n_nodes);
    expect_success(BMI(get_grid_x)(grid, x), "get_grid_x");
    expect_success(BMI(get_grid_y)(grid, y), "get_grid_y");
    for (i = 0; i < n_nodes; i++) {
        if (!(x[i] >= lon_min && x[i] <= lon_max) || !(y[i] >= lat_min && y[i] <= lat_max)) {
            snprintf(reason, sizeof reason, "node %d is at (%g, %g), outside the basin", i, x[i], y[i]);
            test_fail(reason);
        }
    }
    expect_untouched_doubles(x, n_nodes, n_nodes + N_GUARD, "get_grid_x");
    expect_untouched_doubles(y, n_nodes, n_nodes + N_GUARD, "get_grid_y");

    /* no faces: the face arrays are empty */
    nodes_per_face = int_buffer(0);
    face_edges = int_buffer(0);
    face_nodes = int_buffer(0);
    expect_success(BMI(get_grid_nodes_per_face)(grid, nodes_per_face), "get_grid_nodes_per_face");
    expect_success(BMI(get_grid_face_edges)(grid, face_edges), "get_grid_face_edges");
    expect_success(BMI(get_grid_face_nodes)(grid, face_nodes), "get_grid_face_nodes");
    expect_untouched_ints(nodes_per_face, 0, N_GUARD, "get_grid_nodes_per_face");
    expect_untouched_ints(face_edges, 0, N_GUARD, "get_grid_face_edges");
    expect_untouched_ints(face_nodes, 0, N_GUARD, "get_grid_face_nodes");

    /* the functions of structured grids fail; they write at most a value per dimension */
    shape = int_buffer(2);
    spacing = double_buffer(2);
    origin = double_buffer(2);
    z = double_buffer(0);
    expect_failure(BMI(get_grid_shape)(grid, shape), "get_grid_shape of the channel network");
    expect_failure(BMI(get_grid_spacing)(grid, spacing), "get_grid_spacing of the channel network");
    expect_failure(BMI(get_grid_origin)(grid, origin), "get_grid_origin of the channel network");
    expect_failure(BMI(get_grid_z)(grid, z), "get_grid_z of the channel network");
    expect_untouched_ints(shape, 2, 2 + N_GUARD, "get_grid_shape");
    expect_untouched_doubles(spacing, 2, 2 + N_GUARD, "get_grid_spacing");
    expect_untouched_doubles(origin, 2, 2 + N_GUARD, "get_grid_origin");
    expect_untouched_doubles(z, 0, N_GUARD, "get_grid_z");
    free(edge_nodes);
    free(x);
    free(y);
    free(nodes_per_face);
    free(face_edges);
    free(face_nodes);
    free(shape);
    free(spacing);
    free(origin);
    free(z);
}

/* bad arguments fail, and write nothing */
static void check_errors(void) {
    int n, i, count, *ints, inds[1];
    double *doubles;
    float *floats;
    char *var = name_buffer("IVGTYP"), *out = name_buffer("soldrain");
    char *unknown = name_buffer("NOT_A_VARIABLE");
    char **names, *buffers;
    initialize_model();
    n = var_size("IVGTYP");

    /* an unknown name (a scalar result becomes -1) */
    ints = int_buffer(0);
    expect_failure(BMI(get_var_grid)(unknown, &count), "get_var_grid('NOT_A_VARIABLE')");
    expect_failure(BMI(get_value)(unknown, ints), "get_value('NOT_A_VARIABLE')");
    expect_failure(BMI(get_value_int)(unknown, ints), "get_value_int('NOT_A_VARIABLE')");
    expect_failure(BMI(set_value)(unknown, ints), "set_value('NOT_A_VARIABLE')");
    expect_untouched_ints(ints, 0, N_GUARD, "a call with an unknown name");
    free(ints);

    /* an unknown grid */
    doubles = double_buffer(0);
    ints = int_buffer(0);
    expect_failure(BMI(get_grid_rank)(99, &count), "get_grid_rank(99)");
    expect_failure(BMI(get_grid_shape)(99, ints), "get_grid_shape(99)");
    expect_failure(BMI(get_grid_x)(99, doubles), "get_grid_x(99)");
    expect_failure(BMI(get_grid_spacing)(-1, doubles), "get_grid_spacing(-1)");
    expect_failure(BMI(get_grid_edge_nodes)(99, ints), "get_grid_edge_nodes(99)");
    expect_untouched_ints(ints, 0, N_GUARD, "a call with an unknown grid");
    expect_untouched_doubles(doubles, 0, N_GUARD, "a call with an unknown grid");
    free(doubles);
    free(ints);

    /* a buffer of the wrong type, a NULL buffer */
    floats = float_buffer(n);
    expect_failure(BMI(get_value_float)(var, floats), "get_value_float('IVGTYP'), an integer");
    expect_failure(BMI(set_value_int)(out, (int *)floats), "set_value_int('soldrain'), a real");
    expect_untouched_floats(floats, 0, n + N_GUARD, "a call with a buffer of the wrong type");
    free(floats);
    expect_failure(BMI(get_value)(var, NULL), "get_value('IVGTYP', NULL)");
    expect_failure(BMI(set_value)(var, NULL), "set_value('IVGTYP', NULL)");

    /* bad indices and counts */
    ints = int_buffer(1);
    inds[0] = n;
    expect_failure(BMI(get_value_at_indices_int)(var, ints, inds, 1), "get_value_at_indices_int at index n");
    expect_failure(BMI(get_value_at_indices)(var, ints, inds, 1), "get_value_at_indices at index n");
    inds[0] = -1;
    expect_failure(BMI(get_value_at_indices_int)(var, ints, inds, 1), "get_value_at_indices_int at index -1");
    expect_failure(BMI(set_value_at_indices_int)(var, inds, 1, ints), "set_value_at_indices_int at index -1");
    inds[0] = 0;
    expect_failure(BMI(get_value_at_indices_int)(var, ints, inds, -1), "get_value_at_indices_int with count -1");
    expect_failure(BMI(set_value_at_indices)(var, inds, -1, ints), "set_value_at_indices with count -1");
    expect_untouched_ints(ints, 0, 1 + N_GUARD, "a call with a bad index or count");
    free(ints);

    /* a NULL among the name buffers: nothing is written */
    expect_success(BMI(get_input_item_count)(&count), "get_input_item_count");
    buffers = checked_malloc((size_t)count * BMI_MAX_VAR_NAME);
    memset(buffers, 'X', (size_t)count * BMI_MAX_VAR_NAME);
    names = checked_malloc((size_t)count * sizeof *names);
    for (i = 0; i < count; i++) names[i] = buffers + (size_t)i * BMI_MAX_VAR_NAME;
    names[count - 1] = NULL;
    expect_failure(BMI(get_input_var_names)(names), "get_input_var_names with a NULL buffer");
    for (i = 0; i < count - 1; i++) expect_true(names[i][0] == 'X', "get_input_var_names wrote a name, then failed");
    expect_failure(BMI(get_input_var_names)(NULL), "get_input_var_names(NULL)");
    free(names);
    free(buffers);
    free(var);
    free(out);
    free(unknown);
}

/* names given as short C strings are read up to their NUL and no further:
 * each name ends just before a page that cannot be read */
static void check_short_names(void) {
    int grid = -1, size = -1, n, i, *values;
    char type[BMI_MAX_TYPE_NAME], units[BMI_MAX_UNITS_NAME];
    expect_success(BMI(initialize)(guarded_string(CONFIG_FILE)), "initialize");
    expect_success(BMI(get_var_grid)(guarded_string("IVGTYP"), &grid), "get_var_grid");
    expect_success(BMI(get_grid_size)(grid, &size), "get_grid_size");
    if (size <= 0) test_fail("get_grid_size returned a size <= 0");
    expect_success(BMI(get_var_type)(guarded_string("IVGTYP"), type), "get_var_type");
    expect_string(type, "int", "get_var_type('IVGTYP')");
    expect_success(BMI(get_var_units)(guarded_string("soldrain"), units), "get_var_units");
    n = size;
    values = int_buffer(n);
    expect_success(BMI(get_value_int)(guarded_string("IVGTYP"), values), "get_value_int");
    for (i = 0; i < n; i++)
        if (values[i] == SENTINEL_INT) test_fail("get_value_int left values unwritten");
    expect_success(BMI(set_value_int)(guarded_string("IVGTYP"), values), "set_value_int");
    expect_success(BMI(get_value)(guarded_string("IVGTYP"), values), "get_value");
    free(values);
}

/* config_file reaches initialize: a directory that does not exist fails, and
 * the run directory works. The check runs in the run directory's parent,
 * and stays there: the model goes to the run directory and back. */
static void check_config_file(void) {
    const char *run_dir = getenv("BMI_TEST_RUN_DIR");
    char before[4096], after[4096];
    if (run_dir == NULL) test_fail("BMI_TEST_RUN_DIR is not set");
    if (getcwd(before, sizeof before) == NULL) test_fail("getcwd failed");
    expect_failure(BMI(initialize)(guarded_string("no_such_directory")), "initialize('no_such_directory')");
    expect_success(BMI(initialize)(guarded_string(run_dir)), "initialize(the run directory)");
    if (getcwd(after, sizeof after) == NULL) test_fail("getcwd failed");
    expect_string(after, before, "the current directory after initialize");
    expect_success(BMI(update)(), "update");
    expect_success(BMI(finalize)(), "finalize");
    if (getcwd(after, sizeof after) == NULL) test_fail("getcwd failed");
    expect_string(after, before, "the current directory after update and finalize");
}

/* the model runs in wrf_hydro's floating-point mode, but initialize, update
 * and finalize give the host back its own: on x86, MXCSR, which
 * holds flush-to-zero (FTZ) and denormals-are-zero (DAZ) */
static void check_fp_mode(void) {
#if defined(__x86_64__) || defined(__i386__)
    const unsigned int ftz_daz = 0x8040;
    unsigned int host = _mm_getcsr();
    char reason[256];
    initialize_model();
    if (_mm_getcsr() != host) {
        snprintf(reason, sizeof reason, "MXCSR was 0x%04x before initialize and 0x%04x after it",
                 host, _mm_getcsr());
        test_fail(reason);
    }
    expect_success(BMI(update)(), "update");
    expect_true(_mm_getcsr() == host, "update changed the host's MXCSR");
    /* a host that flushes denormals itself keeps doing so */
    _mm_setcsr(host | ftz_daz);
    expect_success(BMI(update)(), "update");
    expect_true(_mm_getcsr() == (host | ftz_daz), "update changed the MXCSR of a host with FTZ and DAZ");
    _mm_setcsr(host);
    expect_success(BMI(finalize)(), "finalize");
    expect_true(_mm_getcsr() == host, "finalize changed the host's MXCSR");
#else
    printf("BMI TEST NOTE: fp_mode checks MXCSR, which only x86 processors have\n");
#endif
}

static void check_finalize_returns(void) {
    initialize_model();
    expect_success(BMI(update)(), "update");
    printf("  calling finalize\n");
    fflush(stdout);
    expect_success(BMI(finalize)(), "finalize");
    printf("  finalize returned to the caller\n");
}

int main(int argc, char **argv) {
    if (argc < 3) {
        fprintf(stderr, "usage: %s <library> <check> [<expected value>...]\n", argv[0]);
        return 2;
    }
    check_name = argv[2];
    n_args = argc - 3;
    args = argv + 3;
    printf("BMI TEST START: %s\n", check_name);
    lib = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
    if (lib == NULL) test_fail(dlerror());

    if (strcmp(check_name, "component_name") == 0) check_component_name();
    else if (strcmp(check_name, "exports") == 0) check_exports();
    else if (strcmp(check_name, "initialize_update") == 0) check_initialize_update();
    else if (strcmp(check_name, "time_step") == 0) check_time_step();
    else if (strcmp(check_name, "update_until") == 0) check_update_until();
    else if (strcmp(check_name, "input_var_names") == 0)
        check_var_names(BMI(get_input_item_count), BMI(get_input_var_names), "get_input_var_names");
    else if (strcmp(check_name, "output_var_names") == 0)
        check_var_names(BMI(get_output_item_count), BMI(get_output_var_names), "get_output_var_names");
    else if (strcmp(check_name, "var_type") == 0) check_var_type();
    else if (strcmp(check_name, "var_location") == 0) check_var_location();
    else if (strcmp(check_name, "get_value_int") == 0) check_get_value_int();
    else if (strcmp(check_name, "get_value_float") == 0) check_get_value_float();
    else if (strcmp(check_name, "get_value") == 0) check_get_value();
    else if (strcmp(check_name, "get_value_ptr") == 0) check_get_value_ptr();
    else if (strcmp(check_name, "get_value_at_indices_standard") == 0) check_get_value_at_indices_standard();
    else if (strcmp(check_name, "set_value_at_indices") == 0) check_set_value_at_indices();
    else if (strcmp(check_name, "set_value") == 0) check_set_value();
    else if (strcmp(check_name, "grid_land") == 0) check_grid_land();
    else if (strcmp(check_name, "grid_soil") == 0) check_grid_soil();
    else if (strcmp(check_name, "grid_channel") == 0) check_grid_channel();
    else if (strcmp(check_name, "errors") == 0) check_errors();
    else if (strcmp(check_name, "short_names") == 0) check_short_names();
    else if (strcmp(check_name, "finalize_returns") == 0) check_finalize_returns();
    else if (strcmp(check_name, "fp_mode") == 0) check_fp_mode();
    else if (strcmp(check_name, "config_file") == 0) check_config_file();
    else test_fail("unknown check");

    printf("BMI TEST PASSED: %s\n", check_name);
    fflush(stdout);
    return 0;
}
