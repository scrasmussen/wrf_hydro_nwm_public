/* BMI ctests: the C binding, libbmi_wrf_hydro_nwm_bind_c.
 * usage: bmi_test_c_api <path to libbmi_wrf_hydro_nwm_bind_c> <check>
 *
 * The library is opened with dlopen and every function is looked up with
 * dlsym, so a missing symbol fails one check instead of the whole build.
 * The binding today takes scalar arguments by reference and has no "self"
 * argument; these checks use it as it is. Most checks pass names in buffers
 * of BMI_MAX_NAME bytes; short_names passes them as plain C strings (C6 in
 * PLAN.md).
 * Prints "BMI TEST PASSED: <check>" on success, like the Fortran checks. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#define BMI_SUCCESS 0
#define BMI_MAX_NAME 2048
#define SENTINEL_INT (-987654321)
#define SENTINEL_FLOAT (-9.87654e30f)
#define CONFIG_FILE "namelist.hrldas"

static const char *check_name = "(none)";
static void *lib = NULL;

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
        char reason[256];
        snprintf(reason, sizeof reason, "%s returned BMI_FAILURE (%d)", what, status);
        test_fail(reason);
    }
}

/* a name in a BMI_MAX_NAME buffer */
static char *name_buffer(const char *name) {
    char *buffer = calloc(BMI_MAX_NAME, 1);
    if (buffer == NULL) test_fail("out of memory");
    strncpy(buffer, name, BMI_MAX_NAME - 1);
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

/* the functions as the binding defines them today */
typedef int (*fn_void)(void);
typedef int (*fn_string_in)(const char *);
typedef int (*fn_string_out)(char *);
typedef int (*fn_double_out)(double *);
typedef int (*fn_double_in)(const double *);
typedef int (*fn_int_out)(int *);
typedef int (*fn_name_int_out)(const char *, int *);
typedef int (*fn_name_float_out)(const char *, float *);
typedef int (*fn_name_string_out)(const char *, char *);
typedef int (*fn_grid_int_out)(const int *, int *);
/* the standard C BMI form of get_value_at_indices: 0-based indices and a count */
typedef int (*fn_at_indices_standard)(const char *, int *, const int *, int);

static void initialize_model(void) {
    char *config = name_buffer(CONFIG_FILE);
    expect_success(((fn_string_in)symbol("initialize"))(config), "initialize");
    free(config);
}

static double current_time(void) {
    double time = NAN;
    expect_success(((fn_double_out)symbol("get_current_time"))(&time), "get_current_time");
    return time;
}

/* length of one step, measured by taking one */
static double measured_step(double *start) {
    expect_success(((fn_double_out)symbol("get_start_time"))(start), "get_start_time");
    expect_success(((fn_void)symbol("update"))(), "update");
    return current_time() - *start;
}

/* number of values of a variable, through get_var_grid and get_grid_size */
static int var_size(const char *name) {
    char *var = name_buffer(name);
    int grid = -1, size = -1;
    expect_success(((fn_name_int_out)symbol("get_var_grid"))(var, &grid), "get_var_grid");
    expect_success(((fn_grid_int_out)symbol("get_grid_size"))(&grid, &size), "get_grid_size");
    free(var);
    if (size <= 0) test_fail("get_grid_size returned a size <= 0");
    return size;
}

static void check_component_name(void) {
    char name[BMI_MAX_NAME];
    memset(name, 0, sizeof name);
    expect_success(((fn_string_out)symbol("get_component_name"))(name), "get_component_name");
    if (strncmp(name, "WRF-Hydro", 9) != 0) test_fail("component name does not start with 'WRF-Hydro'");
}

static void check_initialize_update(void) {
    double start;
    initialize_model();
    if (!(measured_step(&start) > 0)) test_fail("update did not advance the current time");
}

/* get_time_step equals the time one update advances */
static void check_time_step(void) {
    double start, step = NAN, reported = NAN;
    char message[256];
    initialize_model();
    step = measured_step(&start);
    expect_success(((fn_double_out)symbol("get_time_step"))(&reported), "get_time_step");
    if (fabs(reported - step) > 1e-9 * fabs(step)) {
        snprintf(message, sizeof message, "get_time_step returned %g, but one update advanced the time by %g",
                 reported, step);
        test_fail(message);
    }
}

static void check_update_until(void) {
    double start, step, target, now;
    char message[256];
    initialize_model();
    step = measured_step(&start);
    target = start + 3 * step;
    expect_success(((fn_double_in)symbol("update_until"))(&target), "update_until");
    now = current_time();
    if (fabs(now - target) > 1e-9 * fabs(target)) {
        snprintf(message, sizeof message, "current time %g after update_until(%g)", now, target);
        test_fail(message);
    }
}

static void check_get_grid_x_exported(void) {
    initialize_model();
    symbol("get_grid_x");
}

static void check_var_names(const char *count_function, const char *names_function) {
    int count = -1, i;
    char *names;
    char message[256];
    initialize_model();
    expect_success(((fn_int_out)symbol(count_function))(&count), count_function);
    if (count <= 0) test_fail("item count <= 0");
    names = calloc((size_t)count * BMI_MAX_NAME, 1);
    if (names == NULL) test_fail("out of memory");
    expect_success(((fn_string_out)symbol(names_function))(names), names_function);
    for (i = 0; i < count; i++) {
        const char *name = names + (size_t)i * BMI_MAX_NAME;
        if (memchr(name, '\0', BMI_MAX_NAME) == NULL || name[0] == '\0') {
            snprintf(message, sizeof message, "%s: name %d is empty or not NUL-terminated",
                     names_function, i);
            test_fail(message);
        }
    }
    free(names);
}

static void check_get_value_int(void) {
    int n = 0, i, *values;
    char *var = name_buffer("IVGTYP");
    initialize_model();
    n = var_size("IVGTYP");
    values = malloc((size_t)n * sizeof *values);
    if (values == NULL) test_fail("out of memory");
    for (i = 0; i < n; i++) values[i] = SENTINEL_INT;
    expect_success(((fn_name_int_out)symbol("get_value_int"))(var, values), "get_value_int");
    for (i = 0; i < n; i++)
        if (values[i] == SENTINEL_INT) test_fail("get_value_int left values unwritten");
    free(values);
    free(var);
}

/* a real output, on the channel network: after an update the Croton
 * channels carry water */
static void check_get_value_float(void) {
    int n, i, n_flowing = 0;
    float *values;
    char *var = name_buffer("streamflow");
    char message[256];
    initialize_model();
    expect_success(((fn_void)symbol("update"))(), "update");
    n = var_size("streamflow");
    values = malloc((size_t)n * sizeof *values);
    if (values == NULL) test_fail("out of memory");
    for (i = 0; i < n; i++) values[i] = SENTINEL_FLOAT;
    expect_success(((fn_name_float_out)symbol("get_value_float"))(var, values), "get_value_float");
    for (i = 0; i < n; i++) {
        if (values[i] == SENTINEL_FLOAT) test_fail("get_value_float left values unwritten");
        if (!isfinite(values[i])) {
            snprintf(message, sizeof message, "streamflow value %d is not finite", i);
            test_fail(message);
        }
        if (values[i] > 0) n_flowing++;
    }
    if (n_flowing == 0) test_fail("streamflow is 0 everywhere after an update");
    printf("  streamflow: %d values, %d of them > 0\n", n, n_flowing);
    free(values);
    free(var);
}

/* the standard C signature: 0-based indices and an explicit count */
static void check_get_value_at_indices_standard(void) {
    int n, i, *full, dest[2], inds[2];
    char *var = name_buffer("IVGTYP");
    char message[256];
    initialize_model();
    n = var_size("IVGTYP");
    full = malloc((size_t)n * sizeof *full);
    if (full == NULL) test_fail("out of memory");
    expect_success(((fn_name_int_out)symbol("get_value_int"))(var, full), "get_value_int");
    inds[0] = 0;
    inds[1] = n - 1;
    for (i = 0; i < 2; i++) dest[i] = SENTINEL_INT;
    expect_success(((fn_at_indices_standard)symbol("get_value_at_indices_int"))(var, dest, inds, 2),
                   "get_value_at_indices_int(name, dest, {0, n-1}, 2)");
    if (dest[0] != full[0] || dest[1] != full[n - 1]) {
        snprintf(message, sizeof message, "got {%d, %d} at indices {0, %d}, expected {%d, %d}",
                 dest[0], dest[1], n - 1, full[0], full[n - 1]);
        test_fail(message);
    }
    free(full);
    free(var);
}

static void check_var_location(void) {
    char location[BMI_MAX_NAME];
    char *var = name_buffer("IVGTYP");
    initialize_model();
    memset(location, 'X', sizeof location);
    expect_success(((fn_name_string_out)symbol("get_var_location"))(var, location), "get_var_location");
    if (memchr(location, '\0', sizeof location) == NULL)
        test_fail("get_var_location did not NUL-terminate the location");
    if (strcmp(location, "node") != 0 && strcmp(location, "edge") != 0 && strcmp(location, "face") != 0)
        test_fail("get_var_location returned something other than node, edge or face");
    free(var);
}

/* names given as short C strings are read up to their NUL and no further:
 * each name ends just before a page that cannot be read */
static void check_short_names(void) {
    int grid = -1, size = -1, n, i, *values;
    char type[BMI_MAX_NAME], units[BMI_MAX_NAME];
    char message[256];
    expect_success(((fn_string_in)symbol("initialize"))(guarded_string(CONFIG_FILE)), "initialize");
    expect_success(((fn_name_int_out)symbol("get_var_grid"))(guarded_string("IVGTYP"), &grid),
                   "get_var_grid");
    expect_success(((fn_grid_int_out)symbol("get_grid_size"))(&grid, &size), "get_grid_size");
    if (size <= 0) test_fail("get_grid_size returned a size <= 0");
    expect_success(((fn_name_string_out)symbol("get_var_type"))(guarded_string("IVGTYP"), type),
                   "get_var_type");
    if (strcmp(type, "integer") != 0) {
        snprintf(message, sizeof message, "get_var_type('IVGTYP') returned '%.64s'", type);
        test_fail(message);
    }
    expect_success(((fn_name_string_out)symbol("get_var_units"))(guarded_string("soldrain"), units),
                   "get_var_units");
    n = size;
    values = malloc((size_t)n * sizeof *values);
    if (values == NULL) test_fail("out of memory");
    for (i = 0; i < n; i++) values[i] = SENTINEL_INT;
    expect_success(((fn_name_int_out)symbol("get_value_int"))(guarded_string("IVGTYP"), values),
                   "get_value_int");
    for (i = 0; i < n; i++)
        if (values[i] == SENTINEL_INT) test_fail("get_value_int left values unwritten");
    expect_success(((fn_name_int_out)symbol("set_value_int"))(guarded_string("IVGTYP"), values),
                   "set_value_int");
    free(values);
}

/* config_file reaches initialize: a directory that does not exist fails, and
 * the run directory works. The check runs in the run directory's parent. */
static void check_config_file(void) {
    const char *run_dir = getenv("BMI_TEST_RUN_DIR");
    if (run_dir == NULL) test_fail("BMI_TEST_RUN_DIR is not set");
    if (((fn_string_in)symbol("initialize"))(guarded_string("no_such_directory")) == BMI_SUCCESS)
        test_fail("initialize('no_such_directory') returned BMI_SUCCESS");
    expect_success(((fn_string_in)symbol("initialize"))(guarded_string(run_dir)),
                   "initialize(the run directory)");
    expect_success(((fn_void)symbol("update"))(), "update");
}

static void check_finalize_returns(void) {
    initialize_model();
    expect_success(((fn_void)symbol("update"))(), "update");
    printf("  calling finalize\n");
    fflush(stdout);
    expect_success(((fn_void)symbol("finalize"))(), "finalize");
    printf("  finalize returned to the caller\n");
}

int main(int argc, char **argv) {
    if (argc < 3) {
        fprintf(stderr, "usage: %s <library> <check>\n", argv[0]);
        return 2;
    }
    check_name = argv[2];
    printf("BMI TEST START: %s\n", check_name);
    lib = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
    if (lib == NULL) test_fail(dlerror());

    if (strcmp(check_name, "component_name") == 0) check_component_name();
    else if (strcmp(check_name, "initialize_update") == 0) check_initialize_update();
    else if (strcmp(check_name, "time_step") == 0) check_time_step();
    else if (strcmp(check_name, "update_until") == 0) check_update_until();
    else if (strcmp(check_name, "get_grid_x_exported") == 0) check_get_grid_x_exported();
    else if (strcmp(check_name, "input_var_names") == 0)
        check_var_names("get_input_item_count", "get_input_var_names");
    else if (strcmp(check_name, "output_var_names") == 0)
        check_var_names("get_output_item_count", "get_output_var_names");
    else if (strcmp(check_name, "get_value_int") == 0) check_get_value_int();
    else if (strcmp(check_name, "get_value_float") == 0) check_get_value_float();
    else if (strcmp(check_name, "get_value_at_indices_standard") == 0) check_get_value_at_indices_standard();
    else if (strcmp(check_name, "var_location") == 0) check_var_location();
    else if (strcmp(check_name, "short_names") == 0) check_short_names();
    else if (strcmp(check_name, "finalize_returns") == 0) check_finalize_returns();
    else if (strcmp(check_name, "config_file") == 0) check_config_file();
    else test_fail("unknown check");

    printf("BMI TEST PASSED: %s\n", check_name);
    fflush(stdout);
    return 0;
}
