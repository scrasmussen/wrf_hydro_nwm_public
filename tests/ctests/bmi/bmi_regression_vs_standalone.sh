#!/bin/bash

# Run the Croton NY case twice, with standalone wrf_hydro and with the BMI
# driver wrf_hydro_bmi, and check that both write the same output files with
# identical contents. Used by tests/ctests/bmi/CMakeLists.txt.
#
# usage: bmi_regression_vs_standalone.sh <bmi_rundir.sh> <case dir> <tables dir>
#            <work dir> <wrf_hydro> <wrf_hydro_bmi> [<run hours>] [-- <launcher>...]
#
# The BMI program runs with the arguments in the environment variable
# BMI_TEST_ARGS, if it is set, separated by blanks.
#
# <wrf_hydro_bmi> may be a Python driver (a file ending in .py), such as
# src/CPL/BMI_cpl/wrf_hydro_nwm_bmi_driver.py. It then runs with the Python
# that the environment variable BMI_TEST_PYTHON names, or python3, and the test
# is skipped (exit status 77) if that Python has no numpy.
#
# With a launcher, both programs run under it: bmi_mpiexec.sh with its
# options, to run them on several MPI processes. Its exit status 77, when
# mpiexec cannot start them here, skips the test.
#
# Files are compared byte for byte. If two files differ and nccmp is
# available, nccmp shows where; the test still fails.

set -u

usage="usage: $0 <bmi_rundir.sh> <case dir> <tables dir> <work dir> <wrf_hydro> <wrf_hydro_bmi> [<run hours>] [-- <launcher>...]"
if [ $# -lt 6 ]; then
    echo "${usage}" >&2
    exit 2
fi
rundir_script=$1
case_dir=$2
tables_dir=$3
work_dir=$4
standalone_exe=$5
bmi_exe=$6
shift 6
run_hours=""
if [ $# -gt 0 ] && [ "$1" != "--" ]; then
    run_hours=$1
    shift
fi
launcher=()
if [ $# -gt 0 ]; then
    [ "$1" = "--" ] && [ $# -ge 2 ] || { echo "${usage}" >&2; exit 2; }
    shift
    launcher=("$@")
fi

[ -x "${standalone_exe}" ] || { echo "FAIL: executable not found: ${standalone_exe}"; exit 1; }
bmi_command=("${bmi_exe}")
case "${bmi_exe}" in
    *.py)
        [ -f "${bmi_exe}" ] || { echo "FAIL: Python driver not found: ${bmi_exe}"; exit 1; }
        python=${BMI_TEST_PYTHON:-python3}
        if ! "${python}" -c "import numpy" > /dev/null 2>&1; then
            echo "BMI TEST SKIPPED: ${python} has no numpy"
            exit 77
        fi
        bmi_command=("${python}" "${bmi_exe}") ;;
    *)
        [ -x "${bmi_exe}" ] || { echo "FAIL: executable not found: ${bmi_exe}"; exit 1; } ;;
esac
if [ -n "${BMI_TEST_ARGS:-}" ]; then
    read -r -a bmi_args <<< "${BMI_TEST_ARGS}"
    bmi_command+=("${bmi_args[@]}")
fi

hours_option=()
[ -n "${run_hours}" ] && hours_option=(--run-hours "${run_hours}")

mkdir -p "${work_dir}"
status=0
for run in standalone bmi; do
    if [ "${run}" = "standalone" ]; then command=("${standalone_exe}"); else command=("${bmi_command[@]}"); fi
    bash "${rundir_script}" --case "${case_dir}" --tables "${tables_dir}" \
        --dir "${work_dir}/${run}" --all-output ${hours_option[@]+"${hours_option[@]}"} || exit 1
    echo "running ${launcher[*]+${launcher[*]} }${command[*]} in ${work_dir}/${run}"
    (cd "${work_dir}/${run}" && ${launcher[@]+"${launcher[@]}"} "${command[@]}" > "${run}.log" 2>&1)
    run_status=$?
    if [ ${run_status} -eq 77 ] && [ ${#launcher[@]} -gt 0 ]; then
        grep -h "BMI TEST SKIPPED" "${work_dir}/${run}/${run}.log"
        exit 77
    fi
    if [ ${run_status} -ne 0 ]; then
        echo "FAIL: ${command[*]} exited with status ${run_status}; see ${work_dir}/${run}/${run}.log"
        tail -20 "${work_dir}/${run}/${run}.log"
        status=1
    fi
done
[ ${status} -eq 0 ] || exit 1

cd "${work_dir}" || exit 1
list_outputs() {
    (cd "$1" && ls -1 -- *_DOMAIN1 *_GRID1 2>/dev/null | sort)
}
standalone_files=$(list_outputs standalone)
bmi_files=$(list_outputs bmi)
n_files=$(echo "${standalone_files}" | grep -c .)
if [ "${n_files}" -eq 0 ]; then
    echo "FAIL: the standalone run wrote no output files"
    exit 1
fi
if [ "${standalone_files}" != "${bmi_files}" ]; then
    echo "FAIL: the two runs wrote different sets of output files:"
    diff <(echo "${standalone_files}") <(echo "${bmi_files}") | sed 's/^/    /'
    exit 1
fi

n_differ=0
for file in ${standalone_files}; do
    if ! cmp -s "standalone/${file}" "bmi/${file}"; then
        n_differ=$((n_differ + 1))
        echo "FAIL: ${file} differs"
        if command -v nccmp > /dev/null 2>&1; then
            nccmp -d -m -S "standalone/${file}" "bmi/${file}" 2>&1 | head -20 | sed 's/^/    /'
        fi
    fi
done
if [ ${n_differ} -gt 0 ]; then
    echo "FAIL: ${n_differ} of ${n_files} output files differ between wrf_hydro and ${bmi_exe##*/}"
    exit 1
fi
echo "PASS: all ${n_files} output files are identical between wrf_hydro and ${bmi_exe##*/}"
