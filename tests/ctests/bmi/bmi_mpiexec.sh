#!/bin/bash

# Run a command on several MPI processes for a BMI ctest, or skip the test
# when mpiexec cannot start them here. Used by tests/ctests/bmi/CMakeLists.txt.
#
# usage: bmi_mpiexec.sh --mpiexec <mpiexec> --numproc-flag <flag> --procs <n>
#                       [--preflag <flag>]... --probe <bmi_test_parallel>
#                       <command> [<argument>...]
#
#   --mpiexec       MPIEXEC_EXECUTABLE of CMake's FindMPI
#   --numproc-flag  MPIEXEC_NUMPROC_FLAG, such as -n
#   --procs         number of processes
#   --preflag       one of MPIEXEC_PREFLAGS, placed before the command
#   --probe         the test program bmi_test_parallel
#
# First runs `<mpiexec> <flag> <n> <preflags> <bmi_test_parallel> probe <n>`,
# a program that only starts MPI and counts its processes. If that fails,
# mpiexec cannot start n processes here: outside a batch job, on a login node
# that does not allow it, or with fewer than n processors, for example. The
# script then prints "BMI TEST SKIPPED" and why, and exits 77, which
# CMakeLists.txt registers as the tests' SKIP_RETURN_CODE. Set
# BMI_TEST_MPI_REQUIRED=1 to make that a failure (exit status 1), in CI for
# example. MPIEXEC_PREFLAGS can make mpiexec start more processes than there
# are processors: --oversubscribe for Open MPI, for example.
#
# Then runs `<mpiexec> <flag> <n> <preflags> <command> [<argument>...]` and
# exits with its exit status. If that is not 0 the script also prints
# "BMI TEST FAILED", for the tests' FAIL_REGULAR_EXPRESSION.

set -u

mpiexec=""
numproc_flag=""
procs=""
preflags=()
probe=""
while [ $# -gt 0 ]; do
    case "$1" in
        --mpiexec) mpiexec=$2; shift 2 ;;
        --numproc-flag) numproc_flag=$2; shift 2 ;;
        --procs) procs=$2; shift 2 ;;
        --preflag) preflags+=("$2"); shift 2 ;;
        --probe) probe=$2; shift 2 ;;
        --*) echo "bmi_mpiexec.sh: unknown option '$1'" >&2; exit 2 ;;
        *) break ;;
    esac
done
if [ -z "${mpiexec}" ] || [ -z "${numproc_flag}" ] || [ -z "${procs}" ] \
       || [ -z "${probe}" ] || [ $# -eq 0 ]; then
    echo "bmi_mpiexec.sh: --mpiexec, --numproc-flag, --procs, --probe and a command are required" >&2
    exit 2
fi

launch=("${mpiexec}" "${numproc_flag}" "${procs}" ${preflags[@]+"${preflags[@]}"})

# a hung mpiexec must not hang the test
time_limit=()
command -v timeout > /dev/null 2>&1 && time_limit=(timeout 120)

probe_log=$(mktemp) || exit 2
${time_limit[@]+"${time_limit[@]}"} "${launch[@]}" "${probe}" probe "${procs}" > "${probe_log}" 2>&1
probe_status=$?
if [ ${probe_status} -ne 0 ] || ! grep -q -a "BMI TEST PASSED" "${probe_log}"; then
    tail -15 "${probe_log}" | sed -e 's/^/    /' -e 's/BMI TEST/BMI test/'
    rm -f "${probe_log}"
    reason="'${launch[*]}' cannot start ${procs} MPI processes here (exit status ${probe_status} for '${probe} probe ${procs}')"
    if [ "${BMI_TEST_MPI_REQUIRED:-0}" = "1" ]; then
        echo "BMI TEST FAILED: ${reason}, and BMI_TEST_MPI_REQUIRED is 1"
        exit 1
    fi
    echo "BMI TEST SKIPPED: ${reason}"
    exit 77
fi
rm -f "${probe_log}"

echo "bmi_mpiexec.sh: ${launch[*]} $*"
"${launch[@]}" "$@"
status=$?
if [ ${status} -ne 0 ]; then
    echo "BMI TEST FAILED: exit status ${status} from ${launch[*]} $*"
fi
exit ${status}
