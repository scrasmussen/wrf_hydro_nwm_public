#!/bin/bash

# Create a fresh run directory for one BMI ctest from the Croton NY case, then
# optionally run a command in it. Used by tests/ctests/bmi/CMakeLists.txt.
#
# usage: bmi_rundir.sh --case <dir> --tables <dir> --dir <run dir>
#                      [--run-hours <hours>] [--noah-timestep <seconds>]
#                      [--set-hydro <name> <value>]... [--all-output]
#                      [--from-parent] [-- <command> [<argument>...]]
#
#   --case           case directory with hydro.namelist, namelist.hrldas,
#                    DOMAIN and RESTART, e.g. <build>/Run/example_case/Gridded.
#                    FORCING is taken from the directory above it.
#   --tables         directory with the *.TBL parameter tables (<build>/Run)
#   --dir            run directory to create. If it exists it is replaced,
#                    but only if this script created it.
#   --run-hours      run length in hours (sets KHOUR, removes KDAY)
#   --noah-timestep  land model time step in seconds (sets NOAH_TIMESTEP)
#   --set-hydro      set an option of hydro.namelist that the case sets:
#                    <name> = <value>, the value as Fortran reads it (a file
#                    name in quotes, for example)
#   --all-output     turn on all hydro outputs, as setup_cmake_testcase.sh does
#   --from-parent    run the command in the parent of the run directory, to
#                    test a config_file that names the run directory
#
# With a command, the command runs inside the run directory (or its parent)
# and the script exits with its exit status. The command sees the run
# directory, relative to where it runs, in the environment variable
# BMI_TEST_RUN_DIR: "." or the run directory's name. The command is not
# exec'd, so if it is killed by a signal ctest sees an ordinary exit status
# (128 + the signal number); that lets a crash count as an expected failure
# for a test marked WILL_FAIL.

set -u

case_dir=""
tables_dir=""
run_dir=""
run_hours=""
noah_timestep=""
hydro_settings=()
all_output=0
from_parent=0
while [ $# -gt 0 ]; do
    case "$1" in
        --case) case_dir=$2; shift 2 ;;
        --tables) tables_dir=$2; shift 2 ;;
        --dir) run_dir=$2; shift 2 ;;
        --run-hours) run_hours=$2; shift 2 ;;
        --noah-timestep) noah_timestep=$2; shift 2 ;;
        --set-hydro) hydro_settings+=("$2" "$3"); shift 3 ;;
        --all-output) all_output=1; shift ;;
        --from-parent) from_parent=1; shift ;;
        --) shift; break ;;
        *) echo "bmi_rundir.sh: unknown option '$1'" >&2; exit 2 ;;
    esac
done

fail() {
    echo "bmi_rundir.sh: $*" >&2
    exit 2
}

[ -n "${case_dir}" ] && [ -n "${tables_dir}" ] && [ -n "${run_dir}" ] \
    || fail "--case, --tables and --dir are required"
[ -f "${case_dir}/namelist.hrldas" ] \
    || fail "no namelist.hrldas in ${case_dir}; is the Croton case set up (bmi.setup.croton)?"
case_dir=$(cd "${case_dir}" && pwd)
tables_dir=$(cd "${tables_dir}" && pwd)

marker=.bmi_ctest_rundir
if [ -e "${run_dir}" ]; then
    [ -f "${run_dir}/${marker}" ] \
        || fail "refusing to replace ${run_dir}: it was not created by bmi_rundir.sh"
    rm -rf "${run_dir}"
fi
mkdir -p "${run_dir}" || fail "cannot create ${run_dir}"
touch "${run_dir}/${marker}"

cp "${case_dir}/hydro.namelist" "${case_dir}/namelist.hrldas" "${run_dir}/"
ln -s "${case_dir}/DOMAIN" "${run_dir}/DOMAIN"
ln -s "${case_dir}/RESTART" "${run_dir}/RESTART"
ln -s "$(dirname "${case_dir}")/FORCING" "${run_dir}/FORCING"
for table in "${tables_dir}"/*.TBL; do
    [ -f "${table}" ] || fail "no *.TBL files in ${tables_dir}; has wrf_hydro been built?"
    ln -s "${table}" "${run_dir}/"
done

hrldas="${run_dir}/namelist.hrldas"
hydro="${run_dir}/hydro.namelist"
if [ -n "${run_hours}" ]; then
    # comment out KDAY and KHOUR, then set KHOUR at the top of the group
    sed -i -E 's/^([[:space:]]*)(KDAY|KHOUR)([[:space:]]*=)/\1! \2\3/I' "${hrldas}"
    sed -i -E "s/^([[:space:]]*&NOAHLSM_OFFLINE.*)$/\1\nKHOUR = ${run_hours}/I" "${hrldas}"
    grep -q -i -E "^KHOUR = ${run_hours}$" "${hrldas}" \
        || fail "could not set KHOUR in ${hrldas}"
fi
if [ -n "${noah_timestep}" ]; then
    sed -i -E "s/^([[:space:]]*NOAH_TIMESTEP[[:space:]]*=).*$/\1 ${noah_timestep}/I" "${hrldas}"
    grep -q -i -E "^[[:space:]]*NOAH_TIMESTEP[[:space:]]*= ${noah_timestep}$" "${hrldas}" \
        || fail "could not set NOAH_TIMESTEP in ${hrldas}"
fi
for ((k = 0; k < ${#hydro_settings[@]}; k += 2)); do
    name=${hydro_settings[k]}
    value=${hydro_settings[k + 1]}
    grep -q -i -E "^[[:space:]]*${name}[[:space:]]*=" "${hydro}" \
        || fail "${hydro} does not set ${name}"
    # the value goes in literally: escape what sed would interpret
    escaped=$(printf '%s' "${value}" | sed -e 's/[\\&|]/\\&/g')
    sed -i -E "s|^[[:space:]]*${name}[[:space:]]*=.*$|${name} = ${escaped}|I" "${hydro}"
    grep -q -i -F -x "${name} = ${value}" "${hydro}" \
        || fail "could not set ${name} = ${value} in ${hydro}"
done
if [ "${all_output}" -eq 1 ]; then
    sed -i 's/^\( *CHRTOUT_DOMAIN *= *\).*$/\11/' "${hydro}"
    sed -i 's/^\( *CHANOBS_DOMAIN *= *\).*$/\11/' "${hydro}"
    sed -i 's/^\( *CHRTOUT_GRID *= *\).*$/\11/' "${hydro}"
    sed -i 's/^\( *LSMOUT_DOMAIN *= *\).*$/\11/' "${hydro}"
    sed -i 's/^\( *RTOUT_DOMAIN *= *\).*$/\11/' "${hydro}"
fi

if [ $# -gt 0 ]; then
    cd "${run_dir}" || fail "cannot enter ${run_dir}"
    export BMI_TEST_RUN_DIR=.
    if [ "${from_parent}" -eq 1 ]; then
        BMI_TEST_RUN_DIR=$(basename "$(pwd)")
        cd .. || fail "cannot enter the parent of ${run_dir}"
    fi
    echo "bmi_rundir.sh: running in $(pwd): $*"
    "$@"
    status=$?
    [ ${status} -ne 0 ] && echo "bmi_rundir.sh: exit status ${status}"
    exit ${status}
fi
