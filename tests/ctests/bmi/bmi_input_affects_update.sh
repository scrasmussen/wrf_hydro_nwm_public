#!/bin/bash

# Check that an input variable is an input: a value set with set_value before
# update changes what update computes. Used by tests/ctests/bmi/CMakeLists.txt.
#
# usage: bmi_input_affects_update.sh <bmi_rundir.sh> <case dir> <tables dir>
#            <work dir> <bmi_test_get_set> <variable> <type> [<run hours>]
#
# Runs `bmi_test_get_set affects_update` three times, each in its own run
# directory under <work dir>, and each writing every output variable after
# every update to bmi_outputs.bin:
#   unperturbed  the run as configured
#   repeat       the same again: must write the same bytes, or a difference
#                below would prove nothing
#   perturbed    with <variable> changed before the first update: must write
#                different bytes

set -u

if [ $# -lt 7 ]; then
    echo "usage: $0 <bmi_rundir.sh> <case dir> <tables dir> <work dir> <bmi_test_get_set> <variable> <type> [<run hours>]" >&2
    exit 2
fi
rundir_script=$1
case_dir=$2
tables_dir=$3
work_dir=$4
get_set_exe=$5
var=$6
vtype=$7
run_hours=${8:-}

[ -x "${get_set_exe}" ] || { echo "FAIL: executable not found: ${get_set_exe}"; exit 1; }

hours_option=()
[ -n "${run_hours}" ] && hours_option=(--run-hours "${run_hours}")

mkdir -p "${work_dir}"
outputs=bmi_outputs.bin
for run in unperturbed repeat perturbed; do
    if [ "${run}" = "perturbed" ]; then mode=perturbed; else mode=unperturbed; fi
    log=${work_dir}/${run}.log
    echo "${run} run in ${work_dir}/${run}"
    bash "${rundir_script}" --case "${case_dir}" --tables "${tables_dir}" \
        --dir "${work_dir}/${run}" ${hours_option[@]+"${hours_option[@]}"} \
        -- "${get_set_exe}" affects_update "${var}" "${vtype}" "${mode}" "${outputs}" \
        > "${log}" 2>&1
    status=$?
    # the test program's notes: what it changed, and what it wrote
    grep -E '^  ' "${log}" | sed 's/^/  /'
    if [ ${status} -ne 0 ] || ! grep -q "BMI TEST PASSED" "${log}"; then
        echo "FAIL: the ${run} run failed (exit status ${status}); see ${log}"
        tail -20 "${log}" | sed 's/^/    /'
        exit 1
    fi
    if [ ! -s "${work_dir}/${run}/${outputs}" ]; then
        echo "FAIL: the ${run} run wrote no outputs to ${work_dir}/${run}/${outputs}"
        exit 1
    fi
done

cd "${work_dir}" || exit 1
n_bytes=$(stat -c %s "unperturbed/${outputs}")
if ! cmp -s "unperturbed/${outputs}" "repeat/${outputs}"; then
    echo "FAIL: two runs without changes wrote different outputs, so this check cannot tell whether ${var} matters"
    exit 1
fi
if [ "$(stat -c %s "perturbed/${outputs}")" -ne "${n_bytes}" ]; then
    echo "FAIL: the perturbed run wrote $(stat -c %s "perturbed/${outputs}") bytes of outputs, the unperturbed run ${n_bytes}"
    exit 1
fi
if cmp -s "unperturbed/${outputs}" "perturbed/${outputs}"; then
    echo "FAIL: setting ${var} before update changed none of the outputs: is it read by update?"
    exit 1
fi
n_differ=$(cmp -l "unperturbed/${outputs}" "perturbed/${outputs}" | wc -l)
echo "PASS: setting ${var} changed the outputs (${n_differ} of ${n_bytes} bytes differ); two unperturbed runs agree"
