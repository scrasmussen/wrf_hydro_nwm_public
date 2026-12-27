#!/bin/bash

# Check that on several MPI processes the BMI's grids are parts of its grids
# on one: run `bmi_test_parallel dump` on one process and on several, and
# compare the land and soil cells, routing cells, channel nodes and edges,
# lakes and groundwater buckets they list, with the values of the variables
# there. Used by tests/ctests/bmi/CMakeLists.txt.
#
# usage: bmi_mpi_partition.sh <bmi_rundir.sh> <case dir> <tables dir> <work dir>
#            <bmi_test_parallel> <channel nodes> <channel edges> -- <launcher>...
#
#   <channel nodes>  once: each channel node is on one process (reach routing)
#                    halo: a node can be on two processes, with the same value
#                    on both (gridded routing, where each process also has the
#                    channel cells in its halo: see README.md)
#   <channel edges>  all: each edge is on a process (gridded routing)
#                    within: a process has the edges between its own nodes,
#                    and no process has the others (reach routing)
#   <launcher>       the command that starts several processes, bmi_mpiexec.sh
#                    with its options; its exit status 77 skips the test
#
# Each land cell and soil cell must be on exactly one process. A routing
# cell or a bucket can be on several, with the same values: each process
# also has the routing cells of its halo, and the buckets whose basins reach
# its land cells. Every process has every lake. Values must be the same as on
# one process, to the 9 significant digits that the dump writes.

set -u

usage() {
    echo "usage: $0 <bmi_rundir.sh> <case dir> <tables dir> <work dir> <bmi_test_parallel> <channel nodes> <channel edges> -- <launcher>..." >&2
    exit 2
}
[ $# -ge 9 ] && [ "$8" = "--" ] || usage
rundir_script=$1
case_dir=$2
tables_dir=$3
work_dir=$4
test_exe=$5
node_mode=$6
edge_mode=$7
shift 8
launcher=("$@")
case "${node_mode}" in once|halo) ;; *) usage ;; esac
case "${edge_mode}" in all|within) ;; *) usage ;; esac

steps=3
mkdir -p "${work_dir}"
for run in parallel serial; do
    if [ "${run}" = "serial" ]; then
        command=("${test_exe}" dump "${steps}")
    else
        command=("${launcher[@]}" "${test_exe}" dump "${steps}")
    fi
    log=${work_dir}/${run}.log
    echo "${run} run in ${work_dir}/${run}: ${command[*]}"
    bash "${rundir_script}" --case "${case_dir}" --tables "${tables_dir}" \
        --dir "${work_dir}/${run}" --run-hours 6 -- "${command[@]}" > "${log}" 2>&1
    status=$?
    if [ ${status} -eq 77 ]; then
        grep -h "BMI TEST SKIPPED" "${log}"
        exit 77
    fi
    if [ ${status} -ne 0 ] || ! grep -q "BMI TEST PASSED" "${log}"; then
        echo "FAIL: the ${run} run failed (exit status ${status}); see ${log}"
        tail -20 "${log}" | sed 's/^/    /'
        exit 1
    fi
done

cd "${work_dir}" || exit 1
serial=serial/dump.0.txt
parallel=(parallel/dump.*.txt)
n_procs=${#parallel[@]}
[ -f "${serial}" ] || { echo "FAIL: the serial run wrote no ${serial}"; exit 1; }
[ "${n_procs}" -ge 2 ] && [ -f "${parallel[0]}" ] \
    || { echo "FAIL: the parallel run wrote ${n_procs} dump files, not one per process"; exit 1; }

# the lines of one kind in some dumps, sorted bytewise
lines() {
    local kind=$1
    shift
    grep -h "^${kind} " "$@" | LC_ALL=C sort
}
count() {
    grep -c "^$1 " "$2"
}

summary() {
    echo "$(count land "$1") land cells, $(count soil "$1") soil cells, $(count routing "$1") routing cells," \
         "$(count node "$1") channel nodes, $(count edge "$1") edges, $(count lake "$1") lakes," \
         "$(count bucket "$1") buckets"
}
echo "one process: $(summary "${serial}")"
for dump in "${parallel[@]}"; do
    echo "${dump}: $(summary "${dump}")"
done

failures=0
fail() {
    echo "FAIL: $*"
    failures=$((failures + 1))
}
show_diff() {
    diff "$1" "$2" | head -20 | sed 's/^/    /'
}

# --- the land grid: split without overlap ---
for dump in "${parallel[@]}"; do
    [ "$(count land "${dump}")" -gt 0 ] || fail "${dump} has no land cells"
done
lines land "${serial}" > serial.land
lines land "${parallel[@]}" > parallel.land
if cmp -s serial.land parallel.land; then
    echo "land grid: the processes have its $(wc -l < serial.land) cells, each once, with the same values"
else
    fail "the land cells of the processes (>) are not those of one process (<), each once:"
    show_diff serial.land parallel.land
fi

# --- the soil grid, the routing grid, lakes and buckets ---
# check_part <kind> <mode> <what>
#   once    the processes have the lines of one process, each once
#   shared  the processes have the lines of one process; a line can be on
#           several, but with the same values
#   every   each process has all the lines of one process
check_part() {
    local kind=$1 mode=$2 what=$3 dump
    lines "${kind}" "${serial}" > "serial.${kind}"
    if [ ! -s "serial.${kind}" ]; then
        if [ -n "$(lines "${kind}" "${parallel[@]}")" ]; then
            fail "the processes have ${what}, one process has none"
        else
            echo "${what}: none in this run"
        fi
        return
    fi
    case "${mode}" in
        once)
            lines "${kind}" "${parallel[@]}" > "parallel.${kind}"
            if cmp -s "serial.${kind}" "parallel.${kind}"; then
                echo "${what}: the processes have the $(wc -l < "serial.${kind}"), each once, with the same values"
            else
                fail "the ${what} of the processes (>) are not those of one process (<), each once:"
                show_diff "serial.${kind}" "parallel.${kind}"
            fi ;;
        shared)
            lines "${kind}" "${parallel[@]}" | LC_ALL=C sort -u > "parallel.${kind}"
            if cmp -s "serial.${kind}" "parallel.${kind}"; then
                echo "${what}: the processes have the $(wc -l < "serial.${kind}"), with the same values;" \
                     "$(( $(lines "${kind}" "${parallel[@]}" | wc -l) - $(wc -l < "serial.${kind}") ))" \
                     "more on a second process"
            else
                fail "the ${what} of the processes (>) are not those of one process (<), or differ between processes:"
                show_diff "serial.${kind}" "parallel.${kind}"
            fi ;;
        every)
            for dump in "${parallel[@]}"; do
                lines "${kind}" "${dump}" > "parallel.${kind}"
                if ! cmp -s "serial.${kind}" "parallel.${kind}"; then
                    fail "the ${what} of ${dump} (>) are not all those of one process (<):"
                    show_diff "serial.${kind}" "parallel.${kind}"
                    return
                fi
            done
            echo "${what}: each process has the $(wc -l < "serial.${kind}"), with the same values" ;;
    esac
}
check_part soil once "soil cells"
check_part routing shared "routing cells"
check_part lake every "lakes"
check_part bucket shared "buckets"

# --- channel nodes ---
lines node "${serial}" > serial.node
lines node "${parallel[@]}" > parallel.node
LC_ALL=C sort -u parallel.node > parallel.node.unique
n_twice=$(( $(wc -l < parallel.node) - $(wc -l < parallel.node.unique) ))
# a node at the same place twice, with different values
conflicts=$(awk '{ print $2, $3 }' parallel.node.unique | LC_ALL=C sort | uniq -d)
if [ -n "${conflicts}" ]; then
    fail "nodes on two processes with different streamflow, at (longitude latitude):"
    echo "${conflicts}" | head -10 | sed 's/^/    /'
elif [ "${node_mode}" = "once" ]; then
    if cmp -s serial.node parallel.node; then
        echo "channel nodes: the processes have the $(wc -l < serial.node) nodes, each once, with the same values"
    else
        fail "the channel nodes of the processes (>) are not those of one process (<), each once:"
        show_diff serial.node parallel.node
    fi
else
    if cmp -s serial.node parallel.node.unique; then
        echo "channel nodes: the processes have the $(wc -l < serial.node) nodes, with the same values;" \
             "${n_twice} of them are on two processes"
    else
        fail "the channel nodes of the processes (>) are not those of one process (<):"
        show_diff serial.node parallel.node.unique
    fi
fi

# --- channel edges ---
lines edge "${serial}" | LC_ALL=C sort -u > serial.edge
lines edge "${parallel[@]}" | LC_ALL=C sort -u > parallel.edge
extra=$(LC_ALL=C comm -13 serial.edge parallel.edge)
LC_ALL=C comm -23 serial.edge parallel.edge > missing.edge
n_missing=$(wc -l < missing.edge)
if [ -n "${extra}" ]; then
    fail "edges that one process does not have:"
    echo "${extra}" | head -10 | sed 's/^/    /'
elif [ "${edge_mode}" = "all" ]; then
    if [ "${n_missing}" -eq 0 ]; then
        echo "channel edges: the processes have the $(wc -l < serial.edge) edges"
    else
        fail "edges on no process, ${n_missing} of the $(wc -l < serial.edge):"
        head -10 missing.edge | sed 's/^/    /'
    fi
else
    # a missing edge must join nodes of two processes
    within=$(awk '
        FILENAME != "missing.edge" && /^node / { process[$2 " " $3] = FILENAME; next }
        FILENAME == "missing.edge" && process[$2 " " $3] == process[$4 " " $5] { print }
        ' "${parallel[@]}" missing.edge)
    if [ -n "${within}" ]; then
        fail "edges between nodes of one process that the process does not have:"
        echo "${within}" | head -10 | sed 's/^/    /'
    else
        echo "channel edges: the processes have the $(wc -l < parallel.edge) edges within a process;" \
             "the other ${n_missing} of the $(wc -l < serial.edge) join nodes of two processes"
    fi
fi

if [ ${failures} -gt 0 ]; then
    echo "FAIL: ${failures} of the checks failed; the dumps are in ${work_dir}"
    exit 1
fi
echo "PASS: the grids of ${n_procs} processes are parts of the grids of one"
