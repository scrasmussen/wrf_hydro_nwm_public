#!/usr/bin/env python3
import bmi_wrf_hydro_nwm as wrf_hydro
from bmi_wrf_hydro_nwm import bmi
import ctypes as ct
import sys


def main():
    print('--- Running in Python---')

    name = wrf_hydro.get_component_name()
    print("Starting", name)

    # the run directory, or a file in it; without it, the current directory
    wrf_hydro.initialize(sys.argv[1] if len(sys.argv) > 1 else "")

    current_time = wrf_hydro.get_start_time()
    end_time = wrf_hydro.get_end_time()
    units = wrf_hydro.get_time_units()
    print("start time is", current_time, "end time is", end_time, units)

    steps = 0
    while (current_time < end_time):
        wrf_hydro.update()
        current_time = wrf_hydro.get_current_time()
        steps += 1
        if steps % 10 == 0:
            print("time =", current_time, units)

    wrf_hydro.finalize()
    print('--- Finished running Python test driver ---')

if __name__ == "__main__":
    main()
