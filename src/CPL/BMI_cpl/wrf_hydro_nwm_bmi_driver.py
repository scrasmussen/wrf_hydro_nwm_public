#!/usr/bin/env python3
"""Run WRF-Hydro through its BMI, from start to end: the Python counterpart
of wrf_hydro_bmi (wrf_hydro_nwm_bmi_driver.f90).

usage: wrf_hydro_bmi.py [<config file>]
  <config file>  the run directory, or a file in it (see initialize in
                 bmi_wrf_hydro_nwm.f90); without it, the current directory

It needs numpy, and finds the package bmi_wrf_hydro_nwm next to this file
(src/CPL/BMI_cpl). See the package for where it looks for the library.
"""
import sys

from bmi_wrf_hydro_nwm import BmiWrfHydro


def main(argv):
    model = BmiWrfHydro()
    print("--- Starting", model.get_component_name(), "in Python ---")

    model.initialize(argv[1] if len(argv) > 1 else "")
    current_time = model.get_start_time()
    end_time = model.get_end_time()
    units = model.get_time_units()
    print("start time is", current_time, "end time is", end_time, units)

    steps = 0
    while current_time < end_time:
        model.update()
        current_time = model.get_current_time()
        steps += 1
        if steps % 10 == 0:
            print("time =", current_time, units)

    model.finalize()
    print("--- Finished running Python test driver ---")


if __name__ == "__main__":
    main(sys.argv)
