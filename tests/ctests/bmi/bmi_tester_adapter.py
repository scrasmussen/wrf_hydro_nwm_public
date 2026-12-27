"""BmiWrfHydro as bmi-tester can test it, for the ctest bmi.python.bmi_tester.

bmi-tester initializes and finalizes its model many times in one process,
each time in a new temporary directory with a copy of the config file. A
process can initialize WRF-Hydro only once, and the model needs its whole run
directory. So BmiWrfHydroOnce initializes the model at its first initialize,
from the run directory that WRF_HYDRO_BMI_RUN_DIR names, whatever config file
it is given; its other initialize calls do nothing. It finalizes the model
when the process exits; its finalize calls do nothing.

Every BmiWrfHydroOnce of the process drives the same model, so the tests see
the model where the earlier tests left it.
"""
import atexit
import os

from bmi_wrf_hydro_nwm import BmiWrfHydro


class BmiWrfHydroOnce(BmiWrfHydro):
    _started = False

    def initialize(self, config_file=""):
        if not BmiWrfHydroOnce._started:
            BmiWrfHydro.initialize(self, os.environ["WRF_HYDRO_BMI_RUN_DIR"])
            BmiWrfHydroOnce._started = True
            atexit.register(_finalize_at_exit, self)

    def finalize(self):
        pass


def _finalize_at_exit(model):
    try:
        BmiWrfHydro.finalize(model)
    except RuntimeError as error:
        print(f"BMI TEST FAILED: finalize, at exit: {error}", flush=True)
        os._exit(1)
