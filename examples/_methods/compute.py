#
# Functions for dealing with running SHETRAN
#

# General Imports
import datetime
import glob
import os
import shutil
import subprocess
import sys

# Local Imports
from . import settings
from . import util


class UnexpectedExitCodeError(subprocess.CalledProcessError):
    """
    Raised when SHETRAN ends with an exit code other than the one expected for
    the model (0 for most models, see `settings.expected_exit_codes`).
    """

    def __init__(self, returncode: int, cmd: list[str],
                 expected_exit_code: int, sim_duration: float):
        super().__init__(returncode, cmd)
        self.expected_exit_code = expected_exit_code
        self.sim_duration = sim_duration  # run time [s]

    def __str__(self) -> str:
        return (f"SHETRAN exited with code {self.returncode}, expected "
                f"{self.expected_exit_code}")


def _run_and_log(cmd: list[str], cwd: str, fn_log: str) -> int:
    """
    Runs `cmd`, echoing its combined stdout/stderr to the console while also
    writing it to `fn_log`. Some diagnostics (e.g. the snowmelt slug limit)
    only go to standard output, so the log keeps them next to the outputs.
    Returns the exit code.
    """

    # the run's output goes to the binary buffer; keep it after earlier prints
    sys.stdout.flush()
    with open(fn_log, "wb") as f_log:
        proc = subprocess.Popen(cmd,
                                cwd=cwd,
                                stdout=subprocess.PIPE,
                                stderr=subprocess.STDOUT)
        assert proc.stdout is not None
        fd = proc.stdout.fileno()
        while True:
            chunk = os.read(fd, 4096)
            if not chunk:
                break
            f_log.write(chunk)
            sys.stdout.buffer.write(chunk)
            sys.stdout.buffer.flush()
        proc.stdout.close()
        return proc.wait()


def run_model(fn_shetran: str,
              dir_input: str,
              dir_simulation: str,
              dir_diff: str | None = None,
              expected_exit_code: int = 0) -> dict:
    """
    Copies the model inputs into the simulation directory and runs SHETRAN
    there. Returns the runtime and exit code. Raises `UnexpectedExitCodeError`
    if the exit code differs from `expected_exit_code`.
    """

    fn_shetran_abs = os.path.abspath(os.path.expanduser(fn_shetran))
    if not os.path.isfile(fn_shetran_abs):
        raise FileNotFoundError(
            f"SHETRAN executable not found: {fn_shetran_abs}")

    # delta & compute directories
    util.remove_non_empty_dir(dir_simulation, flag_makeIt=True)
    if dir_diff is not None:
        util.remove_non_empty_dir(dir_diff)

    # copy all the inputs from dir_inputs to the compute directory
    for f in os.listdir(dir_input):
        shutil.copy2(os.path.join(dir_input, f),
                     os.path.join(dir_simulation, f))

    # run shetran in the compute directory
    # find the rundata file (must match rundata_*.txt per the source code requirement)
    rundata_files = glob.glob(os.path.join(dir_simulation, "rundata_*.txt"))
    if not rundata_files:
        print(f"  No rundata_*.txt file found in {dir_simulation}, skipping.")
        return {}

    # run the model
    rundata_file = os.path.abspath(rundata_files[0])
    cmd = [fn_shetran_abs, "-f", rundata_file]
    fn_log = os.path.join(os.path.abspath(dir_simulation),
                          settings.fn_shetran_log)
    t_start = datetime.datetime.now()
    exit_code = _run_and_log(cmd, os.path.abspath(dir_simulation), fn_log)
    t_end = datetime.datetime.now()
    sim_duration = (t_end - t_start).total_seconds()

    if exit_code != expected_exit_code:
        raise UnexpectedExitCodeError(exit_code, cmd, expected_exit_code,
                                      sim_duration)

    if exit_code != 0:
        print(f"  SHETRAN exited with code {exit_code}, as expected for "
              f"this model.")

    return {
        "sim_duration": sim_duration,
        "exit_code": exit_code,
    }
