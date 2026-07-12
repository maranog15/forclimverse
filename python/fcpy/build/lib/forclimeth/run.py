"""Run the ForClim binary. Python port of run_forclim.R / run_forclim_parallel.R."""
from __future__ import annotations
import os
import platform
import stat
import subprocess
import time
from concurrent.futures import ProcessPoolExecutor
from typing import Sequence

__all__ = ["run_forclim", "run_forclim_parallel"]


def _find_binary(root_folder: str, fc_exe: str, os_key: str) -> str:
    """Locate ForClim's binary under root_folder for the current OS (recursive)."""
    want = f"{fc_exe}.exe" if os_key == "windows" else fc_exe
    subdir = {"windows": "win", "linux": "linux", "darwin": "macos"}[os_key]
    hits = []
    for dirpath, _dirs, files in os.walk(root_folder):
        for f in files:
            if f == want:
                rel = os.path.relpath(os.path.join(dirpath, f), root_folder).replace("\\", "/")
                if os_key == "windows" or subdir in rel:
                    hits.append(rel)
    if not hits:
        raise FileNotFoundError(
            f"Could not find ForClim binary '{want}' for {os_key} under {root_folder}.")
    return hits[0]


def run_forclim(rootFolder: str, fcSetup: str, fcExe: str = "ForClim",
                fcConsoleOut: bool = False, ignoreErr: bool = True,
                takeRunTime: bool = False) -> int:
    """Execute a ForClim simulation.

    Auto-detects the OS and the matching bundled binary under ``rootFolder``, then
    runs it from its own folder with the setup path relative to the root (exactly
    like the R ``run_forclim``). Returns the process exit code.
    """
    if not rootFolder or not fcSetup:
        raise ValueError("'rootFolder' and 'fcSetup' are required.")

    start = time.time()
    os_key = platform.system().lower()          # 'windows' | 'linux' | 'darwin'
    if os_key not in ("windows", "linux", "darwin"):
        raise OSError("ForClim runs on Windows, Linux, or Darwin.")

    binary_rel = _find_binary(rootFolder, fcExe, os_key)
    exe_dir = os.path.dirname(binary_rel)                 # e.g. publish/win
    name_exe = os.path.basename(binary_rel)
    levels = len([p for p in exe_dir.split("/") if p])    # how many '../' back to root
    back = "../" * levels
    work_dir = os.path.join(rootFolder, exe_dir)
    exe_path = os.path.join(work_dir, name_exe)

    # ensure the binary is executable on unix (chmod u+x)
    if os_key != "windows":
        try:
            st = os.stat(exe_path)
            os.chmod(exe_path, st.st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        except OSError:
            pass
        cmd = [os.path.abspath(exe_path), f"{back}{fcSetup}"]
    else:
        cmd = [os.path.abspath(exe_path), f"{back}{fcSetup}"]

    stdout = None if fcConsoleOut else subprocess.DEVNULL
    stderr = subprocess.DEVNULL if ignoreErr else None
    proc = subprocess.run(cmd, cwd=work_dir, stdout=stdout, stderr=stderr, shell=False)

    if takeRunTime:
        print(f"Simulation time of {round(time.time() - start, 4)} seconds")
    return proc.returncode


def _run_one(job):
    return run_forclim(**job)


def run_forclim_parallel(rootFolder, fcSetup, fcExe: str = "ForClim",
                         ncores: int | None = None, fcConsoleOut: bool = False,
                         ignoreErr: bool = True, takeRunTime: bool = False):
    """Run several ForClim simulations concurrently across ``ncores`` workers.

    ``rootFolder`` and ``fcSetup`` may be scalars or lists; the shorter is recycled
    (many setups sharing one root, or one setup across many roots). A single job
    runs directly without process-pool overhead.
    """
    roots = [rootFolder] if isinstance(rootFolder, str) else list(rootFolder)
    setups = [fcSetup] if isinstance(fcSetup, str) else list(fcSetup)
    n = max(len(roots), len(setups))
    roots = [roots[i % len(roots)] for i in range(n)]
    setups = [setups[i % len(setups)] for i in range(n)]

    if ncores is None:
        ncores = max(1, (os.cpu_count() or 2) - 1)
    ncores = max(1, min(int(ncores), n))

    jobs = [dict(rootFolder=r, fcSetup=s, fcExe=fcExe, fcConsoleOut=fcConsoleOut,
                 ignoreErr=ignoreErr, takeRunTime=takeRunTime)
            for r, s in zip(roots, setups)]

    if ncores <= 1 or n == 1:
        return [_run_one(j) for j in jobs]
    with ProcessPoolExecutor(max_workers=ncores) as ex:
        return list(ex.map(_run_one, jobs))
