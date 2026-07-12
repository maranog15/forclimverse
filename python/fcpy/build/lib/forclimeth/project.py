"""Deploy the bundled ForClim project to a working directory."""
from __future__ import annotations
import os
import platform
import shutil
import stat
import subprocess

from ._assets import bundled_forclim_dir

__all__ = ["setup_forclim_project", "download_forclim"]


def _make_runnable(root: str) -> None:
    """chmod +x the binary on unix; on macOS clear quarantine + ad-hoc sign the
    native libs so the (2019) SQLite.Interop.dll loads."""
    os_key = platform.system().lower()
    if os_key == "windows":
        return
    sub = "macos" if os_key == "darwin" else "linux"
    pdir = os.path.join(root, "publish", sub)
    exe = os.path.join(pdir, "ForClim")
    if os.path.exists(exe):
        os.chmod(exe, os.stat(exe).st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    if os_key == "darwin" and os.path.isdir(pdir):
        subprocess.run(["xattr", "-dr", "com.apple.quarantine", pdir], check=False)
        targets = [exe] + [os.path.join(pdir, f) for f in os.listdir(pdir)
                           if f.endswith(".dylib") or f == "SQLite.Interop.dll"
                           or f == "libSQLite.Interop.dylib"]
        for t in targets:
            if os.path.exists(t):
                subprocess.run(["codesign", "--force", "--sign", "-", t], check=False,
                               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)


def setup_forclim_project(dest: str, overwrite: bool = False) -> str:
    """Copy the bundled ForClim project (publish/ binaries + Data/ + example setup)
    to ``dest`` and make it runnable. Returns the path to the copied ForClim folder.

    Keep ``dest`` short and space-free on Windows (ForClim writes a deep Results/
    tree that can exceed the 260-char path limit).
    """
    target = os.path.join(dest, "ForClim")
    if os.path.exists(target):
        if not overwrite:
            _make_runnable(target)
            return target
        shutil.rmtree(target)
    os.makedirs(dest, exist_ok=True)
    shutil.copytree(bundled_forclim_dir(), target)
    _make_runnable(target)
    return target


def download_forclim(outPath: str) -> str:
    """Deploy a runnable ForClim project to ``outPath``.

    The Python package bundles the win/macOS/linux binaries, so this copies the
    bundled project (offline) rather than downloading it. Equivalent in intent to
    the R ``download_forclim``. Returns the ForClim folder path.
    """
    return setup_forclim_project(outPath)
