"""Locators for data files and the bundled ForClim project shipped in the package."""
from __future__ import annotations
import os
from importlib import resources

__all__ = ["data_file", "bundled_forclim_dir"]


def data_file(name: str) -> str:
    """Absolute path to a file shipped in ``forclimeth/data`` (e.g. csv templates,
    ``forclim_speciescol.csv``, species xml templates, ``hydpar_wessolek.csv``)."""
    p = resources.files("forclimeth").joinpath("data", name)
    path = str(p)
    if not os.path.exists(path):
        raise FileNotFoundError(f"Packaged data file not found: {name}")
    return path


def bundled_forclim_dir() -> str:
    """Absolute path to the bundled ForClim project (``publish/{win,macos,linux}``
    + ``Data/`` + example setup) shipped inside the package."""
    p = resources.files("forclimeth").joinpath("forclim")
    return str(p)
