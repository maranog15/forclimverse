"""Small helper functions mirroring forclimeth's tinyHelperFunctions.R."""
from __future__ import annotations
import os
import subprocess
import sys
from typing import Iterable, Sequence

import numpy as np
import pandas as pd

__all__ = ["create_outpath", "packages_needed", "round_df", "remove_nan", "read_aggregated"]


def create_outpath(file_path: str) -> None:
    """Create ``file_path`` (and any missing parents) if it does not exist."""
    if not os.path.isdir(file_path):
        os.makedirs(file_path, exist_ok=True)
    else:
        print("Dir already exists!")


def packages_needed(x: Sequence[str]) -> None:
    """Ensure the given pip packages are importable; pip-install the missing ones.

    Python analogue of the R ``packages_needed`` (which install.packages + library).
    """
    import importlib
    for pkg in x:
        mod = {"tidyverse": "pandas"}.get(pkg, pkg)  # map common R metapkgs
        try:
            importlib.import_module(mod)
        except ImportError:
            subprocess.check_call([sys.executable, "-m", "pip", "install", pkg])
            importlib.import_module(mod)


def round_df(df: pd.DataFrame, digits: int) -> pd.DataFrame:
    """Round every numeric column of a DataFrame to ``digits`` decimals."""
    df = df.copy()
    num = df.select_dtypes(include=[np.number]).columns
    df[num] = df[num].round(digits)
    return df


def remove_nan(df: pd.DataFrame) -> pd.DataFrame:
    """Drop rows that contain any NaN (row-wise), like the R ``remove_nan``."""
    return df[~df.isna().any(axis=1)].copy()


def read_aggregated(list_file_name: Iterable[str], file_path: str,
                    skip_rows: int = 0, col_names: bool = True, delim: str = ",") -> pd.DataFrame:
    """Read multiple delimited files into a single DataFrame, adding a ``filename`` column."""
    frames = []
    for f in list_file_name:
        header = 0 if col_names else None
        d = pd.read_csv(os.path.join(file_path, f), sep=delim, skiprows=skip_rows, header=header)
        d.insert(0, "filename", f)
        frames.append(d)
    return pd.concat(frames, ignore_index=True)
