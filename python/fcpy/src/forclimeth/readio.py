"""Read ForClim outputs: SQLite cohort DB + plain-text .DAT files.

Python port of readInData.R (read_forclimdb, read_weather), read_forclimdat.R and
get_species_results / get_standclimate_results from tinyHelperFunctions.R.
"""
from __future__ import annotations
import os
import re
import sqlite3
from typing import Sequence

import pandas as pd

__all__ = ["read_forclimdb", "read_weather", "read_forclimdat",
           "get_species_results", "get_standclimate_results"]


def _find_dbs(path_db: str):
    out = []
    for dirpath, _d, files in os.walk(path_db):
        for f in files:
            if f.endswith(".db"):
                out.append(os.path.join(dirpath, f))
    return out


def _as_list(x):
    return [x] if isinstance(x, str) else list(x)


def read_forclimdb(pathDB: str, sqlQueryCohort: str, scNameNeeded, fast: bool = True) -> pd.DataFrame:
    """Import selected results from ForClim's ``db_cohorts.db`` via a SQL query.

    Searches ``pathDB`` recursively for ``.db`` files, keeps those matching any of
    ``scNameNeeded``, runs ``sqlQueryCohort`` on each and concatenates, prepending a
    ``scenario`` column. Returns a pandas DataFrame.
    """
    scen = _as_list(scNameNeeded)
    all_db = _find_dbs(pathDB)
    pattern = "|".join(re.escape(s) for s in scen)
    sub_db = [p for p in all_db if re.search(pattern, p.replace("\\", "/"))]
    if not sub_db:
        raise FileNotFoundError("No '.db' files under 'pathDB' match 'scNameNeeded'.")

    parts = []
    for db in sub_db:
        # label with the scenario token that matched this db path
        label = next((s for s in scen if s in db.replace("\\", "/")), scen[0])
        con = sqlite3.connect(db)
        try:
            d = pd.read_sql_query(sqlQueryCohort, con)
        finally:
            con.close()
        d.insert(0, "scenario", label)
        parts.append(d)
    return pd.concat(parts, ignore_index=True)


def read_weather(pathDB: str, sqlQueryWeather: str, scNameNeeded, FCversion: str = "4.1") -> pd.DataFrame:
    """Import rows from the cohort DB's ``weatherpatch`` table (ForClim 4.1 only)."""
    if FCversion == "4.0.1":
        raise ValueError("This output is provided only under version 4.1")
    return read_forclimdb(pathDB, sqlQueryWeather, scNameNeeded)


# ---------------------------------------------------------------------------
# .DAT text output reader
# ---------------------------------------------------------------------------
_SEP = re.compile(r"^=+\s*$")
_UNIT = re.compile(r"^\[.*\]$")


def _parse_one_dat(file: str) -> pd.DataFrame | None:
    with open(file, "r", errors="replace") as fh:
        lines = fh.read().splitlines()
    if not lines:
        return None
    sep_idx = [i for i, l in enumerate(lines) if _SEP.match(l)]
    if sep_idx:
        lines = lines[max(sep_idx) + 1:]
    # drop leading blank lines
    while lines and not lines[0].strip():
        lines = lines[1:]
    if not lines:
        return None
    header = lines[0].split()
    body = lines[1:]
    # drop a units row ([t/ha] ...) if present
    if body and body[0].strip() and all(_UNIT.match(t) for t in body[0].split()):
        body = body[1:]
    # keep only data rows (first non-space char is a number/sign)
    body = [l for l in body if re.match(r"^\s*[-+0-9]", l)]
    if not body:
        return None
    rows = [l.split() for l in body]
    df = pd.DataFrame(rows).apply(pd.to_numeric, errors="coerce")
    if df.shape[1] == len(header):
        df.columns = header
    return df


def read_forclimdat(path: str, pattern: str = r"\.DAT$", recursive: bool = True):
    """Read ForClim's plain-text ``.DAT`` outputs.

    If ``path`` is a single file, returns one DataFrame. If it is a directory, returns
    a dict of DataFrames keyed by file stem (by relative path if stems clash).
    """
    if os.path.isfile(path):
        return _parse_one_dat(path)
    if os.path.isdir(path):
        rx = re.compile(pattern, re.IGNORECASE)
        files = []
        walker = os.walk(path) if recursive else [(path, [], os.listdir(path))]
        for dp, _d, fs in walker:
            for f in fs:
                if rx.search(f):
                    files.append(os.path.join(dp, f))
        files = sorted(files)
        if not files:
            raise FileNotFoundError(f"No files matching '{pattern}' found under: {path}")
        out, names = {}, []
        for f in files:
            names.append(os.path.splitext(os.path.basename(f))[0])
        if len(set(names)) != len(names):
            names = [os.path.splitext(os.path.relpath(f, path))[0].replace("\\", "/") for f in files]
        for f, nm in zip(files, names):
            out[nm] = _parse_one_dat(f)
        return out
    raise FileNotFoundError(f"Path does not exist: {path}")


def get_species_results(pathDB: str, site: str, scNeeded: str) -> pd.DataFrame:
    """Read species-level ``.DAT`` results into a long/tidy DataFrame
    (Time, specie, variable_name, statistic, value)."""
    sp_dir = os.path.join(pathDB, "Results", site, scNeeded, "Species_Results")
    frames = []
    for f in sorted(os.listdir(sp_dir)):
        fp = os.path.join(sp_dir, f)
        d = _parse_one_dat(fp)
        if d is None:
            continue
        species_name = re.sub(r"\.DAT$", "", f, flags=re.IGNORECASE)
        d = d.rename(columns={c: (c if c == "Time" else f"{c}_{species_name}")
                              for c in d.columns})
        frames.append(d)
    if not frames:
        return pd.DataFrame(columns=["Time", "specie", "variable_name", "statistic", "value"])
    combined = frames[0]
    for d in frames[1:]:
        combined = combined.merge(d, on="Time", how="outer")
    long = combined.melt(id_vars="Time", var_name="variable", value_name="value")
    def _stat(v): return "sd" if v.startswith("sd") else v[0]
    def _spec(v):
        m = re.search(r"(?<=sd).*?(?=_)", v) if v.startswith("sd") else re.search(r"(?<=.).*?(?=_)", v)
        return m.group(0) if m else ""
    def _vname(v):
        m = re.search(r"(?<=_).*", v)
        return re.sub(r"_(mean|stddev)$", "", m.group(0), flags=re.IGNORECASE) if m else ""
    long["statistic"] = long["variable"].map(_stat)
    long["specie"] = long["variable"].map(_spec)
    long["variable_name"] = long["variable"].map(_vname)
    return long[["Time", "specie", "variable_name", "statistic", "value"]]


def get_standclimate_results(pathDB: str, site: str, scNeeded: str, FCversion: str = "4.1") -> pd.DataFrame:
    """Read monthly stand-level climate variables from ``WeatherWater.DAT`` (v4.1)."""
    stand_dir = os.path.join(pathDB, "Results", site, scNeeded, "Stand_Results")
    fp = os.path.join(stand_dir, "WeatherWater.DAT")
    if not os.path.exists(fp):
        return pd.DataFrame()
    d = _parse_one_dat(fp)
    if d is None:
        return pd.DataFrame()
    # keep Year + all <var>_<month> columns, pivot to long-by-month
    month_cols = [c for c in d.columns if re.match(r"^[A-Za-z]+_[A-Za-z]+$", str(c))]
    keep = (["Year"] if "Year" in d.columns else []) + month_cols
    d = d[keep]
    if "Year" not in d.columns:
        return d
    long = d.melt(id_vars="Year", var_name="var_month", value_name="value").dropna(subset=["value"])
    long[["variable", "month"]] = long["var_month"].str.split("_", n=1, expand=True)
    months = {m: i + 1 for i, m in enumerate(
        ["jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"])}
    long["month"] = long["month"].str.lower().map(months)
    wide = long.pivot_table(index=["Year", "month"], columns="variable", values="value").reset_index()
    return wide.sort_values(["Year", "month"]).reset_index(drop=True)
