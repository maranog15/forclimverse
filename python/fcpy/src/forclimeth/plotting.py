"""ForClim colour scheme + plots (matplotlib). Port of plot_forclim.R and the
colour helpers in tinyHelperFunctions.R."""
from __future__ import annotations
import os
import re

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt

from ._assets import data_file
from .readio import read_forclimdat

__all__ = ["forclim_speciescol_lookup", "forclim_species_palette", "waldres_cols_pie",
           "my_cols_pie", "plot_species_area", "plot_dbh_distribution"]


def forclim_speciescol_lookup() -> pd.DataFrame:
    """Return the ForClim species colour lookup (kSName, kName, colorcode)."""
    cc = pd.read_csv(data_file("forclim_speciescol.csv"))
    return cc[["kSName", "kName", "colorcode"]].dropna(subset=["kSName"])


def forclim_species_palette(names_as: str = "kName") -> dict:
    """Named palette {species -> hex}. ``names_as`` = 'kName' (Latin) or 'kSName'."""
    cc = forclim_speciescol_lookup()
    return dict(zip(cc[names_as], cc["colorcode"]))


def waldres_cols_pie(pie: bool = True) -> dict:
    """Named colour vector keyed by ForClim species code (kSName); optional pie."""
    cc = forclim_speciescol_lookup()
    cols = dict(zip(cc["kSName"], cc["colorcode"]))
    if pie:
        plt.figure()
        plt.pie(np.ones(len(cc)), labels=cc["kSName"], colors=cc["colorcode"])
        plt.title("Colors for species in ForClim")
    return cols


def my_cols_pie(n: int = 6, colscales=None, pie: bool = True):
    """A palette of ``n`` shades across several base hues (matplotlib approximation
    of the R ggsci material palette)."""
    base = colscales or ["Reds", "Purples", "Blues", "BuGn", "YlOrBr", "Greys"]
    cols = []
    for cmap in base:
        cm = plt.get_cmap(cmap)
        cols += [_to_hex(cm(v)) for v in np.linspace(0.35, 0.9, n)]
    if pie:
        plt.figure()
        plt.pie(np.ones(len(cols)), colors=cols)
    return cols


def _to_hex(rgba):
    return "#%02X%02X%02X" % tuple(int(round(c * 255)) for c in rgba[:3])


def _attach_species(df_codes: pd.Series):
    cc = forclim_speciescol_lookup()
    m = cc.set_index("kSName")
    names = df_codes.map(m["kName"]).fillna(df_codes)
    colors = df_codes.map(m["colorcode"]).fillna("#B3B3B3")
    return names, colors


_YLAB = {"BA": "Basal area [m2/ha]", "Biom": "Biomass [t/ha]", "Trs": "Tree number [#/ha]",
         "Vol": "Volume [m3/ha]", "Prod": "Productivity [m3/ha/yr]"}


def plot_species_area(resultsDir: str, var: str = "BA", title: str | None = None, ax=None):
    """Stacked-area plot of species composition over time (ForClim colours + Latin names).

    ``resultsDir`` is a ``..._Results`` folder (the ``<var>_Mean.DAT`` is found
    recursively) or a direct path to a species ``*_Mean.DAT`` file.
    """
    if os.path.isfile(resultsDir):
        f = resultsDir
    else:
        hits = []
        for dp, _d, fs in os.walk(resultsDir):
            for name in fs:
                if name.lower() == f"{var.lower()}_mean.dat":
                    hits.append(os.path.join(dp, name))
        if not hits:
            raise FileNotFoundError(f"No {var}_Mean.DAT found under: {resultsDir}")
        f = hits[0]
    d = read_forclimdat(f)
    sp_cols = [c for c in d.columns if c != "Time"]
    codes = pd.Series([re.sub(r"^m", "", c) for c in sp_cols])
    names, colors = _attach_species(codes)

    if ax is None:
        _fig, ax = plt.subplots(figsize=(8, 5))
    ax.stackplot(d["Time"], *[d[c].to_numpy() for c in sp_cols],
                 labels=list(names), colors=list(colors), edgecolor="white", linewidth=0.1)
    ax.set_xlabel("Year"); ax.set_ylabel(_YLAB.get(var, var))
    ax.set_title(title or "ForClim species composition over time")
    ax.legend(title="Species", loc="upper left", fontsize=8)
    return ax


def _load_cohorts(x):
    if isinstance(x, pd.DataFrame):
        return x
    import sqlite3
    db = x
    if os.path.isdir(x):
        hits = [os.path.join(dp, f) for dp, _d, fs in os.walk(x) for f in fs if f.endswith(".db")]
        if not hits:
            raise FileNotFoundError(f"No '.db' file found under: {x}")
        db = hits[0]
    con = sqlite3.connect(db)
    try:
        return pd.read_sql_query("SELECT year, run, species, diameter, trees FROM cohorts", con)
    finally:
        con.close()


def plot_dbh_distribution(x, year: int | None = None, binwidth: float = 10.0,
                          patchAreaHa: float = 1 / 12, bySpecies: bool = True,
                          title: str | None = None, ax=None):
    """Number of trees over DBH classes (default: last year), stacked by species."""
    cohorts = _load_cohorts(x)
    need = {"year", "run", "species", "diameter", "trees"}
    if not need.issubset(cohorts.columns):
        raise ValueError(f"cohorts must contain columns: {', '.join(sorted(need))}")
    if year is None:
        year = int(cohorts["year"].max())
    nruns = cohorts["run"].nunique()
    d = cohorts[(cohorts["year"] == year) & (cohorts["trees"] > 0) & cohorts["diameter"].notna()].copy()
    if len(d) == 0:
        raise ValueError(f"No living cohorts found in year {year}.")
    d["dbhclass"] = np.floor(d["diameter"] / binwidth) * binwidth

    if ax is None:
        _fig, ax = plt.subplots(figsize=(8, 5))

    if bySpecies:
        agg = d.groupby(["dbhclass", "species"], as_index=False)["trees"].sum()
        agg["trees_ha"] = agg["trees"] / nruns / patchAreaHa
        classes = np.sort(agg["dbhclass"].unique())
        bottom = np.zeros(len(classes))
        pal = forclim_species_palette("kSName")
        for sp in agg["species"].unique():
            sub = agg[agg["species"] == sp].set_index("dbhclass")["trees_ha"]
            vals = np.array([sub.get(c, 0.0) for c in classes])
            cc = forclim_speciescol_lookup().set_index("kSName")
            label = cc["kName"].get(sp, sp)
            ax.bar(classes + binwidth / 2, vals, width=binwidth * 0.9, bottom=bottom,
                   color=pal.get(sp, "#B3B3B3"), edgecolor="white", linewidth=0.1, label=label)
            bottom += vals
        ax.legend(title="Species", fontsize=8)
    else:
        agg = d.groupby("dbhclass", as_index=False)["trees"].sum()
        agg["trees_ha"] = agg["trees"] / nruns / patchAreaHa
        ax.bar(agg["dbhclass"] + binwidth / 2, agg["trees_ha"], width=binwidth * 0.9, color="#1b7837")

    ax.set_xlabel("DBH class [cm]"); ax.set_ylabel("Trees [n/ha]")
    ax.set_title(title or f"Tree size distribution - year {year}")
    return ax
