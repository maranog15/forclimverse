"""ForClim parameter calculators: calc_kBS, calc_kPatchSize, calc_kSlAsp, mT.

Python port of calc_kBS.R, calc_kPatchSize.R, calc_kSlAsp.R, mT.R.
"""
from __future__ import annotations
import numpy as np
import pandas as pd

from ._assets import data_file

__all__ = ["calc_kBS", "calc_kPatchSize", "calc_kSlAsp", "mT"]


def _mvg_swc(psi, alpha, n, ths, thr):
    """Mualem-van Genuchten soil-water content (Schmidt-Waltert et al. 2019)."""
    m = 1 - 1 / n
    wetness = 1.0 / ((1 + (alpha * psi) ** n) ** m)
    return wetness * (ths - thr) + thr


def calc_kBS(df_soil: pd.DataFrame, mode: int = 1, FCversion: str = "4.0.1",
             soildepth: int = 1000) -> pd.DataFrame:
    """Available water content (Bucket Size, cm) from soil textural properties.

    mode 2 = Wessolek (2009) pedotransfer (ported, self-contained via the bundled
    van Genuchten lookup table). Returns a one-row DataFrame with kBS (or
    kBSmean/kBSmin for FCversion '4.1').

    modes 1 (ROSETTA) and 3 (Puhlmann) depend on external soil models; call the R
    package for those, or open an issue to add a Python soil backend.
    """
    mode = int(mode)
    if mode != 2:
        raise NotImplementedError(
            "calc_kBS mode %d needs an external soil model (ROSETTA/Puhlmann). "
            "Only mode 2 (Wessolek 2009) is ported. Use mode=2." % mode)

    df = df_soil.copy()
    wtab = pd.read_csv(data_file("hydpar_wessolek.csv"))
    hp = df.merge(wtab, on="texture", how="left")
    if hp[["ths", "thr", "alpha", "npar"]].isna().any().any():
        bad = sorted(set(df["texture"]) - set(wtab["texture"]))
        raise ValueError(f"Unknown texture class(es) for Wessolek table: {bad}")

    hp["fc_vol"] = _mvg_swc(63.0, hp["alpha"] / 100, hp["npar"], hp["ths"], hp["thr"])
    hp["pwp_vol"] = _mvg_swc(15848.0, hp["alpha"] / 100, hp["npar"], hp["ths"], hp["thr"])
    hp["awc_vol"] = hp["fc_vol"] - hp["pwp_vol"]
    hp["thick"] = (hp["lower"] - hp["upper"]) * 10.0
    hp["awc_mm"] = hp["awc_vol"] * (1 - hp["gravel"] / 100) * hp["thick"]

    hp = hp.sort_values(["x", "y", "thick"])
    hp["progressive_sum"] = hp.groupby(["x", "y"])["thick"].cumsum()
    hp = hp[hp["progressive_sum"] <= soildepth]
    kbs = hp.groupby(["x", "y"], as_index=False).agg(kBS=("awc_mm", lambda s: s.sum() / 10))

    if FCversion == "4.1":
        return pd.DataFrame({"kBSmean": [kbs["kBS"].mean()], "kBSmin": [kbs["kBS"].min()]})
    return pd.DataFrame({"kBS": [kbs["kBS"].mean()]})


def calc_kPatchSize(siteSize: float, runId: int = 200) -> float:
    """Patch size in m2 for a site of ``siteSize`` ha and ``runId`` patches
    (constrained to 400-1000 m2, Shugart & West 1979)."""
    if siteSize < 0.04:
        raise ValueError("kPatchSize < 400 m2 (too small; 400 <= kPatchSize <= 1000).")
    n_patches = np.arange(siteSize * 10000 / 1000, siteSize * 10000 / 400 + 1e-9, 0.1)
    no_rep = runId / n_patches
    keep = n_patches >= 1
    n_patches, no_rep = n_patches[keep], np.round(no_rep[keep])
    idx = round(len(n_patches) / 2) - 1           # R slice(round(len/2)) (1-based)
    no_rep_sel = no_rep[idx]
    n_p = runId / no_rep_sel
    kPatchSize = (siteSize * 10000) / n_p
    if kPatchSize > 1000.0:
        raise ValueError("kPatchSize > 1000 m2 (too large). Increase 'runId'.")
    return float(kPatchSize)


def calc_kSlAsp(slope_deg: float, aspect_deg: float, digits: int = 2) -> float:
    """Slope-aspect correction factor kSlAsp (Bennie et al. 2008, dev. by U. Hiltner)."""
    if slope_deg > 45.0 or slope_deg < 0.0:
        raise ValueError("'slope_deg' out of range. Enter a number between 0 and 45 degrees.")
    slope_rad = slope_deg * np.pi / 180
    aspect_rad = aspect_deg * np.pi / 180
    return round(-2.83 * np.cos(aspect_rad) * np.sin(slope_rad), digits)


def mT(year_ini: int, year_last: int, n: int, df_temp: pd.DataFrame) -> pd.DataFrame:
    """Long-term (n-year block) mean monthly temperature table, wide by month.

    ``df_temp`` needs columns Year, Month, temp. Returns a DataFrame indexed by Year
    with columns Jan..Dec of the block-mean temperature (mT).
    """
    ind = np.arange(year_ini, year_last + 1, n)
    df = df_temp.copy()
    df["thirty"] = np.searchsorted(ind, df["Year"], side="right")
    df_mt = (df.groupby(["thirty", "Month"], as_index=False)["temp"].mean()
               .rename(columns={"temp": "mT"}))
    merged = df.merge(df_mt, on=["thirty", "Month"])
    wide = merged.pivot_table(index="Year", columns="Month", values="mT")
    months = ["Jan", "Feb", "Mar", "Apr", "May", "Jun",
              "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]
    wide = wide.rename(columns={i + 1: months[i] for i in range(12)})
    return wide
