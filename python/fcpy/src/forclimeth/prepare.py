"""prep_sd: derive per-ha basal area, tree numbers, mortality and BA increment
from alive + dead cohort tables. Python port of prep_sd (readInData.R)."""
from __future__ import annotations
import numpy as np
import pandas as pd

__all__ = ["prep_sd"]


def prep_sd(sd_alive: pd.DataFrame, sd_dead: pd.DataFrame,
            kPatchSize: float, runN: int, calipTh: float = 1.27) -> pd.DataFrame:
    """Prepare simulation data for a study site.

    Returns a DataFrame with columns scenario, Year, Species, BasalArea.m2.ha,
    LivingTrees.ha, BasalAreaDead.m2.ha, StemNumberDead.ha, TreeMort.percent,
    BasalAreaIncrement.ha.
    """
    scale = kPatchSize * runN
    pi = np.pi

    # ---- dead trees ----
    dd = sd_dead[sd_dead["diameter"] >= calipTh].copy()
    dd["ba_chrt.m2"] = (0.5 * dd["diameter"] / 100) ** 2 * pi * dd["dtrees"]
    gdead = (dd.groupby(["scenario", "year", "species", "speciesid", "type"], as_index=False)
               .agg(**{"ba_sum.m2": ("ba_chrt.m2", "sum"),
                       "sn_sum": ("dtrees", "sum")}))
    gdead["ba_sum.m2"] = gdead["ba_sum.m2"] / scale * 10000
    gdead["sn_sum"] = gdead["sn_sum"] / scale * 10000
    gdead["type"] = np.where(gdead["type"] == 1, "died naturally", "harvested")
    dead = gdead.rename(columns={"year": "Year", "species": "Species",
                                 "ba_sum.m2": "BasalAreaDead.m2.ha",
                                 "sn_sum": "StemNumberDead.ha"}).drop_duplicates()

    # ---- alive trees ----
    aa = sd_alive[sd_alive["diameter"] >= calipTh].copy()
    aa["ba_chrt.m2"] = (0.5 * aa["diameter"] / 100) ** 2 * pi * aa["trees"]
    aa["dinc_chrt.m"] = aa["dinc"] / 100 * aa["trees"]
    galive = (aa.groupby(["scenario", "year", "species"], as_index=False)
                .agg(**{"ba_sum.m2": ("ba_chrt.m2", "sum"),
                        "sn_sum": ("trees", "sum"),
                        "dinc_sum.m": ("dinc_chrt.m", "sum")}))
    for c in ("ba_sum.m2", "sn_sum", "dinc_sum.m"):
        galive[c] = galive[c] / scale * 10000
    galive["type"] = "alive"
    alive = galive.rename(columns={"year": "Year", "species": "Species",
                                   "ba_sum.m2": "BasalArea.m2.ha",
                                   "sn_sum": "LivingTrees.ha"}).drop_duplicates()

    # ---- join + derived quantities ----
    out = alive.merge(dead, on=["scenario", "Year", "Species"], how="left",
                      suffixes=("", "_dead"))
    out["TreeMort.percent"] = out["StemNumberDead.ha"] / out["LivingTrees.ha"] * 100
    ba = out["BasalArea.m2.ha"].to_numpy()
    lag = np.empty_like(ba)
    lag[0] = ba[0] if len(ba) else np.nan
    lag[1:] = ba[:-1]
    out["BasalAreaIncrement.ha"] = out["BasalArea.m2.ha"] - lag

    drop = [c for c in out.columns if "type" in c] + \
           [c for c in ("dinc_sum.m", "speciesid") if c in out.columns]
    return out.drop(columns=drop)
