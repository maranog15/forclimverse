"""prepare_db family: summarise the cohort database into per-ha stand/species/size
attributes. Python port of prepare_db.R (prepare_db, .basnpatch, .szdist,
.szdistpatch, .var).

R uses dotted names (prepare_db.basnpatch); Python uses underscores
(prepare_db_basnpatch). All are also exposed as attributes on ``prepare_db``.
"""
from __future__ import annotations
import numpy as np
import pandas as pd

__all__ = ["prepare_db", "prepare_db_basnpatch", "prepare_db_szdist",
           "prepare_db_szdistpatch", "prepare_db_var"]


def _prep(sd: pd.DataFrame, calipTh: float, agb_expr: str = "components",
          dbhClass: float | None = None) -> pd.DataFrame:
    d = sd[sd["diameter"] >= calipTh].copy()
    d["ba_chrt.m2"] = (0.5 * d["diameter"] / 100) ** 2 * np.pi * d["trees"]
    if agb_expr == "components":
        d["agb_chrt.kg"] = d["brbiomass"] + d["folbiomass"] + d["stembiomass"]
    elif agb_expr == "components_x_trees":
        d["agb_chrt.kg"] = d["trees"] * (d["brbiomass"] + d["folbiomass"] + d["stembiomass"])
    d["diam_m"] = d["diameter"] / 100
    d["dinc_m"] = d["dinc"] / 100
    d["height_m"] = d["height"] / 100
    if dbhClass is not None:
        edges = np.arange(0, 224 + dbhClass, dbhClass)
        mids = (edges[:-1] + dbhClass / 2).astype(int)
        d["DbhClass.cm"] = pd.cut(d["diameter"], bins=edges, labels=mids).astype("float").astype("Int64")
        d["DbhClass.m"] = d["DbhClass.cm"].astype(float) / 100
    return d


def _agg(d: pd.DataFrame, keys: list[str]) -> pd.DataFrame:
    g = d.groupby(keys, dropna=False)
    out = g.agg(dbh_mn_m=("diam_m", "mean"),
                ba_sum_m2=("ba_chrt.m2", "sum"),
                sn_sum=("trees", "sum"),
                agb_sum_t=("agb_chrt.kg", lambda s: s.sum() / 1000),
                LAI_mn=("LAI", "mean"),
                dinc_mean=("dinc_m", "mean"),
                height_mn_m=("height_m", "mean"),
                height_max_m=("height_m", "max"),
                height_min_m=("height_m", "min")).reset_index()
    out["dinc_mn_m"] = out["dinc_mean"] * out["sn_sum"]        # mean(dinc/100 * sn_sum)
    return out


def prepare_db_basnpatch(sd: pd.DataFrame, kPatchSize: float, calipTh: float = 1.27) -> pd.DataFrame:
    """Per-patch, per-species stand attributes (n/ha, m2/ha, t/ha, ...)."""
    d = _prep(sd, calipTh, "components")
    a = _agg(d, ["scenario", "year", "species", "run"])
    a["StemNumber.ha"] = a["sn_sum"] / kPatchSize * 10000
    a["BasalArea.m2.ha"] = a["ba_sum_m2"] / kPatchSize * 10000
    a["AbovegroundBiomass.t.ha"] = a["agb_sum_t"] / kPatchSize * 10000
    a["DbhMean.m"] = a["dbh_mn_m"] / kPatchSize * 10000
    a["LAIMean"] = a["LAI_mn"]
    a["HeightMean.m"] = a["height_mn_m"]; a["HeightMin.m"] = a["height_min_m"]; a["HeightMax.m"] = a["height_max_m"]
    a["DiameterIncMean.m"] = a["dinc_mn_m"] / kPatchSize * 10000
    return a[["scenario", "year", "species", "run", "StemNumber.ha", "BasalArea.m2.ha",
              "AbovegroundBiomass.t.ha", "DbhMean.m", "LAIMean", "HeightMean.m",
              "HeightMin.m", "HeightMax.m", "DiameterIncMean.m"]]


def prepare_db_szdistpatch(sd: pd.DataFrame, kPatchSize: float, dbhClass: float = 4.0,
                           calipTh: float = 1.27) -> pd.DataFrame:
    """Per-patch, per-species, per-DBH-class stand attributes."""
    d = _prep(sd, calipTh, "components_x_trees", dbhClass=dbhClass)
    a = _agg(d, ["scenario", "year", "species", "run", "DbhClass.cm", "DbhClass.m"])
    a["StemNumber.ha"] = a["sn_sum"] / kPatchSize * 10000
    a["BasalArea.m2.ha"] = a["ba_sum_m2"] / kPatchSize * 10000
    a["AbovegroundBiomass.t.ha"] = a["agb_sum_t"] / kPatchSize * 10000
    a["DbhMean.m"] = a["dbh_mn_m"] / kPatchSize * 10000
    a["LAIMean"] = a["LAI_mn"]
    a["HeightMean.m"] = a["height_mn_m"]; a["HeightMin.m"] = a["height_min_m"]; a["HeightMax.m"] = a["height_max_m"]
    a["DiameterIncMean.m"] = a["dinc_mn_m"] / kPatchSize * 10000
    return a.drop(columns=["dbh_mn_m", "ba_sum_m2", "sn_sum", "agb_sum_t", "LAI_mn",
                           "dinc_mean", "dinc_mn_m", "height_mn_m", "height_min_m", "height_max_m"])


def prepare_db(sd: pd.DataFrame, kPatchSize: float, runN: int, calipTh: float = 1.27) -> pd.DataFrame:
    """Per-species stand attributes averaged over all patches (n/ha, m2/ha, t/ha)."""
    d = sd[sd["diameter"] >= calipTh].copy()
    d["ba_chrt.m2"] = (0.5 * d["diameter"] / 100) ** 2 * np.pi * d["trees"]
    biomass = d["biomass_corr"] if "biomass_corr" in d.columns else d.get("biomass", 0.0)
    d["agb_forclim.kg"] = biomass
    d["agb_sollins.kg"] = 1.35 * d["trees"] * 0.12 * (d["diameter"] ** 2.4)
    d["diam_m"] = d["diameter"] / 100; d["dinc_m"] = d["dinc"] / 100; d["height_m"] = d["height"] / 100
    g = d.groupby(["scenario", "year", "species"], dropna=False)
    a = g.agg(dbh_mn_m=("diam_m", "mean"), ba_sum_m2=("ba_chrt.m2", "sum"),
              sn_sum=("trees", "sum"),
              agb_forclim_t=("agb_forclim.kg", lambda s: s.sum() / 1000),
              agb_sollins_t=("agb_sollins.kg", lambda s: s.sum() / 1000),
              LAI_mn=("LAI", "mean"), dinc_mean=("dinc_m", "mean"),
              height_mn_m=("height_m", "mean"), height_max_m=("height_m", "max"),
              height_min_m=("height_m", "min")).reset_index()
    denom = kPatchSize * runN
    out = pd.DataFrame({
        "scenario": a["scenario"], "year": a["year"], "species": a["species"],
        "StemNumber.ha": a["sn_sum"] / denom * 10000,
        "BasalArea.m2.ha": a["ba_sum_m2"] / denom * 10000,
        "AbovegroundBiomass.t.ha.forclim": a["agb_forclim_t"] / denom * 10000,
        "AbovegroundBiomass.t.ha.sollins": a["agb_sollins_t"] / denom * 10000,
        "LAIMean": a["LAI_mn"] / runN,
        "DincMean.m": (a["dinc_mean"] * a["sn_sum"]) / denom * 10000,
        "HeightMean.m": a["height_mn_m"], "HeightMin.m": a["height_min_m"], "HeightMax.m": a["height_max_m"],
    })
    return out


def prepare_db_szdist(sd: pd.DataFrame, kPatchSize: float, runN: int, calipTh: float = 1.27,
                      dbhClass: float = 4.0) -> pd.DataFrame:
    """Per-species, per-DBH-class stand attributes averaged over all patches."""
    d = _prep(sd, calipTh, "components", dbhClass=dbhClass)
    a = _agg(d, ["scenario", "year", "species", "DbhClass.cm", "DbhClass.m"])
    denom = kPatchSize * runN
    out = pd.DataFrame({
        "scenario": a["scenario"], "year": a["year"], "species": a["species"],
        "DbhClass.cm": a["DbhClass.cm"], "DbhClass.m": a["DbhClass.m"],
        "StemNumber.ha": a["sn_sum"] / denom * 10000,
        "BasalArea.m2.ha": a["ba_sum_m2"] / denom * 10000,
        "AbovegroundBiomass.t.ha": a["agb_sum_t"] / denom * 10000,
        "LAIMean": a["LAI_mn"] / runN,
        "DincMean.m": a["dinc_mn_m"] / denom * 10000,
        "HeightMean.m": a["height_mn_m"], "HeightMin.m": a["height_min_m"], "HeightMax.m": a["height_max_m"],
    })
    return out


def prepare_db_var(sd: pd.DataFrame, kPatchSize: float, runN: int, calipTh: float = 1.27) -> pd.DataFrame:
    """Per-species means over patches plus the across-patch variance of each attribute."""
    d = _prep(sd, calipTh, "components")
    per_patch = _agg(d, ["scenario", "year", "species", "run"])
    g = per_patch.groupby(["scenario", "year", "species"], dropna=False)
    cols = {"ba_sum_m2": "ba", "sn_sum": "sn", "agb_sum_t": "agb", "LAI_mn": "lai",
            "height_mn_m": "hmn", "height_min_m": "hmin", "height_max_m": "hmax"}
    agg = {}
    for c in cols:
        agg[f"{c}_sum"] = (c, "sum")
        agg[f"{c}_var"] = (c, "var")
    a = g.agg(**agg).reset_index()
    denom = kPatchSize * runN
    out = pd.DataFrame({
        "scenario": a["scenario"], "year": a["year"], "species": a["species"],
        "StemNumber.ha": a["sn_sum_sum"] / denom * 10000,
        "BasalArea.m2.ha": a["ba_sum_m2_sum"] / denom * 10000,
        "AbovegroundBiomass.t.ha": a["agb_sum_t_sum"] / denom * 10000,
        "LAIMean": a["LAI_mn_sum"] / runN,
        "HeightMean.m": a["height_mn_m_sum"] / runN,
        "HeightMin.m": a["height_min_m_sum"] / runN,
        "HeightMax.m": a["height_max_m_sum"] / runN,
        "StemNumber.ha_var": a["sn_sum_var"],
        "BasalArea.m2.ha_var": a["ba_sum_m2_var"],
        "AbovegroundBiomass.t.ha_var": a["agb_sum_t_var"],
        "LAIMean_var": a["LAI_mn_var"],
        "HeightMean.m_var": a["height_mn_m_var"],
        "HeightMin.m_var": a["height_min_m_var"],
        "HeightMax.m_var": a["height_max_m_var"],
    })
    return out


# expose the dotted-name variants as attributes on prepare_db (R parity)
prepare_db.basnpatch = prepare_db_basnpatch      # type: ignore[attr-defined]
prepare_db.szdist = prepare_db_szdist            # type: ignore[attr-defined]
prepare_db.szdistpatch = prepare_db_szdistpatch  # type: ignore[attr-defined]
prepare_db.var = prepare_db_var                  # type: ignore[attr-defined]
