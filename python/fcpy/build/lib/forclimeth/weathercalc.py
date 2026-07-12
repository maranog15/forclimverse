"""Weather/water-balance calculators: forclim_WB (ForClim drought index / PET / AET
/ soil moisture) and calc_siteWeather (site.xml weather generator parameters).
Port of forclim_udr.R and calc_forclimWeatherPars.R."""
from __future__ import annotations
import calendar

import numpy as np
import pandas as pd

from .utils import round_df

__all__ = ["forclim_WB", "calc_siteWeather"]

# heat-index / latitude coefficients (Bugmann & Cramer 1998)
_kA = [1.1226, 0.9859, 1.0454, 0.9708, 0.9605, 0.9185, 0.9669, 0.9892, 0.9900, 1.0600, 1.0815, 1.1444]
_kB = [-7.3094e-3, -3.8701e-3, -4.9231e-4, 3.5179e-3, 7.1453e-3, 8.4718e-3,
       7.6410e-3, 4.9436e-3, 1.2000e-3, -2.6256e-3, -6.3692e-3, -8.6598e-3]


def forclim_WB(syear, eyear, mT, prcp, kBS, kLat, kSlAsp, mode):
    """ForClim monthly water balance -> drought index / PET / AET / soil moisture.

    ``mT`` (30-yr mean monthly temperature) and ``prcp`` (monthly precip, cm) are
    year x 12 tables. ``mode`` in {'Monthly','Annual','Seasonal','PET','AET','SM'}.
    """
    kCw, kIcpt, kDTT = 12.0, 0.3, 5.5
    kPM, k1, k2 = 1.6, 0.2, 1.514
    k3, k4, k5, k6 = 6.75e-7, -7.71e-5, 0.01792, 0.49239
    mTa = np.asarray(mT, dtype=float)
    Pa = np.asarray(prcp, dtype=float)
    nyrs = eyear - syear + 1
    kSlAsp = 0
    kPMod = 1 + kSlAsp * 0.125 if kSlAsp > 0 else 1 + kSlAsp * 0.063

    potEv = np.full((nyrs, 12), np.nan)
    uDr = np.full((nyrs, 12), np.nan)
    M = np.full((nyrs, 12), np.nan)
    uDrAn_all, uDrSe_all = [], []
    SM = [kBS] * 12
    uAET = [0.0] * 12

    for cyear in range(nyrs):
        kHi = sum(max(0.0, k1 * mTa[cyear, t]) ** k2 for t in range(12))
        kC = ((k3 * kHi + k4) * kHi + k5) * kHi + k6
        kLatPtr = [_kA[t] + _kB[t] * kLat for t in range(12)]
        SM = [kBS] * 12
        gPET = [0.0] * 12; gPi = [0.0] * 12; gS = [0.0] * 12; gD = [0.0] * 12; gE = [0.0] * 12
        for t in range(12):
            gPET[t] = kPM * kPMod * kLatPtr[t] * (10 / kHi * max(mTa[cyear, t], 0)) ** kC if kHi else 0.0
            gPi[t] = min(kIcpt * Pa[cyear, t], gPET[t])
            gPs = Pa[cyear, t] - gPi[t]
            gS[t] = min(kBS, kCw) * SM[t] / kBS
            gD[t] = gPET[t] - gPi[t]
            gE[t] = min(gS[t], gD[t])
            if t <= 10:
                SM[t + 1] = max(min(SM[t] + (gPs - gE[t]), kBS), 0)
            Dr = 1.0 - gE[t] / gD[t] if gD[t] != 0 else 0.0
            uAET[t] = gE[t] + gPi[t]
            potEv[cyear, t] = gPET[t]; M[cyear, t] = SM[t]; uDr[cyear, t] = Dr

        uDrAn, cnt = 0.0, 0
        for m in range(12):
            if mTa[0, m] >= kDTT:
                cnt += 1
                uDrAn += (gE[m] / gD[m]) if gD[m] != 0 else 1
        uDrAn_all.append(1 - uDrAn / cnt if cnt else uDrAn)

        uDrSe, cnt = 0.0, 0
        for m in range(3, 10):                      # Apr..Oct (northern hemisphere)
            if mTa[0, m] >= kDTT:
                cnt += 1
                uDrSe += (gE[m] / gD[m]) if gD[m] != 0 else 1
        uDrSe_all.append(1 - uDrSe / cnt if cnt else uDrSe)

    if mode == "Monthly":
        return pd.DataFrame(uDr)
    if mode == "Annual":
        return pd.DataFrame(uDrAn_all)
    if mode == "Seasonal":
        return pd.DataFrame(uDrSe_all)
    if mode == "PET":
        return pd.DataFrame(potEv)
    if mode == "SM":
        return pd.DataFrame(SM)
    if mode == "AET":
        return pd.DataFrame(uAET)
    raise ValueError("mode must be one of Monthly/Annual/Seasonal/PET/AET/SM")


def calc_siteWeather(datamonthly: pd.DataFrame, var=("prcp", "tavg")) -> pd.DataFrame:
    """Derive the site.xml weather-generator parameters (ID, name, mT, sdT, mP, sdP, rTP)
    from long-format monthly weather (columns siteId, lon, lat, var, month, monthlyVal)."""
    d = datamonthly.copy()
    d["month_dt"] = pd.to_datetime(d["month"])
    idx = [c for c in d.columns if c not in ("var", "monthlyVal")]
    wide = d.pivot_table(index=idx, columns="var", values="monthlyVal", aggfunc="first").reset_index()
    tcol = "tave" if "tave" in wide.columns else ("tavg" if "tavg" in wide.columns else var[1])
    wide = wide.rename(columns={tcol: "tave"})
    wide["ID"] = wide["month_dt"].dt.month
    wide["name"] = wide["month_dt"].dt.month.map(lambda m: calendar.month_abbr[m].lower())
    wide["prcp_log"] = np.log(wide["prcp"] / 10 + 1)          # mm -> cm, ln(mP+1)

    stats = (wide.groupby(["ID", "name"])
                 .agg(tave_mean=("tave", "mean"), tave_sd=("tave", "std"),
                      prcp_log_mean=("prcp_log", "mean"), prcp_log_sd=("prcp_log", "std"))
                 .reset_index())
    # add month 0 = December of the previous year (= this Dec)
    dec = stats[stats["ID"] == 12].copy(); dec["ID"] = 0
    stats = pd.concat([dec, stats], ignore_index=True)
    stats["ID"] = stats["ID"].map(lambda i: f"{int(i):02d}")

    # rTP = Pearson correlation of monthly T and P across years, per month
    wide["year"] = wide["month_dt"].dt.year
    rtp = (wide.groupby("name")
               .apply(lambda g: g["prcp_log"].corr(g["tave"]))
               .reset_index(name="rTP"))
    out = stats.merge(rtp, on="name", how="left").rename(
        columns={"tave_mean": "mT", "tave_sd": "sdT", "prcp_log_mean": "mP", "prcp_log_sd": "sdP"})
    out = out[["ID", "name", "mT", "sdT", "mP", "sdP", "rTP"]]
    return round_df(out, 4)
