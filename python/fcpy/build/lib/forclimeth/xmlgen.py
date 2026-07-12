"""Generate ForClim input XML files (setup, site, species, states, weather).

Python port of atSetupXml.R, atSiteXml.R, atSpeciesXml.R, atStatesXml.R,
atWeatherXml.R. Control tables are built by the ``make_*`` functions and written by
the ``create_*`` functions, mirroring the R API.
"""
from __future__ import annotations
import os
from typing import Optional

import numpy as np
import pandas as pd
from lxml import etree

from ._assets import data_file

__all__ = [
    "make_setupctrl", "create_setupxml",
    "make_sitectrl", "create_sitexml",
    "make_speciesctrl", "create_speciesxml",
    "make_statectrl_inv", "create_statesxml_ibm",
    "create_weatherxml",
]


# --------------------------------------------------------------------------- #
# helpers
# --------------------------------------------------------------------------- #
def _fmt(v) -> str:
    """Format a value the way the R writers do (integral floats without '.0')."""
    if isinstance(v, bool):
        return "True" if v else "False"
    if isinstance(v, (int, np.integer)):
        return str(int(v))
    if isinstance(v, (float, np.floating)):
        if np.isnan(v):
            return "NA"
        return str(int(v)) if float(v).is_integer() else repr(float(v))
    return str(v)


def _sub(parent, tag, value):
    el = etree.SubElement(parent, tag)
    el.text = _fmt(value)
    return el


def _write(doc, path):
    tree = etree.ElementTree(doc)
    tree.write(path, pretty_print=True, xml_declaration=True, encoding="UTF-8")


# --------------------------------------------------------------------------- #
# SETUP
# --------------------------------------------------------------------------- #
_ALL_SPECIES = [f"{i:02d}" for i in range(30)]


def make_setupctrl(initTime, endTime, FCversion="4.0.1",
                   nameSitePar="Site_dry-submontane.xml", pathSitePar="../../Data/Sites/",
                   nameSpecPar="Species_ForClim_v401.xml", pathSpecPar="../../Data/Species/",
                   isCC="False", nameClimPar="nameHere.xml", pathClimPar="../../Data/Climate/",
                   isSnow="True", modelVar="12", isWeather="False",
                   nameWeatherPar="nameHere.xml", pathWeatherPar="../../Data/Weather/",
                   isHarvest="False", nameHarPar="Management_ktype08_dry-submontane_default.xml",
                   pathHarPar="../../Data/Management/", nameStates="nameHere.xml",
                   nameOutStates="nameOutHere.xml", pathStates="../../Data/States/",
                   isStandDataIn="False", isStateIn="False", isStateOut="False", yearStateOut=np.nan,
                   nameResults="ref", pathResults="../../Results/", cohortOut="False",
                   logDIncOut="False", limFactOut="True", cohortsSQLiteOut="True",
                   simName="dry-submontane_reference", runNumber=200, viewStep=1, viewStepSql=1,
                   startOutput=0, seedValue=1, modOutputConsole="False", actualSpec="all",
                   RS="True") -> dict:
    """Build the setup control dict for :func:`create_setupxml` (RS forced to True)."""
    if RS != "True":
        print("Argument 'RS' is forced to 'True' in forclimeth (random weather sampling is always enabled).")
        RS = "True"
    if isWeather == "True" and FCversion == "4.0.1":
        raise ValueError("Cannot simulate version 4.0.1 with weather timeseries; switch to 4.1.")
    spec_list = _ALL_SPECIES if (isinstance(actualSpec, str) and actualSpec == "all") \
        else ([actualSpec] if isinstance(actualSpec, str) else list(actualSpec))
    ctrl = dict(FCversion=FCversion, nameSitePar=nameSitePar, pathSitePar=pathSitePar,
                nameSpecPar=nameSpecPar, pathSpecPar=pathSpecPar, isCC=isCC,
                nameClimPar=nameClimPar, pathClimPar=pathClimPar, isSnow=isSnow, modelVar=modelVar,
                isWeather=isWeather, nameWeatherPar=nameWeatherPar, pathWeatherPar=pathWeatherPar,
                isHarvest=isHarvest, nameHarPar=nameHarPar, pathHarPar=pathHarPar,
                nameStates=nameStates, nameOutStates=nameOutStates, pathStates=pathStates,
                isStandDataIn=isStandDataIn, isStateIn=isStateIn, isStateOut=isStateOut,
                yearStateOut=yearStateOut, nameResults=nameResults, pathResults=pathResults,
                cohortOut=cohortOut, logDIncOut=logDIncOut, limFactOut=limFactOut,
                cohortsSQLiteOut=cohortsSQLiteOut, simName=simName, initTime=initTime,
                endTime=endTime, runNumber=runNumber, viewStep=viewStep, viewStepSql=viewStepSql,
                startOutput=startOutput, seedValue=seedValue, modOutputConsole=modOutputConsole,
                actualSpec=spec_list, RS=RS)
    return ctrl


def create_setupxml(outPathXml: str, controlFileSetup, FCversion="4.0.1") -> None:
    """Write the setup xml(s) as ``<outPathXml>/ForClimSetup_<simName>.xml``."""
    rows = [controlFileSetup] if isinstance(controlFileSetup, dict) else list(controlFileSetup)
    for c in rows:
        doc = etree.Element("configData")
        _sub(doc, "version", c["FCversion"])
        site = etree.SubElement(doc, "siteParam")
        _sub(site, "name", c["nameSitePar"]); _sub(site, "path", c["pathSitePar"])
        spec = etree.SubElement(doc, "speciesParam")
        _sub(spec, "name", c["nameSpecPar"]); _sub(spec, "path", c["pathSpecPar"])
        clim = etree.SubElement(doc, "climateParam")
        _sub(clim, "isCC", c["isCC"]); _sub(clim, "name", c["nameClimPar"]); _sub(clim, "path", c["pathClimPar"])
        snow = etree.SubElement(doc, "snowParam"); _sub(snow, "isSnowModule", c["isSnow"])
        ms = etree.SubElement(doc, "modelStructure"); _sub(ms, "variant", c["modelVar"])
        wp = etree.SubElement(doc, "weatherParam")
        _sub(wp, "isWeatherInput", c["isWeather"]); _sub(wp, "name", c["nameWeatherPar"]); _sub(wp, "path", c["pathWeatherPar"])
        mp = etree.SubElement(doc, "managementParam")
        _sub(mp, "isHarvest", c["isHarvest"]); _sub(mp, "name", c["nameHarPar"]); _sub(mp, "path", c["pathHarPar"])
        st = etree.SubElement(doc, "states")
        _sub(st, "name", c["nameStates"]); _sub(st, "nameOut", c["nameOutStates"]); _sub(st, "path", c["pathStates"])
        _sub(st, "standDataIn", c["isStandDataIn"]); _sub(st, "stateIn", c["isStateIn"])
        _sub(st, "stateOut", c["isStateOut"]); _sub(st, "yearStateOut", c["yearStateOut"])
        res = etree.SubElement(doc, "results")
        _sub(res, "name", c["nameResults"]); _sub(res, "path", c["pathResults"])
        _sub(res, "cohortOut", c["cohortOut"]); _sub(res, "logDIncOut", c["logDIncOut"])
        _sub(res, "limFactOut", c["limFactOut"]); _sub(res, "cohortsSQLiteOut", c["cohortsSQLiteOut"])
        sim = etree.SubElement(doc, "simulation")
        _sub(sim, "name", c["simName"]); _sub(sim, "initTime", c["initTime"]); _sub(sim, "endTime", c["endTime"])
        _sub(sim, "runNumber", c["runNumber"]); _sub(sim, "viewStep", c["viewStep"])
        _sub(sim, "viewStepSQL", c["viewStepSql"]); _sub(sim, "startOutput", c["startOutput"])
        _sub(sim, "seedValue", c["seedValue"])
        if FCversion == "4.1":
            _sub(sim, "RS", c["RS"])
        out = etree.SubElement(doc, "output"); _sub(out, "disable", c["modOutputConsole"])
        for sp in c["actualSpec"]:
            a = etree.SubElement(doc, "actualSpecies"); _sub(a, "kID", sp)
        path = os.path.join(outPathXml, f"ForClimSetup_{c['simName']}.xml")
        _write(doc, path)
        print("setup xml created successfully!")


# --------------------------------------------------------------------------- #
# SITE
# --------------------------------------------------------------------------- #
_DEFAULT_WEATHER = pd.DataFrame({
    "ID": [f"{i:02d}" for i in range(13)],
    "name": ["dec", "jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"],
    "mT": [-0.8, -1.37, 0.99, 5.24, 9.48, 13.9, 17.06, 18.69, 17.7, 14.27, 8.79, 3.22, -0.8],
    "sdT": [2.12, 2.2, 2.28, 1.89, 1.53, 1.61, 1.39, 1.55, 1.47, 1.72, 1.61, 1.49, 2.12],
    "mP": [1.68, 1.52, 1.42, 1.4, 1.34, 1.46, 1.63, 1.76, 1.86, 2.63, 1.61, 1.65, 1.68],
    "sdP": [0.73, 0.67, 0.82, 0.67, 0.58, 0.51, 0.44, 0.43, 0.43, 0.52, 0.66, 0.64, 0.73],
    "rTP": [0.28, 0.25, 0.32, -0.14, -0.25, -0.33, -0.23, -0.41, -0.42, -0.22, -0.19, -0.12, 0.28],
})


def make_sitectrl(siteName="dry-submontane", nameSitePar="Site_dry-submontane.xml",
                  FCversion="4.0.1", kPatchSize=500, kDistP=0.0, kBSmin=10, kBSmean=15, kBS=15,
                  kG=0.9, kDrTh=0.2, kCw=12, kIcpt=0.3, kLat=46.76, kSlAsp=0.0, kBrPr=20,
                  kEstP=0.1, kEstDens=0.006, kTrMax=30000.0, kTreeCohort=50, kInitDBH=1.27,
                  kInitDBHMin=0.5, kInitDBHSd=1.0, kDBHDiffMax=0.5, kLAtt=0.25, kAlpha=2.3,
                  kDeathP=4.605, kMinRelInc=0.1, kMinAbsInc=0.03, kSGrT=2, kSlowGrP=0.368,
                  kAshFree=0.929, kRSR=4.0, kConv=0.0025, kDTT=5.5, kIncitProb=0.5, uWiT=-2.17,
                  uDrAn=0.023, uDrSe=0.023, uDDAn=1933.4, uDDSe=1933.4, kREWsp=0.9, kREWfl=0.5,
                  kAvN=80, kLossW=0.03, kLossT=0.2, kNC=0.005, weatherPar="default", df=None) -> dict:
    """Build the site control dict for :func:`create_sitexml`."""
    if weatherPar == "default":
        wl = _DEFAULT_WEATHER.copy()
    elif weatherPar == "myweather":
        if df is None:
            raise ValueError("Argument 'df' is missing with no default.")
        wl = df.copy()
    else:
        wl = _DEFAULT_WEATHER.assign(mT=np.nan, sdT=np.nan, mP=np.nan, sdP=np.nan, rTP=np.nan)

    c = dict(siteName=siteName, nameSitePar=nameSitePar, version=FCversion, kPatchSize=kPatchSize,
             kDistP=kDistP, kCw=kCw, kBS=kBS, kBSmin=kBSmin, kBSmean=kBSmean, kG=kG, kDrTh=kDrTh,
             kIcpt=kIcpt, kLat=kLat, kSlAsp=kSlAsp, kBrPr=kBrPr, kEstP=kEstP, kEstDens=kEstDens,
             kTrMax=kTrMax, kTreeCohort=kTreeCohort, kInitDBH=kInitDBH, kInitDBHSd=kInitDBHSd,
             kInitDBHMin=kInitDBHMin, kDBHDiffMax=kDBHDiffMax, kLAtt=kLAtt, kAlpha=kAlpha,
             kDeathP=kDeathP, kMinRelInc=kMinRelInc, kMinAbsInc=kMinAbsInc, kSGrT=kSGrT,
             kSlowGrP=kSlowGrP, kAshFree=kAshFree, kRSR=kRSR, kConv=kConv, kDTT=kDTT, uWiT=uWiT,
             uDrAn=uDrAn, uDrSe=uDrSe, uDDAn=uDDAn, uDDSe=uDDSe, kREWsp=kREWsp, kREWfl=kREWfl,
             kAvN=kAvN, kLossW=kLossW, kLossT=kLossT, kIncitProb=kIncitProb, kNC=kNC, weatherPar=wl)
    return c


def create_sitexml(outPathXml: str, controlFileSite, FCversion="4.0.1") -> None:
    """Write the site xml(s)."""
    rows = [controlFileSite] if isinstance(controlFileSite, dict) else list(controlFileSite)
    for c in rows:
        doc = etree.Element("siteData")
        _sub(doc, "version", FCversion)
        gen = etree.SubElement(doc, "general")
        _sub(gen, "kPatchSize", c["kPatchSize"]); _sub(gen, "kDistP", c["kDistP"])
        water = etree.SubElement(doc, "water")
        if FCversion == "4.1":
            _sub(water, "kBSmin", c["kBSmin"]); _sub(water, "kBSmean", c["kBSmean"])
            _sub(water, "kG", c["kG"]); _sub(water, "kDrTh", c["kDrTh"])
        else:
            _sub(water, "kBS", c["kBS"])
        _sub(water, "kCw", c["kCw"]); _sub(water, "kIcpt", c["kIcpt"])
        _sub(water, "kLat", c["kLat"]); _sub(water, "kSlAsp", c["kSlAsp"])
        plant = etree.SubElement(doc, "plant")
        for tag in ("kBrPr", "kEstP", "kEstDens", "kTrMax", "kTreeCohort", "kInitDBH",
                    "kInitDBHSd", "kInitDBHMin", "kDBHDiffMax", "kLAtt", "kAlpha", "kDeathP",
                    "kMinRelInc", "kMinAbsInc", "kSGrT", "kSlowGrP", "kAshFree", "kRSR",
                    "kConv", "kDTT"):
            _sub(plant, tag, c[tag])
        if FCversion == "4.1":
            _sub(plant, "kIncitProb", c["kIncitProb"]); _sub(plant, "kREWsp", c["kREWsp"])
            _sub(plant, "kREWfl", c["kREWfl"])
        for tag in ("uWiT", "uDrAn", "uDrSe", "uDDAn", "uDDSe"):
            _sub(plant, tag, c[tag])
        soil = etree.SubElement(doc, "soil")
        for tag in ("kAvN", "kLossW", "kLossT", "kNC"):
            _sub(soil, tag, c[tag])
        w = c["weatherPar"].reset_index(drop=True)
        for j in range(13):
            wn = etree.SubElement(doc, "weather")
            _sub(wn, "ID", w.loc[j, "ID"]); _sub(wn, "name", w.loc[j, "name"])
            _sub(wn, "mT", w.loc[j, "mT"]); _sub(wn, "sdT", w.loc[j, "sdT"])
            _sub(wn, "mP", w.loc[j, "mP"]); _sub(wn, "sdP", w.loc[j, "sdP"])
            _sub(wn, "rTP", w.loc[j, "rTP"])
        _write(doc, os.path.join(outPathXml, c["nameSitePar"]))
        print("site.xml created successfully!")


# --------------------------------------------------------------------------- #
# SPECIES
# --------------------------------------------------------------------------- #
_SPEC_COMMON = ["kID", "kName", "kSName", "kType", "kHMax", "kAMax", "kDMax", "kG", "kDDMin",
                "kWiTN", "kWiTX", "kDrTol", "kNTol", "kBrow", "kLy", "kLa", "kLQ", "kImmT", "kWD"]


def make_speciesctrl(pathSpecTemp=None, nameSpecTemp=None, FCversion="4.0.1",
                     speciesTable=None) -> pd.DataFrame:
    """Build the species control table: from your own parameter table
    (``speciesTable`` = DataFrame or csv/tsv path) or from a bundled xml template."""
    # Option A: user-supplied table
    if speciesTable is not None:
        if isinstance(speciesTable, str):
            if not os.path.exists(speciesTable):
                raise FileNotFoundError(f"File given in 'speciesTable' does not exist: {speciesTable}")
            tab = pd.read_csv(speciesTable, dtype=str)
        elif isinstance(speciesTable, pd.DataFrame):
            tab = speciesTable.astype(str)
        else:
            raise TypeError("'speciesTable' must be a DataFrame or a path to a delimited file.")
        required = _SPEC_COMMON + (["kHmin"] if FCversion == "4.1" else ["kRedMax"])
        missing = [c for c in required if c not in tab.columns]
        if missing:
            raise ValueError(f"'speciesTable' missing required column(s) for ForClim {FCversion}: "
                             f"{', '.join(missing)}. See data/Species_paramTable_template.csv.")
        if len(tab) == 0:
            raise ValueError("'speciesTable' has no rows (no species provided).")
        return tab[required].astype(str).reset_index(drop=True)

    # Option B: from a species xml template
    if pathSpecTemp is None and nameSpecTemp is None:
        tmpl = data_file("Species_template_4.1.xml") if FCversion == "4.1" else data_file("Species_template.xml")
    else:
        tmpl = os.path.join(pathSpecTemp or "", nameSpecTemp or "")
    tree = etree.parse(tmpl)
    species_nodes = tree.findall(".//species")
    tags = [ch.tag for ch in species_nodes[0]]
    data = {t: [sp.findtext(t) for sp in species_nodes] for t in tags}
    return pd.DataFrame(data)


def create_speciesxml(outPathXml: str, controlFileSpecies: pd.DataFrame, FCversion="4.0.1",
                      nameSpecFile="Species_ForClim_v401.xml") -> None:
    """Write the species xml from a species control table."""
    df = controlFileSpecies.reset_index(drop=True)
    doc = etree.Element("speciesData")
    _sub(doc, "version", FCversion)
    order = _SPEC_COMMON.copy()
    ins = "kHmin" if FCversion == "4.1" else "kRedMax"
    order.insert(order.index("kImmT") + 1, ins)   # kImmT, (kHmin|kRedMax), kWD
    for _, row in df.iterrows():
        sp = etree.SubElement(doc, "species")
        for tag in order:
            if tag in df.columns:
                _sub(sp, tag, row[tag])
    _write(doc, os.path.join(outPathXml, nameSpecFile))
    print("species.xml created successfully!")


# --------------------------------------------------------------------------- #
# STATES (individual-based, from inventory)
# --------------------------------------------------------------------------- #
def make_statectrl_inv(kForestArea, data: pd.DataFrame, kSimArea=10, kPatchSize=500,
                       seed=1, FCversion="4.0.1") -> pd.DataFrame:
    """Build the state control table from inventory data (species, dbh, h)."""
    kRunId = round(kSimArea * 10000 / kPatchSize)
    noInvSplits = round(kForestArea / kPatchSize)
    noRep = round(kRunId / noInvSplits)

    datatemp = pd.concat([data] * max(noRep, 1), ignore_index=True)
    datatemp["rowId"] = np.arange(1, len(datatemp) + 1)
    samplesize = int(len(datatemp) / kRunId)

    rng = np.random.default_rng(seed)
    remaining = datatemp.copy()
    chunks = []
    for i in range(1, kRunId + 1):
        take = min(samplesize, len(remaining))
        idx = rng.choice(remaining.index.to_numpy(), size=take, replace=False)
        s = remaining.loc[idx].copy()
        s["patchNumber.init"] = i
        chunks.append(s)
        remaining = remaining.drop(index=idx)
    dataInit = pd.concat(chunks, ignore_index=True) if chunks else datatemp.iloc[0:0].copy()
    if len(remaining) > 0:
        remaining = remaining.copy()
        remaining["patchNumber.init"] = rng.integers(1, kRunId + 1, size=len(remaining))
        dataInit = pd.concat([dataInit, remaining], ignore_index=True)

    if len(dataInit) / kSimArea < 150:
        import warnings
        warnings.warn("Less than 150 trees per hectare; Weibull stand-index estimation may be unreliable.")

    # map Latin species -> ForClim id via the bundled species template
    tmpl = data_file("Species_template_4.1.xml") if FCversion == "4.1" else data_file("Species_template.xml")
    tree = etree.parse(tmpl)
    speciesFC = pd.DataFrame({
        "kName": [n.text for n in tree.findall(".//kName")],
        "kSName": [n.text for n in tree.findall(".//kSName")],
        "kID": [n.text for n in tree.findall(".//kID")],
    })
    actual = set(dataInit["species"].unique())
    speciesList = speciesFC[speciesFC["kName"].isin(actual)]
    if len(actual) != len(speciesList):
        import warnings
        warnings.warn("Inventoried species not all simulated by ForClim; check spelling / make_speciesctrl().")

    out = dataInit.rename(columns={"species": "kName"}).merge(speciesList, on="kName", how="left")
    out = out.rename(columns={"kName": "Species", "kID": "speciesID", "dbh": "DBH", "h": "HeightObs"})
    out["SlowGrowYrs"] = 0
    out["Height"] = 0
    return out[["Species", "speciesID", "kSName", "DBH", "HeightObs", "Height",
                "SlowGrowYrs", "patchNumber.init"]].reset_index(drop=True)


def create_statesxml_ibm(outPathXml: str, controlFileStates: pd.DataFrame,
                         outNameXml="States.xml", heightObs=False, FCversion="4.0.1",
                         runId=200) -> None:
    """Write an individual-based state xml (one tree per cohort)."""
    cf = controlFileStates
    doc = etree.Element("plantState")
    _sub(doc, "version", FCversion)
    for k in range(runId):                                   # patches 0..runId-1
        patch = cf[cf["patchNumber.init"] == k + 1]
        mr = etree.SubElement(doc, "modelRun", runID=str(k))
        _sub(mr, "LAI", 0)
        for sp_name in patch["Species"].dropna().unique():
            sp_rows = cf[cf["Species"] == sp_name]
            sp_id = sp_rows["speciesID"].dropna().iloc[0] if len(sp_rows) else ""
            sp_el = etree.SubElement(mr, "species", speciesID=str(sp_id), speciesName=str(sp_name))
            trees = patch[patch["Species"] == sp_name]
            for _, tr in trees.iterrows():
                ch = etree.SubElement(sp_el, "cohort")
                _sub(ch, "D", tr["DBH"])
                _sub(ch, "H", round(tr["HeightObs"], 2) if heightObs else tr["Height"])
                _sub(ch, "Trs", 1)
                _sub(ch, "SGr", tr["SlowGrowYrs"])
    _write(doc, os.path.join(outPathXml, outNameXml))
    print("States.xml created successfully!")


# --------------------------------------------------------------------------- #
# WEATHER
# --------------------------------------------------------------------------- #
def create_weatherxml(df: pd.DataFrame, year_ini: int, year_last: int, ny: int,
                      outPathXml: str, filename: str, initTime: int, FCversion="4.1",
                      RS="False") -> None:
    """Write the weather timeseries xml (month 0 = previous year's December).

    ``df`` needs columns Year, Month, prcp, temp. With ``RS='True'`` the first ``ny``
    years are resampled to build a spin-up before ``year_ini``.
    """
    df = df.copy()
    if RS == "True":
        init = df[(df["Year"] >= year_ini) & (df["Year"] < year_ini + ny)]
        rng = np.random.default_rng(1)
        resampled = []
        for m in range(1, 13):
            md = init[init["Month"] == m]
            samp = md.sample(n=ny, replace=True, random_state=rng.integers(1e9)).copy()
            samp["Year"] = np.arange(year_ini - ny, year_ini)
            resampled.append(samp)
        df = pd.concat(resampled + [df], ignore_index=True)

    ind = np.arange(year_ini, year_last + 1, ny)
    df["thirty"] = np.searchsorted(ind, df["Year"], side="right")
    df_mt = (df.groupby(["thirty", "Month"], as_index=False)["temp"].mean()
               .rename(columns={"temp": "mT"}))

    def mt_for(thirty, month):
        sel = df_mt[(df_mt["thirty"] == thirty) & (df_mt["Month"] == month)]
        return round(float(sel["mT"].iloc[0]), 2) if len(sel) else np.nan

    doc = etree.Element("weatherData")
    _sub(doc, "version", FCversion)
    for y in range(year_ini, year_last + 1):
        ys = df[df["Year"] == y]
        if len(ys) != 12:
            continue
        yel = etree.SubElement(doc, "year", id=str(y))
        prev_dec = df[(df["Year"] == y - 1) & (df["Month"] == 12)]
        dec0 = prev_dec if len(prev_dec) == 1 else ys[ys["Month"] == 12]
        dec0 = dec0.iloc[0]
        m0 = etree.SubElement(yel, "month", id="0", temp=repr(float(dec0["temp"])),
                              prec=repr(float(dec0["prcp"])), mT=_fmt(mt_for(dec0["thirty"], 12)))
        for m in range(1, 13):
            row = ys[ys["Month"] == m].iloc[0]
            etree.SubElement(yel, "month", id=str(m), temp=repr(float(row["temp"])),
                             prec=repr(float(row["prcp"])), mT=_fmt(mt_for(row["thirty"], m)))
    _write(doc, os.path.join(outPathXml, filename))
    print("weather xml created successfully!")
