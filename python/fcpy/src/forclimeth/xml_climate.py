"""Climate-change and distributed-kBS (SoilBucket) XML generators.
Port of atClimateChangeXml.R and atCreatekBSXml.R."""
from __future__ import annotations
import os

import pandas as pd
from lxml import etree

from .xmlgen import _sub, _write

__all__ = ["make_ccctrl", "create_ccxml", "create_kbsxml"]

_CC_TAGS = ["CC_start", "CC_end", "CC_mTsp", "CC_mTs", "CC_mTf", "CC_mTw",
            "CC_mPsp", "CC_mPs", "CC_mPf", "CC_mPw", "CC_sdTsp", "CC_sdTs", "CC_sdTf", "CC_sdTw",
            "CC_sdPsp", "CC_sdPs", "CC_sdPf", "CC_sdPw", "CC_rTPsp", "CC_rTPs", "CC_rTPf", "CC_rTPw"]


def make_ccctrl(SiteName="dry-submontane", nameClimPar="Scenario_current.xml", version="4.0.1",
                phase=1, CC_start=0, CC_end=0, CC_mTsp=0.0, CC_mTs=0.0, CC_mTf=0.0, CC_mTw=0.0,
                CC_mPsp=1.0, CC_mPs=1.0, CC_mPf=1.0, CC_mPw=1.0, CC_sdTsp=0.0, CC_sdTs=0.0,
                CC_sdTf=0.0, CC_sdTw=0.0, CC_sdPsp=1.0, CC_sdPs=1.0, CC_sdPf=1.0, CC_sdPw=1.0,
                CC_rTPsp=0.0, CC_rTPs=0.0, CC_rTPf=0.0, CC_rTPw=0.0) -> pd.DataFrame:
    """Build the climate-change control table for :func:`create_ccxml`.

    Pass a list per argument (with ``phase`` = number of sub-phases) to define
    several sub-phases within one climate-change phase.
    """
    vals = dict(CC_start=CC_start, CC_end=CC_end, CC_mTsp=CC_mTsp, CC_mTs=CC_mTs, CC_mTf=CC_mTf,
                CC_mTw=CC_mTw, CC_mPsp=CC_mPsp, CC_mPs=CC_mPs, CC_mPf=CC_mPf, CC_mPw=CC_mPw,
                CC_sdTsp=CC_sdTsp, CC_sdTs=CC_sdTs, CC_sdTf=CC_sdTf, CC_sdTw=CC_sdTw,
                CC_sdPsp=CC_sdPsp, CC_sdPs=CC_sdPs, CC_sdPf=CC_sdPf, CC_sdPw=CC_sdPw,
                CC_rTPsp=CC_rTPsp, CC_rTPs=CC_rTPs, CC_rTPf=CC_rTPf, CC_rTPw=CC_rTPw)
    df = pd.DataFrame(vals, index=range(phase)) if any(not isinstance(v, (list, tuple)) for v in vals.values()) \
        else pd.DataFrame(vals)
    df.insert(0, "phase", range(1, phase + 1))
    df.insert(0, "version", version)
    df.insert(0, "nameClimPar", nameClimPar)
    df.insert(0, "SiteName", SiteName)
    return df


def create_ccxml(outPathXml: str, controlFileCc: pd.DataFrame) -> None:
    """Write the climate-change xml (one <climate> block per sub-phase)."""
    doc = etree.Element("climateData")
    _sub(doc, "version", controlFileCc["version"].iloc[0])
    for _, row in controlFileCc.iterrows():
        cl = etree.SubElement(doc, "climate")
        for tag in _CC_TAGS:
            _sub(cl, tag, row[tag])
    _write(doc, os.path.join(outPathXml, controlFileCc["nameClimPar"].iloc[0]))
    print("climateChange.xml created successfully!")


def create_kbsxml(df: pd.DataFrame, filepath: str, filename: str) -> None:
    """Write a distributed SoilBucket xml (one <modelRun> per patch).

    ``df`` needs columns ``patch``, ``kBSmean``, ``kBSsd`` (kBSmax/kBSmin are set
    to kBSmean, mirroring the R implementation).
    """
    doc = etree.Element("SoilBucket")
    _sub(doc, "version", "4.0.1")
    for _, row in df.drop_duplicates(subset="patch").iterrows():
        mr = etree.SubElement(doc, "modelRun", runID=str(int(row["patch"]) - 1))
        _sub(mr, "kBSmax", row["kBSmean"]); _sub(mr, "kBSmin", row["kBSmean"])
        _sub(mr, "kBSmean", row["kBSmean"]); _sub(mr, "kBSsd", row["kBSsd"])
    _write(doc, os.path.join(filepath, filename))
    print("SoilBucket.xml created successfully!")
