"""Management XML generators. Port of atManagementXml.R (make_mngtctrl,
create_mngtxml, make_mngtphasectrl, create_mngtphasexml)."""
from __future__ import annotations
import os

import pandas as pd
from lxml import etree

from ._assets import data_file
from .xmlgen import _sub, _write

__all__ = ["make_mngtctrl", "create_mngtxml", "make_mngtphasectrl", "create_mngtphasexml"]


def make_mngtctrl(fileName="Management_dry-submontane.xml", IDph="00", kStart=1000, kEnd=2000,
                  kCycleLength=30, IDop="00", kType="08", kCycleYear=0,
                  nameSpList="Phase_allCanBeHarvested.xml", pathSpList="../../Data/Management/",
                  nameOp="harvests.xml", pathOp="../../Data/Management/", kIntensity="1.0",
                  kb=2.5, kTargetDBH=60, kShelterDens=1.0, kArea=14, kMinH=1500, kMaxH=4500,
                  kResBA=50, kq=1.3, kClassWidth=4, kVolLim=7) -> dict:
    """Build the management control dict for :func:`create_mngtxml`."""
    return dict(fileName=fileName, IDph=IDph, kStart=kStart, kEnd=kEnd, kCycleLength=kCycleLength,
                IDop=IDop, kType=kType, kCycleYear=kCycleYear, nameSpList=nameSpList,
                pathSpList=pathSpList, nameOp=nameOp, pathOp=pathOp, kIntensity=kIntensity, kb=kb,
                kArea=kArea, kTargetDBH=kTargetDBH, kShelterDens=kShelterDens, kMinH=kMinH,
                kMaxH=kMaxH, kResBA=kResBA, kq=kq, kClassWidth=kClassWidth, kVolLim=kVolLim)


def _ktype(harvest, idc, name, **fields):
    kt = etree.SubElement(harvest, "kType")
    _sub(kt, "ID", idc); _sub(kt, "name", name)
    for tag, val in fields.items():
        _sub(kt, tag, val)


def create_mngtxml(outPathXml: str, contolFileMngt) -> None:
    """Write the management xml (operations phase + full harvest technique catalog)."""
    rows = [contolFileMngt] if isinstance(contolFileMngt, dict) else list(contolFileMngt)
    for c in rows:
        doc = etree.Element("managementData")
        ops = etree.SubElement(doc, "operations")
        phase = etree.SubElement(ops, "phase")
        _sub(phase, "ID", c["IDph"]); _sub(phase, "kStart", c["kStart"])
        _sub(phase, "kEnd", c["kEnd"]); _sub(phase, "kCycleLength", c["kCycleLength"])
        op = etree.SubElement(phase, "operation")
        _sub(op, "ID", c["IDop"]); _sub(op, "kType", c["kType"]); _sub(op, "kCycleYear", c["kCycleYear"])
        sl = etree.SubElement(op, "speciesList")
        _sub(sl, "name", c["nameSpList"]); _sub(sl, "path", c["pathSpList"])
        opp = etree.SubElement(op, "operationParameters")
        _sub(opp, "name", c["nameOp"]); _sub(opp, "path", c["pathOp"])

        h = etree.SubElement(doc, "harvest")
        _ktype(h, "00", "Tending", kIntensity=c["kIntensity"], kb=c["kb"])
        _ktype(h, "01", "ThinningBelow", kIntensity=c["kIntensity"], kb=c["kb"])
        _ktype(h, "02", "ThinningAbove", kIntensity=c["kIntensity"], kb=c["kb"])
        _ktype(h, "03", "Stripfelling", kArea=c["kArea"])
        _ktype(h, "04", "Groupselection", kArea=c["kArea"])
        _ktype(h, "05", "Targetcut", kIntensity=c["kIntensity"], kTargetDBH=c["kTargetDBH"])
        _ktype(h, "06", "Clearcut", kIntensity=c["kIntensity"])
        _ktype(h, "07", "Shelterwood", kIntensity=c["kIntensity"], kShelterDens=c["kShelterDens"],
               kMinH=c["kMinH"], kMaxH=c["kMaxH"])
        _ktype(h, "08", "Plenter", kResBA=c["kResBA"], kq=c["kq"], kTargetDBH=c["kTargetDBH"],
               kClassWidth=c["kClassWidth"])
        _ktype(h, "09", "Removals"); _ktype(h, "10", "RDC"); _ktype(h, "11", "ADC")
        _ktype(h, "12", "ZTree"); _ktype(h, "13", "KT13"); _ktype(h, "14", "KT14")
        _ktype(h, "15", "MFPlenter", kVolLim=c["kVolLim"], kIntensity=c["kIntensity"],
               kTargetDBH=c["kTargetDBH"])
        _write(doc, os.path.join(outPathXml, c["fileName"]))
        print("management.xml created successfully!")


def make_mngtphasectrl(pathPhaseTemp=None, namePhaseTemp=None) -> pd.DataFrame:
    """Read a harvest-phase template (which species may be harvested) into a table."""
    tmpl = data_file("Phase_allCanBeHarvested.xml") if (pathPhaseTemp is None and namePhaseTemp is None) \
        else os.path.join(pathPhaseTemp or "", namePhaseTemp or "")
    tree = etree.parse(tmpl)
    nodes = tree.findall(".//harvestSpecies")
    tags = [ch.tag for ch in nodes[0]]
    return pd.DataFrame({t: [n.findtext(t) for n in nodes] for t in tags})


def create_mngtphasexml(outPathXml: str, controlFilePhase: pd.DataFrame, FCversion="4.0.1",
                        namePhaseFile: str = "Phase.xml") -> None:
    """Write the harvest-phase xml (list of species that may be harvested)."""
    doc = etree.Element("harvestSpeciesData")
    for _, row in controlFilePhase.iterrows():
        sp = etree.SubElement(doc, "harvestSpecies")
        _sub(sp, "kID", row["kID"])
    _write(doc, os.path.join(outPathXml, namePhaseFile))
    print("phase.xml created successfully!")
