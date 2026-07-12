"""Fast unit tests for the forclimeth Python package (no full ForClim run)."""
import os
import pandas as pd
import pytest
from lxml import etree

import forclimeth as fc


def test_imports_and_binaries():
    assert len(fc.__all__) == 50
    d = fc.bundled_forclim_dir()
    assert os.path.exists(os.path.join(d, "publish", "win", "ForClim.exe"))
    assert os.path.exists(os.path.join(d, "publish", "macos", "ForClim"))
    assert os.path.exists(os.path.join(d, "publish", "linux", "ForClim"))


def test_calc_functions():
    assert fc.calc_kSlAsp(45, 360) == -2.0
    ps = fc.calc_kPatchSize(1, 200)
    assert 400 <= ps <= 1000
    df_soil = pd.read_csv(fc.data_file("df_soil.csv"))
    k = fc.calc_kBS(df_soil, mode=2, FCversion="4.1")
    assert abs(float(k["kBSmean"].iloc[0]) - 10.6836) < 0.01   # parity with R


def test_species_palette_and_ctrl():
    pal = fc.forclim_species_palette("kName")
    assert pal["Picea abies"].upper() == "#006400"
    sp = fc.make_speciesctrl(FCversion="4.1")
    assert {"kID", "kName", "kSName", "kHmin"}.issubset(sp.columns)
    assert len(sp) >= 30


def test_setup_xml_roundtrip(tmp_path):
    ctrl = fc.make_setupctrl(initTime=2000, endTime=2023, FCversion="4.1",
                             isWeather="True", simName="unit_test", RS="False")
    fc.create_setupxml(str(tmp_path), ctrl, FCversion="4.1")
    f = tmp_path / "ForClimSetup_unit_test.xml"
    assert f.exists()
    root = etree.parse(str(f)).getroot()
    assert root.findtext(".//weatherParam/isWeatherInput") == "True"
    assert root.findtext(".//simulation/RS") == "True"          # RS forced to True
    assert len(root.findall(".//actualSpecies")) == 30


def test_site_xml_has_kbs_for_41(tmp_path):
    site = fc.make_sitectrl(nameSitePar="Site_x.xml", FCversion="4.1", kBSmin=8, kBSmean=11)
    fc.create_sitexml(str(tmp_path), site, FCversion="4.1")
    root = etree.parse(str(tmp_path / "Site_x.xml")).getroot()
    assert root.findtext(".//water/kBSmin") == "8"
    assert root.findtext(".//water/kBSmean") == "11"
    assert len(root.findall(".//weather")) == 13


def test_management_and_climate_xml(tmp_path):
    m = fc.make_mngtctrl(fileName="Mgmt.xml", kType="08")
    fc.create_mngtxml(str(tmp_path), m)
    root = etree.parse(str(tmp_path / "Mgmt.xml")).getroot()
    assert len(root.findall(".//harvest/kType")) == 16          # techniques 00..15
    assert root.findtext(".//operations/phase/operation/kType") == "08"

    cc = fc.make_ccctrl(nameClimPar="CC.xml", version="4.1", phase=1, CC_start=2020, CC_end=2050)
    fc.create_ccxml(str(tmp_path), cc)
    r2 = etree.parse(str(tmp_path / "CC.xml")).getroot()
    assert r2.findtext(".//climate/CC_start") == "2020"


def test_prepare_db_and_wb():
    import numpy as np
    coh = pd.DataFrame({
        "scenario": "s", "year": [2000] * 4, "run": [1, 1, 2, 2], "species": "PAbi",
        "diameter": [20.0, 40.0, 30.0, 50.0], "trees": [1, 1, 1, 1],
        "brbiomass": 10.0, "folbiomass": 5.0, "stembiomass": 100.0,
        "biomass": 115.0, "LAI": 3.0, "dinc": 0.2, "height": [1500, 2500, 2000, 3000],
    })
    out = fc.prepare_db(coh, kPatchSize=500, runN=2)
    assert "BasalArea.m2.ha" in out.columns and out["StemNumber.ha"].iloc[0] > 0

    # forclim_WB: constant climate -> finite drought index in [0,1]
    mT = pd.DataFrame([[15.0] * 12] * 3)
    prcp = pd.DataFrame([[5.0] * 12] * 3)
    wb = fc.forclim_WB(2000, 2002, mT, prcp, kBS=12, kLat=46.5, kSlAsp=0, mode="Seasonal")
    assert wb.shape[0] == 3 and float(wb.iloc[0, 0]) == float(wb.iloc[0, 0])  # not NaN


def test_read_forclimdat(tmp_path):
    content = (
        "================================\n"
        " Stand results: Mean values\n"
        "================================\n"
        "\n"
        "    Time   mTotBiom   mTotBA\n"
        "   [yrs]   [t/ha]     [m^2/ha]\n"
        "  2000.0   316.5      46.0\n"
        "  2001.0   315.0      45.9\n"
    )
    p = tmp_path / "Mean.DAT"
    p.write_text(content)
    d = fc.read_forclimdat(str(p))
    assert list(d.columns) == ["Time", "mTotBiom", "mTotBA"]
    assert len(d) == 2
    assert d["mTotBA"].iloc[0] == 46.0
