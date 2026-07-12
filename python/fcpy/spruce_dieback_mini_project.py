#####################################################################
## Mini Project Spruce dieback in dry submontane site  (Python port)
## Authors: Gina Marano
## Full workflow with the forclimeth Python package.
#####################################################################
import os
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import pandas as pd
import forclimeth as fc

# ---- technical settings -------------------------------------------------
WORKDIR = os.path.join(os.environ.get("USERPROFILE", os.path.expanduser("~")), "fcpy_run")
pathFigs = os.path.join(WORKDIR, "figures")
os.makedirs(pathFigs, exist_ok=True)

# ---- simulation settings ------------------------------------------------
kLat, kSlAsp = 46.5, 0
patchSize, kSimArea = 500, 10
forestArea = 10 * 10000
DBHmin = 7
timeStart, timeEnd = 2000, 2023
nameRes = "v4.1"
site = "dry-submontane"
simName = f"{site}_modvar_12"

# ---- get a runnable ForClim project (short, space-free path) ------------
root = fc.setup_forclim_project(WORKDIR)                 # -> WORKDIR/ForClim

# ---- CREATE weather.xml (spin-up) ---------------------------------------
df_weather = pd.read_csv(fc.data_file("df_wts.csv"))
pathWeather = os.path.join(root, "Data", "Weather")
fc.create_outpath(pathWeather)
fc.create_weatherxml(df=df_weather, year_ini=timeStart - 50, year_last=2023, ny=30,
                     initTime=timeStart, RS="False", FCversion="4.1",
                     outPathXml=pathWeather, filename=f"{site}_weather.xml")

# ---- ESTIMATE kBS (Wessolek) --------------------------------------------
df_soil = pd.read_csv(fc.data_file("df_soil.csv"))
kbs = fc.calc_kBS(df_soil, mode=2, FCversion="4.1")
kBSmean = float(kbs["kBSmean"].iloc[0])
kBSmin = 0.75 * kBSmean
print("kBSmean", round(kBSmean, 3), "kBSmin", round(kBSmin, 3))

# ---- INVENTORY -> states control ----------------------------------------
df_inventory = pd.read_csv(fc.data_file("df_inventory.csv"))
ctrlStates = fc.make_statectrl_inv(kForestArea=forestArea, kSimArea=kSimArea,
                                   kPatchSize=patchSize, seed=1, data=df_inventory,
                                   FCversion="4.1")
kRunId = int(ctrlStates["patchNumber.init"].max())
print("kRunId", kRunId, "trees", len(ctrlStates))

# ---- CREATE inputs ------------------------------------------------------
pathSpecies = os.path.join(root, "Data", "Species"); fc.create_outpath(pathSpecies)
species_DF = fc.make_speciesctrl(FCversion="4.1")
fc.create_speciesxml(outPathXml=pathSpecies, controlFileSpecies=species_DF,
                     FCversion="4.1", nameSpecFile=f"Species_ForClim_{nameRes}.xml")

pathSite = os.path.join(root, "Data", "Sites"); fc.create_outpath(pathSite)
site_DF = fc.make_sitectrl(nameSitePar=f"Site_{site}_v4.1.xml", kLat=kLat, kBSmin=kBSmin,
                           kBSmean=kBSmean, kSlAsp=kSlAsp, kEstP=0.04, FCversion="4.1")
fc.create_sitexml(outPathXml=pathSite, controlFileSite=site_DF, FCversion="4.1")

pathStates = os.path.join(root, "Data", "States"); fc.create_outpath(pathStates)
fc.create_statesxml_ibm(outPathXml=pathStates, controlFileStates=ctrlStates,
                        outNameXml="States_dry-submontane.xml", runId=kRunId, FCversion="4.1")

setup_DF = fc.make_setupctrl(
    nameSitePar=f"Site_{site}_v4.1.xml", pathSitePar="../../Data/Sites/",
    nameSpecPar=f"Species_ForClim_{nameRes}.xml", pathSpecPar="../../Data/Species/",
    modelVar="12", isStateIn="True", nameStates="States_dry-submontane.xml",
    pathStates="../../Data/States/", nameResults=site,
    pathResults=f"../../Results/{site}/", simName=simName,
    initTime=timeStart, endTime=timeEnd, startOutput=timeStart, isWeather="True",
    nameWeatherPar=f"{site}_weather.xml", pathWeatherPar="../../Data/Weather/",
    runNumber=kRunId, cohortOut="True", cohortsSQLiteOut="True", RS="True",
    actualSpec="02", FCversion="4.1")
fc.create_setupxml(outPathXml=root, controlFileSetup=setup_DF, FCversion="4.1")

# ---- RUN ----------------------------------------------------------------
import shutil
shutil.rmtree(os.path.join(root, "Results"), ignore_errors=True)
fc.run_forclim(rootFolder=root, fcExe="ForClim",
               fcSetup=f"ForClimSetup_{simName}.xml", takeRunTime=True)

# ---- READ ---------------------------------------------------------------
pathResults = os.path.join(root, "Results")
cols = ("id, cohortID, year, run, species, speciesid, diameter, trees, dinc, height, "
        "stembiomass, brbiomass, folbiomass, volume")
alive = fc.read_forclimdb(pathResults, f"SELECT {cols} FROM cohorts WHERE diameter >= {DBHmin}",
                          scNameNeeded=simName)
dead = fc.read_forclimdb(pathResults, f"SELECT * FROM deadTrees WHERE diameter >= {DBHmin}",
                         scNameNeeded=simName)
print("alive rows", len(alive), "| dead rows", len(dead))

results_ha = fc.prep_sd(alive, dead, kPatchSize=patchSize, runN=kRunId, calipTh=DBHmin)
print("results.ha rows", len(results_ha),
      "years", int(results_ha.Year.min()), "-", int(results_ha.Year.max()))

# ---- PLOT ---------------------------------------------------------------
fig, ax = plt.subplots(figsize=(8, 5))
ax.fill_between(results_ha["Year"], results_ha["TreeMort.percent"], color="#228B22")
ax.set_title("Dry submontane site"); ax.set_ylabel("Tree mortality rate [%/y]"); ax.set_xlabel("Year")
fig.savefig(os.path.join(pathFigs, "TreeMortalityRate.png"), dpi=130, bbox_inches="tight")

fig, ax = plt.subplots(figsize=(8, 5))
ax.fill_between(results_ha["Year"], results_ha["BasalArea.m2.ha"], color="#228B22")
ax.set_ylim(0, 60); ax.set_title("Dry submontane site"); ax.set_ylabel("Basal area [m2/ha]"); ax.set_xlabel("Year")
fig.savefig(os.path.join(pathFigs, "BasalArea.png"), dpi=130, bbox_inches="tight")

ax = fc.plot_dbh_distribution(pathResults)              # default = last year
ax.figure.savefig(os.path.join(pathFigs, "dbh_distribution_lastyear.png"), dpi=130, bbox_inches="tight")

print("figures:", os.listdir(pathFigs))
print("=== PYTHON MINI-PROJECT DONE ===")
