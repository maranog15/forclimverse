"""forclimeth - Python port of the forclimeth R package.

Build ForClim 4.1 (drought-memory) inputs, run the model (bundled win/macOS/linux
binaries), read its SQLite/.DAT outputs, and plot results. Author: Gina Marano.
"""
from ._assets import bundled_forclim_dir, data_file
from .utils import create_outpath, packages_needed, round_df, remove_nan, read_aggregated
from .run import run_forclim, run_forclim_parallel
from .readio import (read_forclimdb, read_weather, read_forclimdat,
                     get_species_results, get_standclimate_results)
from .prepare import prep_sd
from .prepare_db import (prepare_db, prepare_db_basnpatch, prepare_db_szdist,
                         prepare_db_szdistpatch, prepare_db_var)
from .calc import calc_kBS, calc_kPatchSize, calc_kSlAsp, mT
from .weathercalc import forclim_WB, calc_siteWeather
from .xmlgen import (make_setupctrl, create_setupxml, make_sitectrl, create_sitexml,
                     make_speciesctrl, create_speciesxml, make_statectrl_inv,
                     create_statesxml_ibm, create_weatherxml)
from .xml_management import (make_mngtctrl, create_mngtxml, make_mngtphasectrl,
                             create_mngtphasexml)
from .xml_climate import make_ccctrl, create_ccxml, create_kbsxml
from .plotting import (forclim_speciescol_lookup, forclim_species_palette, waldres_cols_pie,
                       my_cols_pie, plot_species_area, plot_dbh_distribution)
from .project import setup_forclim_project, download_forclim

__version__ = "1.2.0"
__author__ = "Gina Marano"

__all__ = [
    "bundled_forclim_dir", "data_file",
    "create_outpath", "packages_needed", "round_df", "remove_nan", "read_aggregated",
    "run_forclim", "run_forclim_parallel",
    "read_forclimdb", "read_weather", "read_forclimdat",
    "get_species_results", "get_standclimate_results",
    "prep_sd", "prepare_db", "prepare_db_basnpatch", "prepare_db_szdist",
    "prepare_db_szdistpatch", "prepare_db_var",
    "calc_kBS", "calc_kPatchSize", "calc_kSlAsp", "mT", "forclim_WB", "calc_siteWeather",
    "make_setupctrl", "create_setupxml", "make_sitectrl", "create_sitexml",
    "make_speciesctrl", "create_speciesxml", "make_statectrl_inv", "create_statesxml_ibm",
    "create_weatherxml",
    "make_mngtctrl", "create_mngtxml", "make_mngtphasectrl", "create_mngtphasexml",
    "make_ccctrl", "create_ccxml", "create_kbsxml",
    "forclim_speciescol_lookup", "forclim_species_palette", "waldres_cols_pie", "my_cols_pie",
    "plot_species_area", "plot_dbh_distribution",
    "setup_forclim_project", "download_forclim",
]
