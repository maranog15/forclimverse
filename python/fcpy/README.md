# forclimeth (Python)

Python port of the **forclimeth** R package. It builds ForClim 4.1
input XMLs, runs the model, reads its SQLite cohort database and `.DAT` text outputs,
and plots results. The win/macOS/linux ForClim binaries are **bundled** in the wheel,
so it is self-contained.

Author: **Gina Marano**.

## Install
```bash
pip install forclimeth-1.2.0-py3-none-any.whl      # or: pip install .
```

## Quick start
```python
import forclimeth as fc

# 1) get a runnable ForClim project (short, space-free path on Windows)
root = fc.setup_forclim_project(r"C:/fc_run")      # -> C:/fc_run/ForClim

# 2) run a simulation, then read + plot
fc.run_forclim(rootFolder=root, fcSetup="ForClimSetup_dry-submontane_modvar_12.xml")
results = f"{root}/Results"
fc.plot_species_area(results, var="BA")
fc.plot_dbh_distribution(results)                  # default = last year
```

See `spruce_dieback_mini_project.py` for the full inventory→run→mortality workflow.
"""
