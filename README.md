# ForClim-verse development and manuscript working plan

## Overview

This repository supports the joint development of **ForClim-verse**, a set of interoperable R and Python tools for preparing, running, and analysing simulations with the ForClim forest gap model.

The current collaboration focuses on:

1. consolidating and updating the R package;
2. developing the corresponding Python package;
3. integrating workflows and example data for Switzerland and Chile;
4. testing the packages across both case studies;
5. preparing a manuscript for submission to *Methods in Ecology and Evolution*.

The provisional manuscript title is:

> **ForClim-verse: An interoperable R and Python toolbox for parameterising, running and analysing the ForClim forest gap model**

---

## Repository structure

The main folders relevant to this collaboration are:

```text
forclimverse/
├── R/
│   ├── Rfunctions_Chile/
│   └── forclimeth
├── Python/
│   └── fcpy
└── MEcolEvol_overleaf/
    └── main.tex
```

### Chile-specific contributions

Alvaro and José are invited to contribute the functions, workflows, and example data required for the Chilean case study in:

```text
forclimverse/R/Rfunctions_Chile/
```

This folder should contain the material needed to demonstrate how data for simulations can be prepared and applied for a set of case studies in Nothern and Southern Hemisphere, namely Switzerland and Chile, including:

* functions for preparing species information;
* functions for preparing site information;
* functions for preparing weather information;
* functions for creating or modifying ForClim input files;
* example species parameter files;
* example site files;
* example climate or weather data, where these can be shared;
* scripts documenting the complete data-preparation workflow;
* short explanations of the required variables, units, and assumptions.

Where data cannot be shared openly, we could provide:

* a small anonymised or synthetic example dataset;
* a description of the original data source;
* instructions explaining how the input data were transformed;
* information on any restrictions affecting redistribution.

---

## Responsibilities

### Gina

Gina will coordinate the overall package development and manuscript preparation.

Her main tasks are:

1. update and harmonize the existing R functions;
2. integrate the Chilean functions into the R package structure;
3. update and rebuild the R package;
4. update and rebuild the Python package;
5. ensure that the R and Python workflows are interoperable and conceptually aligned;
6. prepare package documentation and examples;
7. distribute updated package versions to Alvaro and José;
8. coordinate parallel testing;
9. lead the preparation of the manuscript;
10. maintain the manuscript draft in:

```text
forclimverse/MEcolEvol_overleaf/
```

### Alvaro and José

Alvaro and José will lead the preparation of the Chilean case-study material.

Their main tasks are:

1. add the existing Chile-specific functions to:

   ```text
   forclimverse/R/Rfunctions_Chile/
   ```

2. provide example workflows for preparing:

   * species parameters;
   * site information;
   * climate or weather inputs;
   * other input files required by ForClim;

3. provide representative Chilean examples that can be included in the package documentation and manuscript;

4. document:

   * input variables;
   * units;
   * data transformations;
   * parameter sources;
   * assumptions;
   * site-selection criteria;

5. test the updated R and Python packages on the Chilean examples;

6. report errors, missing functionality, inconsistencies, or unclear documentation;

7. contribute to the manuscript sections describing:

   * the Chilean study system;
   * species parameterisation;
   * site and climate-data preparation;
   * the Chilean simulation experiment;
   * interpretation of the Chilean results.

---

## Proposed workflow

### Phase 1: Collect and organise the Chilean material

Alvaro and José upload the existing Chile-specific functions and example material to:

```text
forclimverse/R/Rfunctions_Chile/
```

Each function should ideally include (but hey, these are just ideas!!)

```r
# Function purpose
# Required inputs
# Returned outputs
# Units
# Dependencies
# Author
# Date or version
# Short usage example
```

Scripts should be organised according to their role, for example:

```text
Rfunctions_Chile/
├── species/
├── sites/
├── climate/
├── input_generation/
├── output_processing/
├── examples/
└── README_Chile.md
```

Suggested filenames include:

```text
prepare_chile_species.R
prepare_chile_sites.R
prepare_chile_climate.R
create_chile_forclim_inputs.R
run_chile_example.R
analyse_chile_outputs.R
```

The exact structure can be adjusted as the material is consolidated.

---

### Phase 2: Package updating and harmonisation

Gina will review and harmonise the contributed functions with the broader ForClim-verse architecture.

This will include:

* standardising function names;
* standardising arguments and outputs;
* checking units and variable names;
* removing duplicated code;
* adding input validation;
* improving error messages;
* adding documentation;
* adding examples;
* aligning the R and Python interfaces;
* integrating the Swiss and Chilean workflows;
* rebuilding both packages.

Where possible, equivalent operations should use similar names in R and Python.

For example:

```text
R:      create_species_file()
Python: create_species_file()
```

or:

```text
R:      prepare_site_data()
Python: prepare_site_data()
```

The aim is not necessarily to make both packages internally identical, but to provide users with comparable workflows and terminology.

---

### Phase 3: Package distribution and parallel testing

Once the updated package versions are available, Gina will share them with Alvaro and José.

Testing will then proceed in parallel.

#### Gina will test

* the Swiss workflow;
* installation from a clean environment for all OS systems;
* R and Python consistency;
* package documentation;
* input-file generation;
* ForClim execution;
* output import and analysis;
* reproducibility of the manuscript examples.

#### Alvaro and José will test

* the Chilean workflow;
* species-data preparation;
* site-data preparation;
* climate-data preparation;
* generated ForClim inputs;
* simulation execution;
* output processing;
* documentation clarity;
* consistency between the package functions and their current workflows.

Issues should be reported through GitHub Issues whenever possible.

Each issue should include:

* a short descriptive title;
* the operating system;
* the R or Python version;
* the package version or Git commit;
* the function or workflow involved;
* the error message;
* a minimal reproducible example, where possible;
* the expected result;
* the observed result.

---

## GitHub collaboration workflow

To avoid overwriting each other’s work, please use separate branches.

Suggested branch names are:

```text
chile-functions
chile-species-data
chile-site-data
chile-examples
r-package-update
python-package-update
manuscript
```

A typical workflow is:

```bash
git checkout main
git pull
git checkout -b chile-functions
```

After making changes:

```bash
git add .
git commit -m "Add Chilean species preparation functions"
git push origin chile-functions
```

A pull request can then be opened for review before merging into `main`.

Please keep commits relatively small and focused. Examples of useful commit messages are:

```text
Add Chilean site-data preparation workflow
Document species parameter units
Add example climate input for Chile
Fix species XML generation
Add validation for missing site variables
Update Chilean output-analysis example
```

Please avoid committing:

* passwords or access tokens;
* confidential data;
* large raw datasets;
* temporary files;
* local package libraries;
* simulation outputs (we can easily generate them!);
* files containing personal or sensitive information.

Large files should NOT be added the repository, but shared via Google Drive.

---

## Example data requirements

The manuscript should include reproducible examples for both Switzerland and Chile.

For each case study, the repository should ideally provide:

### Species information

* species names and codes;
* taxonomic information;
* ecological or physiological parameters required by ForClim;
* parameter sources;
* units;
* data transformations;
* treatment of missing parameters;
* assumptions used when transferring parameters between species or regions.

### Site information

* geographical location;
* elevation;
* slope and aspect, where relevant;
* soil properties;
* water-holding capacity;
* nitrogen or fertility information, where required;
* initial forest structure;
* source and resolution of the site data.

### Climate information

* temperature;
* precipitation;
* climate-data source;
* temporal resolution;
* reference period;
* gap-filling or bias-correction procedures;
* conversion into the format required by ForClim.

### Simulation settings

* simulation period;
* number of replicates;
* initialisation approach;
* management settings, if applicable;
* disturbance settings, if applicable;
* climate scenario;
* output variables;
* random-seed handling.

### Output analysis

The examples should demonstrate how to:

* import ForClim outputs;
* organise simulation replicates;
* summarise stand development;
* calculate forest structural indicators;
* analyse basal area, biomass, abundance, and species composition;
* visualise temporal dynamics;
* compare scenarios or sites;
* assess variability among replicates;
* export processed results.

---

## Manuscript plan

The manuscript draft is currently located in:

```text
forclimverse/MEcolEvol_overleaf/
```

The manuscript will present the R and Python packages together and demonstrate a complete modelling workflow for Switzerland and Chile.

### Proposed manuscript structure

#### 1. Introduction

* role of forest gap models in ecological research;
* challenges associated with preparing model inputs;
* barriers to reproducibility and accessibility;
* need for interoperable R and Python tools;
* objectives of ForClim-verse.

#### 2. Software architecture

* structure of the R package;
* structure of the Python package;
* shared terminology and functionality;
* relationship with the ForClim executable;
* package installation and dependencies;
* reproducibility and version control.

#### 3. Core workflow

* preparation of species parameters;
* preparation of site information;
* preparation of climate inputs;
* generation of ForClim input files;
* execution of individual and batch simulations;
* import and analysis of model outputs;
* visualisation and export.

#### 4. Case study: Switzerland

* study sites;
* species and site information;
* climate preparation;
* simulation design;
* example results.

#### 5. Case study: Chile

* study sites;
* species parameterisation;
* site and climate-data preparation;
* simulation design;
* example results.

#### 6. Cross-language reproducibility

* comparison of equivalent R and Python workflows;
* consistency of generated inputs;
* consistency of processed outputs;
* guidance for users choosing between the two languages.

#### 7. Discussion

* contribution of ForClim-verse;
* benefits for reproducible forest modelling;
* transferability to new regions and species;
* current limitations;
* future developments.

#### 8. Data and code availability

* GitHub repository;
* package releases;
* archived software version;
* example datasets;
* licenses;
* reproducible manuscript workflow.

---

## Expected manuscript figures

Possible figures include:

1. **ForClim-verse workflow**

   * raw ecological data;
   * species and site preparation;
   * input generation;
   * simulation execution;
   * output processing;
   * analysis and visualisation.

2. **R and Python package architecture**

   * shared functions;
   * language-specific components;
   * connection to the ForClim executable.

3. **Swiss and Chilean case-study locations**

   * study sites;
   * climatic or ecological gradients.

4. **Example species parameterisation**

   * source data;
   * parameter transformation;
   * generated model inputs.

5. **Example forest dynamics**

   * basal area;
   * biomass;
   * stem density;
   * species composition;
   * variation among simulation replicates.

6. **Cross-language consistency**

   * comparison of inputs or processed outputs generated with R and Python.

---

## Immediate next steps

### Alvaro and José

* obtain access to the GitHub repository;

* review the existing folder structure;

* upload the current Chile-specific functions to:

  ```text
  forclimverse/R/Rfunctions_Chile/
  ```

* add example species and site information;

* document the source and meaning of each variable;

* identify data that can be made openly available;

* identify data that require synthetic or reduced examples;

* note any functions that still need cleaning or completion.

### Gina

* review the existing R package structure;
* update and harmonise the R functions;
* review the Python package structure;
* implement the equivalent Python functionality;
* integrate the Chilean workflow;
* rebuild both packages;
* prepare installable development versions;
* share the updated packages for parallel testing;
* continue developing the manuscript draft.

### Jointly

* agree on the final Swiss and Chilean examples;
* define the minimum reproducible datasets;
* agree on naming conventions;
* test the full workflows;
* agree on the key manuscript figures;
* identify the main methodological contribution;
* prepare a stable package release to accompany the manuscript.

---

## Working principles

The collaboration will follow the principles below:

* all relevant code should be version controlled;
* workflows should be reproducible from raw or example data;
* functions should be documented;
* units should always be stated;
* assumptions should be made explicit;
* R and Python workflows should use consistent terminology;
* examples should be sufficiently small to run easily;
* confidential data should not be uploaded;
* manuscript analyses should be linked to a fixed software release;
* major decisions should be documented through GitHub Issues or the manuscript notes.

---

## Contact

For questions concerning repository organisation, package integration, testing, or the manuscript, contact Gina at gina.marano@wsl.ch

Questions specifically concerning Chilean species, sites, data preparation, and ecological interpretation should be discussed jointly with Alvaro and José. 
