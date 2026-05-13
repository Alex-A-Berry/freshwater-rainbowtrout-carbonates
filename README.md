# freshwater-rainbowtrout-carbonates

Data and analysis code for:

**Dietary calcium stimulates a marine phenotype of carbonate precipitation in the intestine of a freshwater fish**

## Authors

- Alex A. Berry
- Harriet R. Goodrich
- Rod W. Wilson

## Overview

This repository contains the data and R analysis code required to reproduce the analyses and figures associated with the manuscript above.

The repository is structured as an RStudio project and uses relative file paths to allow the project to be downloaded and run locally on other systems.

## Repository structure

```text
freshwater-rainbowtrout-carbonates/
├── freshwater-rainbowtrout-carbonates.Rproj
├── README.md
├── LICENSE
├── DATA_LICENSE.md
├── .gitignore
├── renv.lock
│
├── scripts/
│   ├── 00_setup.R
│   ├── 01_import_data.R
│   ├── 02_build_master.R
│   ├── 03_fish_summary.R
│   ├── 04_stats.R
│   └── 05_plots.R
│
├── data_raw/
├── data_processed/
├── outputs/
└── figures/
```

## Software requirements

- R version 4.5.3 or later
- RStudio recommended

## Reproducibility

This project uses the R package `renv` to manage package versions.

To restore the package environment, open the RStudio project and run:

```r
renv::restore()
```

## Running the analysis

The repository includes processed `.rds` files to allow rapid reproduction of analyses and figures without rerunning the full import and preprocessing workflow.

Users may either:

1. Run the full workflow beginning with `00_setup.R`, or
2. Begin from `02_build_master.R` using the processed `.rds` files supplied in `data_processed/`.

Run scripts in the following order:

```r
source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "01_import_data.R"))
source(here::here("scripts", "02_build_master.R"))
source(here::here("scripts", "03_fish_summary.R"))
source(here::here("scripts", "04_stats.R"))
source(here::here("scripts", "05_plots.R"))
```

## Data

The repository includes the data required to reproduce the analyses presented in the manuscript.

Data are provided under a Creative Commons Attribution 4.0 International Licence (CC BY 4.0).

## Code

Analysis code is provided under the MIT License.

## Citation

If using this repository, please cite the associated manuscript and archived Zenodo release:

Berry, A. A., Goodrich, H. R. & Wilson, R. W. *Dietary calcium stimulates a marine phenotype of carbonate precipitation in the intestine of a freshwater fish*.

A DOI will be provided via Zenodo following repository release.