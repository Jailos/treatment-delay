# Treatment Delay Analysis – Reproducibility Package

This repository contains the scripts used for the manuscript:
**[Insert manuscript title here]**

## Structure
- `pipeline/` – cleaned and modular R scripts
  - `001_master_clean_v2.R` is the entry point
  - numbered scripts (01–07) are individual components
- `data/` – no raw DHS/MICS data included (see below)
- `output/` – generated figures and tables
- `supplementary/` – manuscript supplementary materials

## Data Availability
- DHS: https://dhsprogram.com/ (requires simple registration & approval)
- MICS: https://mics.unicef.org/ (requires simple registration & approval)
- Delay data & modelled estimates: https://zenodo.org/records/17074946
- MAP shapefiles: https://cran.r-project.org/package=malariaAtlas
- IHME covariates: https://ghdx.healthdata.org/ihme_data

## How to Run
1. Clone this repo:
   ```bash
   # git clone https://github.com/jailos1/treatment-delay-reproducibility.git
   git clone https://github.com/jailos1/treatment-delay.git
   ```
2. Open R and set the working directory to the repo root.
3. Run:
   ```r
   source("pipeline/001_master_clean_v2.R")
   ```

## Requirements
- R (≥ 4.1)
- INLA, sf, terra, raster, tidyverse, glue, fs
- System dependencies for spatial packages (GDAL, PROJ)

## Notes
- Large data files are not stored in this repo. See `data/README.md` for instructions.
- Outputs (figures/tables) will be generated in `output/`.
