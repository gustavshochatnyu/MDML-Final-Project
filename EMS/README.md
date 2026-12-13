# EMS workflow

The current notebooks are `src/Preparation.qmd` and `src/Modeling.qmd`. Older material in `EMS/reports` is retained for reference; it is not required by these notebooks.

## Run locally

Open the repository in RStudio and use a fresh R session. Both notebooks locate the repository root from the working directory and work from the root, `src`, or other folders inside the repository. Paths use the exact `EMS` capitalization.

1. Run `source("src/install_ems_dependencies.R")` from the repository root. This installs only missing direct packages and reports whether their versions match this machine's recorded versions.
2. Run `src/Preparation.qmd` from top to bottom if rebuilding processed data. It reads `data/raw` and writes `EMS/processed`.
3. Run `src/Modeling.qmd` from top to bottom. It reads the prepared RDS, predictor codebook, and the single combined CSV in `EMS/processed/external`.

The processed RDS is supplied, so modeling can run without rebuilding raw data first. Preparation also generates a CSV equivalent; it is intentionally not copied or tracked because the model reads the RDS. Existing figure PNGs are included in `EMS/outputs`; modeling regenerates them there.

## Data dependencies

`EMS/data-files.csv` lists required data/documentation files with sizes and MD5 checksums. The complete combined external CSV contains weather, crash, permit, and closure fields; earlier partial external files are unnecessary.

The 280 MB raw EMS file is copied locally but excluded from Git. Collaborators rebuilding preparation must download NYC Open Data dataset `76xm-jjuj` and save it as `data/raw/EMS_Incident_Dispatch_Data_2024_25.csv`. Filter INCIDENT_DATETIME from **December 31, 2023, 8 p.m. NYC time through December 31, 2025, 11:59:59 p.m. NYC time**. Include INCIDENT_ID, INCIDENT_DATETIME, INITIAL_SEVERITY_LEVEL_CODE, FIRST_ON_SCENE_DATETIME, VALID_INCIDENT_RSPNS_TIME_INDC, INCIDENT_RESPONSE_SECONDS_QY, BOROUGH, COMMUNITYDISTRICT. The December records supply the initial four-hour lookback. The existing `data/raw/README.md` describes the older 2025-only workflow; follow these instructions for the current notebooks.

The boundary source is `data/raw/Community_Districts.csv` and is included. External feature-building source code is not bundled by this migration; the supplied combined feature CSV and dictionaries are the inputs used by this modeling workflow.

## R and rendering dependencies

Recorded environment: **R 4.5.1**. Direct packages are data.table, sf, ranger, ragg, knitr, and rmarkdown. grid and grDevices come with R. Quarto is required to render QMDs; RStudio normally provides it. The dependency check verifies package availability but does not install Quarto or change system libraries.

`EMS/package-versions.csv` records direct and recursive runtime dependencies. `EMS/renv.lock` records their exact installed CRAN versions. No automatic renv activation is added, so other group members' R scripts are unaffected. Optional exact-version restore from the repository root:

```r
install.packages("renv") # only if unavailable
renv::restore(project = getwd(), lockfile = "EMS/renv.lock", prompt = FALSE)
```

The lockfile was generated from installed package metadata; the restore itself has not been run. Native dependencies of sf/ragg and the R/Quarto installations are not installed by the lockfile. On machines without suitable binaries, installing source packages may require native libraries.

## Migration scope

These notebooks retain the current working copy's analysis, including its definition of switching benefit. Migration changes paths and packaging, not model calculations. No models were rerun and no commit or push was performed. Raw data, input coverage, paths, package availability, and syntax are checked separately before handoff.
