# Workflow for processing GEO-TREES tree inventory data

This repository contains the GEO-TREES tree inventory data processing pipeline. It produces estimates of above-ground biomass density (AGBD), with their uncertainty, from tree inventory data.

The pipeline can be run in two ways:

* Interactively, as a [Shiny app](#shiny-app), which guides the user through uploading the tables, setting the processing choices and checking the results
* With [R scripts](#automated-processing-in-r), run with a single command, to process many sites or to reproduce a run

Methods are explained in greater detail in the [worked example](#worked-example).

Key steps:

* Format raw tree inventory data to match the GEO-TREES data format
* Select the stems used to estimate above-ground biomass (AGB) and AGBD
* Align taxonomic names with the World Flora Online
* Estimate wood density for each stem measurement
* Estimate tree height
* Estimate stem AGB
* Fit plot spatial polygons from GNSS survey points and divide plots into quadrats
* Propagate measurement and model error to estimate the AGBD of each quadrat

The [BIOMASS](https://github.com/umr-amap/BIOMASS) R package provides much of the core functionality.

The outputs are the GEO-TREES data products:

* Cleaned inventory data tables (L1)
* Stem-level biomass estimates and plot polygons (L2)
* Quadrat-level AGBD and uncertainty (L3)

## Overview

### Input data

The pipeline processes one acquisition at a time, i.e. the census of some or all plots of a site during one field campaign, with one census per plot. The input tables of an acquisition, in the GEO-TREES format, are referred to as L0 data.

Three tables are required for every acquisition:

* `stem.csv` - Stem measurement table, where each row is a measurement of a stem within a single census within a plot.
* `plot.csv` - Plot metadata table, where each row is a plot.
* `plot_pt.csv` - GNSS points locating each plot, e.g. its corners, with additional columns describing the stem map coordinate system.

Other optional tables can be provided:

* `taxon.csv` - Additional taxonomic information for each taxonomic name, e.g. the family of stems identified only to family, so that their wood density is estimated at family level.
* `height.csv` - Stem diameter and height measurements, used to fit a local height-diameter model.
* `wd.csv` - Local wood density measurements, used if `wd_method` is `"field"` or `"local"` in `param.yaml`.
* `stem_dup.csv` - Repeat diameter measurements of stems in `stem.csv`, used to estimate diameter measurement error if `diam_error` is `"field"` in `param.yaml`. Repeat measurements should be independent of the original measurements, at the same point of measurement (POM), and cover the range of stem sizes. Several hundred pairs are needed.
* `subplot.csv` - Bounds of field subplots in the relative coordinate system of each plot, used to place stems without coordinates within their field subplot during AGB error propagation.

See `./templates/` for the columns of each table, and the valid values in each column.

### Parameters

Decisions taken when processing an acquisition are held in a `param.yaml` file. A template is in `./templates/param.yaml`, an example is in `./tests/fixture/site_config/`, and each parameter is described in the [worked example](#worked-example).

The input tables are read from the directory given by `raw_dir`, and outputs are written to the directory given by `out_dir`. `product_version` names the set of outputs produced by a run.

### Repository contents

Numbered scripts in the root of the repository process data in the GEO-TREES format:

* `./01_taxa.R` - Match taxonomic names to the World Flora Online.
* `./02_wd.R` - Estimate wood density for each stem measurement, from the Global Wood Density Database v2, from local measurements in `wd.csv`, or from both (`wd_method`).
* `./03_height.R` - Estimate the height of each stem from a regional, locally fitted or published height-diameter model (`height_method`). A locally fitted model is a Bayesian model, fitted with `brms`. Optionally, diameters measured above 1.3 m are first corrected for stem taper (`taper_method`).
* `./04_agb_stem.R` - Estimate the AGB of each stem, with the allometry of Chave et al. (2014) or a custom allometry (`agb_method`). Optionally, individual stems, e.g. palms, use their own allometry (`stem_allometry`).
* `./05_record_fil.R` - Select the stems used to estimate AGB and AGBD. This step is run before the others, so that every step uses the same selection. Stems used to estimate AGBD must be alive, standing, not broken below the POM, and at or above the minimum diameter threshold of their plot.
* `./06_quad.R` - Fit plot polygons to the GNSS points and divide each plot into quadrats (`polygon_method`, `quad_dim`, `quad_origin`).
* `./07_agb_mc.R` - Propagate measurement and model errors to quadrat AGBD by Monte Carlo simulation. Optionally, the error of plot corner coordinates is also propagated (`corner_error`), and AGBD is also estimated with the AGB of each tree spread over its crown (`crown_method`).
* `./08_stem_summ.R` - Create the combined stem-level dataset.
* `./09_quad_summ.R` - Create the combined quadrat-level dataset.
* `./10_brm.R` - Create the L1, L2 and L3 datasets, with their metadata.
* `./11_report.R` - Summarise outputs and processing choices for site reports.

Other scripts:

* `./run.R` - Functions to run the steps: `runSite()` for a single product version of an acquisition, and `runSiteAll()` for many, see [Automated processing in R](#automated-processing-in-r).
* `./00_param.R` - Read and check `param.yaml`, run by `runSite()` before the steps.
* `./zz_export.R` - Copy the L1, L2 and L3 datasets of a run for official GEO-TREES uploads, see [Exporting for upload](#exporting-for-upload).
* `./zz_renv.R` - Prepare the reproducible R environment.
* `./func.R` - Functions used by the scripts.

Directories:

* `./app/` - Shiny app which guides a user through the pipeline, see [Shiny app](#shiny-app).
* `./templates/` - Column definitions of the L0 tables, and a template of `param.yaml`.
* `./network_conv/` - Template scripts to convert data exported from ForestGEO, ForestPlots and SEOSAW into L0 tables.
* `./tests/` - Tests of the functions, and runs of the whole pipeline on example data and simulated sites, see [Tests](#tests).
* `./vignettes/` - The [worked example](#worked-example).

### Outputs

Each step writes its outputs to a directory of the same name in `out_dir`. The key outputs are:

* `01_taxa/stem_taxa.csv` - Matched taxonomic names. `01_taxa/wfo_cache.csv` records the choices made during taxonomic name matching.
* `08_stem_summ/stem_summ.gpkg` - Combined stem-level dataset. `in_agb_calc` flags stems used to estimate AGB, and `in_quadrat_calc` flags stems used to estimate quadrat AGBD.
* `09_quad_summ/quad_summ.gpkg` - Combined quadrat-level dataset.
* `L1/` - GEO-TREES L1 dataset:
    * `*_L1_stem.csv` - Stem measurement data.
    * `*_L1_plot.csv` - Plot metadata.
    * `*_L1_pt.csv` - Plot spatial reference points.
* `L2/` - GEO-TREES L2 dataset:
    * `*_L2_stem.csv` - Stem AGB estimates.
    * `*_L2_poly.gpkg` - Plot spatial polygons.
* `L3/` - GEO-TREES L3 dataset:
    * `*_L3_quad.gpkg` - Quadrat AGBD estimates: the mean (`AGBD_stand_estimate`), median (`AGBD_stand_median`), standard deviation (`AGBD_stand_uncertainty`) and 95% interval (`AGBD_stand_ci_lower`, `AGBD_stand_ci_upper`) of the simulations, with the equivalent `AGBD_crown_*` columns if `crown_method` is `"custom"`. Processing parameters are included as columns.
* `report/` - Tables and figures for GEO-TREES site reports, and files to check the raw data, see [Checking the outputs](#checking-the-outputs):
    * `site_summary.csv` - One row per reported value, with units, e.g. census dates, measurement methods, AGBD with its 95% interval, large trees, data quality and provenance.
    * `plot_summary.csv` - The same values for each plot.
    * `census_dates.csv` - The earliest, median and latest measurement dates of each plot.
    * `processing_choices.csv`, `processing_choices.md` - Choices made during processing, with the parameter which sets each one, and which sources of uncertainty are propagated.
    * `figures.csv` - Figures written to `report/` by each step, with suggested captions.

To copy the L1, L2 and L3 datasets for official GEO-TREES uploads, see [Exporting for upload](#exporting-for-upload).

## Shiny app

Open an R session and set the working directory to this repository, then run:

```r
shiny::runApp("./app")
```

The app opens in a web browser.

Work through the pages in order:

1. **Data**: upload raw data tables as .csv files, either in the GEO-TREES format, or in another format to be converted with **Format raw data**.
2. **Site and acquisition**: enter site ID and acquisition ID, name the version of the outputs, and enter the name, email and affiliation of the person running the processing.
3. **Stem selection** to **Uncertainty**: define the processing choices for each step. Press the button at the bottom of each page to run that step and inspect the results.
4. **Review and run**: run the processing pipeline.
5. **Results**: download the L1, L2 and L3 products.

The app requires the `shiny`, `bslib`, `callr` and `zip` R packages, as well as the packages used by the rest of the pipeline. All are listed in `renv.lock`.

The app writes configuration files that allow the same run to be reproduced. An acquisition set up in the app can be run again later with `runSite()` or from the command line, with the same results.

The files of the app are kept in a workspace, the directory which holds `./site_config/` and `./dat/`, by default the repository root. Another folder can be chosen in the Workspace box at the top of the first page. The app remembers it for the next start, in `tools::R_user_dir("INV_processing", "config")`. It can also be set before starting the app, which takes precedence:

```r
options(inv.workspace = "~/geo-trees")
shiny::runApp("/path/to/INV_processing/app")
```

See `./app/README.md` for details of each page and of the files of the app.

## Automated processing in R

Open an R session and set the working directory to this repository, then run:

```r
source("./run.R")

# Run one set of parameters for an acquisition,
# `clean = TRUE` removes previous output files in `out_dir`
runSite("<PATH/TO/param.yaml>", clean = TRUE)

# Re-run part of the pipeline,
# `from` the named R script to the end of the pipeline
runSite("<PATH/TO/param.yaml>", from = "07_agb_mc")
```

The pipeline can also be run from the command line:

```bash
Rscript run.R <PATH/TO/param.yaml> --clean
```

`runSite()` writes nothing to the global environment. From the command line, or with `batch = TRUE`, it does not prompt the user, so it is suited to scheduled jobs. In an interactive R session it prompts for a choice where a taxonomic name has several possible matches. It returns the parameters, the directories of the L1, L2 and L3 datasets, and the run time of each step.

## Exporting for upload

The pipeline writes datasets to `<out_dir>/L1/`, `<out_dir>/L2/` and `<out_dir>/L3/`. Official GEO-TREES data uploads also have a level for the version of the code:

```
<SITE>/INV/<ACQUISITION>/<PRODUCT VERSION>/<SOFTWARE VERSION>/<LEVEL>/
```

e.g. `PanamaCanal/INV/2023/v1/v0-1/L3/`. `./zz_export.R` copies the datasets of a run to these directories, by default in `./dat/upload/`. Nothing is uploaded, and the outputs of the run are not changed:

```bash
Rscript zz_export.R ./site_config/PanamaCanal/2023/v1/param.yaml
Rscript zz_export.R ./site_config/PanamaCanal/2023/v1/param.yaml --dest=~/geo-trees-upload --overwrite
```

Or in R:

```r
source("./zz_export.R")
exportSite("./site_config/PanamaCanal/2023/v1/param.yaml")
```

The software version is read from the RO-Crate file of each dataset, which originally is drawn from `./version.yaml`.

## Checking the outputs

Files to check raw data are written to `report/`, alongside the outputs of each processing step. Check these files after processing a new site, and correct the raw data if needed:

* `taxa_review.csv` - Taxonomic names which were changed or not matched, with the matching method and the number of stems affected.
* `stem_outside.csv` - Stems outside the quadrat grid of their plot, with their distance to the nearest quadrat. Stems within `outside_max_dist_m` of a quadrat, set in `param.yaml`, are assigned to the nearest quadrat. Other stems are excluded from quadrat summaries. Stems inside the plot, in strips left out of the quadrat grid, are excluded but not listed.
* `stem_outside_subplot.csv` - If the site supplies `subplot.csv`, stems with coordinates outside the bounds of their field subplot, with their distance to the nearest edge of the subplot, and the subplot whose bounds contain them, if any. Also lists stems in field subplots missing from `subplot.csv`. Either the coordinates or the field subplot of these stems may be wrong. A summary of each field subplot is written to `06_quad/subplot_check.csv`.
* `tree_unmapped.csv` - Trees where no stems have coordinates, with the bounds they are placed within during AGB error propagation, and where the bounds come from (`location`), see the [worked example](#worked-example).
* `diam_imputed.csv` - Stems without a diameter measurement, whose diameter is imputed during AGB error propagation, see the [worked example](#worked-example).
* `diam_dup.csv` - If `diam_error` is `"field"`, repeat diameter measurements paired with their original measurements, with `prob_large`, the probability that the pair includes a large error, e.g. a data entry error. Pairs not used to estimate diameter measurement error are marked in `status`.

Figures to check the results of each step are also written to `report/`:

* `02_wd_level.png` - Wood density estimates at each taxonomic level, for stems used to estimate AGBD.
* `03_height_diam.png` - Stem height against diameter: measured heights, if any, and predicted heights drawn on top, for stems used to estimate AGBD. If `height_method` is `"field"`, with the fitted height-diameter model.
* `04_agb_diam.png` - Tree AGB against diameter, on log scales. Points far from the main cloud may be data errors.
* `04_agb_diam_class.png` - Share of AGB in each 10 cm diameter class, for trees used to estimate AGBD.
* `05_diam_hist.png` - Diameter of stems used to estimate AGBD, all plots.
* `06_plot_poly.png` - Fitted plot polygons, outlines of the GNSS corners, quadrats, and GNSS points, including outliers removed during polygon fitting, in each plot.
* `06_plot_poly_methods_<plot_id>.png` - For each plot, the plot polygons fitted with each method of `BIOMASS::plotPolygonFit()` (procrustes, affine, exact), with the GNSS points, the area of each polygon, and panels zooming in on each corner, with offsets from the corner fitted with `polygon_method`. Methods that can't be fitted, e.g. exact where a corner has no GNSS point, are left out.
* `06_plot_location_site.png` - Plot locations across the site, in longitude and latitude, with the GNSS corners and fitted plot polygons.
* `06_stem_map.png` - Stem locations within the quadrat grid of each plot, with plot outlines, highlighting stems outside the plot, and stems in strips left out of the quadrat grid.
* `06_subplot_map.png` - If the site supplies `subplot.csv`, field subplots in each plot, labelled with their ID and filled by the percentage of stems with coordinates outside their bounds, with these stems joined to the nearest edge of their subplot. Axis ranges differ between plots, with equal x and y scales.
* `07_subplot_unmapped_map.png` - If the site supplies `subplot.csv`, the AGB of trees without coordinates placed within each field subplot, per hectare of the subplot, labelled with the number of trees. Axis ranges differ between plots, with equal x and y scales.
* `07_plot_agbd.png` - Plot AGBD over the quadrat grid, from error propagation with a 95% interval, and from the sum of stem AGB.
* `07_diam_error.png` - If `diam_error` is `"field"`, differences between repeat diameter measurements, with the fitted measurement error model.
* `07_crown_map.png` - If `crown_method` is `"custom"`, tree crowns in each plot, as translucent circles with the median crown area from the crown area allometry, filled by tree AGB, with quadrats. Axis ranges differ between plots, with equal x and y scales.
* `07_quad_agbd_crown_diff_map.png` - If `crown_method` is `"custom"`, crown-distributed quadrat AGBD minus quadrat AGBD with each tree in the quadrat containing its stems, in each plot. Axis ranges differ between plots, with equal x and y scales.
* `09_quad_agbd_map.png` - Map of quadrat AGBD in each plot. Axis ranges differ between plots, with equal x and y scales.
* `09_quad_agbd_map_site.png` - Map of quadrat AGBD across the site, in longitude and latitude.
* `09_quad_agbd_hist.png` - Distribution of quadrat AGBD, all plots.
* `09_stem_agb_map.png`, `09_stem_agb_map_site.png` - Maps of stem AGB in each plot, and across the site. In the map of each plot, axis ranges differ between plots, with equal x and y scales.
* `09_quad_agbd_compare.png` - Quadrat AGBD from error propagation against the sum of stem AGB.
* `09_quad_agbd_interval.png` - Quadrat AGBD with its 95% interval from error propagation, quadrats ranked within each plot.
* `09_quad_agbd_interval_site.png` - Quadrat AGBD with its 95% interval, all quadrats of the site ranked.
* `09_quad_agbd_cv_map.png` - Map of the coefficient of variation of quadrat AGBD in each plot. Axis ranges differ between plots, with equal x and y scales.
* `09_quad_agbd_cv.png` - Coefficient of variation against quadrat AGBD.

Each step also prints summary tables to the console, e.g. the proportion of stems matched to a taxonomic name, the taxonomic level of wood density estimates, why stems are excluded from AGB estimates, the area of fitted plot polygons, and plot AGBD with its uncertainty. Warnings are given where results suggest errors in the raw data, e.g. if the area of a fitted plot polygon differs by more than 5% from the area defined by the relative coordinates of its corners. These summary tables are also written to the output directory of each step, e.g. `07_agb_mc/plot_agb.csv`, and are used by `./11_report.R`. `runSite()` lists all files in `report/` at the end of a run.

## Worked example

`./vignettes/worked_example/` contains a Quarto notebook which explains each step of the pipeline in detail, with example data, and describes each parameter of `param.yaml`.

## Environment

Requirements:

- **R 4.5**, from <https://cloud.r-project.org>, the version recorded in `renv.lock`. Later versions may need packages to be built from source.
- **Internet connection** for the first run of a site. Taxonomic names are matched to World Flora Online, and climate layers are downloaded.
- **Optional, C++ toolchain**, to fit local height-diameter models (`height_method: "field"`), compiled with `brms`. Install [Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows, or run `xcode-select --install` in a terminal on macOS. On Apple Silicon the toolchain must be built for arm64. An x86_64 toolchain gives errors such as `xcrun: error: unable to load libxcrun ... incompatible architecture`, and must be reinstalled. Without a working toolchain the height step stops, and the Height page of the app shows a warning. `height_method:` `"regional"` and `"custom"` do not need a C++ toolchain.
- **Latest release of this repository** from <https://github.com/GEO-TREES/INV_processing/releases>.

Start R with the repository root as the working directory. The `.Rprofile` of the repository activates `renv` (<https://rstudio.github.io/renv/>), which keeps the packages of the pipeline in a library of the project, `./renv/library/`, separate from other R libraries. On the first start `renv` installs itself. Then run once:

```r
renv::restore()
```

This installs the versions of the packages recorded in `renv.lock`, from CRAN and GitHub. Packages from CRAN are installed as binaries where these are available. `BIOMASS` is installed from the `BIOMASS_for_GEOTREES` branch on GitHub.

To use the packages of the user's own R library instead of the project library, set `INV_RENV=FALSE` in `~/.Renviron` and restart R. The packages must then be installed separately:

```r
install.packages(c("shiny", "bslib", "callr", "zip", "httr2", "stringdist",
  "dplyr", "tidyr", "ggplot2", "ggrepel", "scales", "sf", "terra", "readxl",
  "yaml", "rocrateR", "remotes", "brms", "testthat", "paws"))
remotes::install_github("umr-amap/BIOMASS@BIOMASS_for_GEOTREES")
```

The `./.renvignore` file specifies files and directories to be monitored for new packages. To add a new package to the project:

1. Ensure the package is called in one of the tracked files or directories.
2. Install the package: `renv::install("package_name")` or `renv::install("user/repo@branch")` for packages on GitHub.
3. Update the lockfile: `renv::snapshot()`

The `BIOMASS` package is installed from the `BIOMASS_for_GEOTREES` branch on GitHub, which contains functions developed for GEO-TREES, e.g. `plotPolygonFit()`: `renv::install("umr-amap/BIOMASS@BIOMASS_for_GEOTREES")`. Published height-diameter models (`height_method: "custom"`) and the AGB allometries of individual stems (`stem_allometry`) need `BIOMASS::customHD()` and user-defined allometries in `BIOMASS::AGBmonteCarlo()`, from the `user_allom_custom_hd` branch, until it is merged into `BIOMASS_for_GEOTREES`.

## Tests

Tests for the functions in `./func.R` and `./run.R` are in `./tests/`. Run them from the repository root:

```r
testthat::test_dir("./tests")
```

See `./tests/README.md` for a description of each test file, and of the simulated sites used to test the pipeline on edge cases and on every option of `param.yaml`.

## Reproducibility

To track data inputs and versions of the processing code, each `L`-level data output is accompanied by an [RO-Crate](https://www.researchobject.org/ro-crate/) JSON file containing this metadata. `./10_brm.R` contains code to programmatically create these files. These files can be used to precisely reproduce each data output.

A `param.yaml` file holds the user-defined parameters of each set of outputs of an acquisition. A copy of this file is placed alongside each `L`-level data output. A template of `param.yaml` is located in `./templates/param.yaml`, and each parameter is described in the [worked example](#worked-example). `./00_param.R` checks that all parameters are present and valid before processing.

`./version.yaml` is used to track code versions. The version of the code is recorded in the RO-Crate file of each `L`-level data output, as a `SoftwareApplication` with the URL of the release, in the `software_version` column of the L3 dataset, and in `report/site_summary.csv`. It is also in the names of the L1, L2 and L3 files. It is not in the path of outputs: a run with a new version of the code is written to the same `out_dir`, so use `--clean` to delete the outputs of the earlier version of the code first. The `product_version` is also recorded in the RO-Crate file, as the `version` of the dataset.

### Releasing a new version

1. Set `software_version` in `./version.yaml` and in `./vignettes/worked_example/data-raw/data/version.yaml` to the new version, e.g. `"v0.3"`.
2. Render `./vignettes/worked_example/worked_example.qmd`, so that the rendered worked example shows the new version.
3. Commit these changes and push them to `main`.
4. Create a tag with exactly the same name as `software_version`, and push it:

```bash
git tag v0.3
git push origin v0.3
```

Pushing the tag runs `./.github/workflows/release.yaml`, which creates a GitHub release with generated release notes and attaches `version.yaml`. The tag must be identical to `software_version`, because the RO-Crate file of each output links to the release of that name. Tags are pushed one at a time, not with `git push --tags`, so that old local tags do not create releases.
