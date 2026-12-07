# Shiny app for processing a GEO-TREES tree inventory acquisition

A guided version of the processing pipeline. It takes the user through the choices defined in `../templates/param.yaml` step by step, writes every choice to the parameters file of the acquisition, and runs the steps with `runSite()` in `../run.R`.

## Running the app

From the repository root, in an R session:

```r
shiny::runApp("./app")
```

The app can also be started from any directory, with the path of `app/`, e.g. `shiny::runApp("~/INV_processing/app")`.

The app needs the `shiny`, `bslib`, `callr`, `yaml` and `zip` packages, as well as the packages of the pipeline.

## Workspace

The app reads R scripts from the repository, and keeps the files it writes in a workspace: the folder which holds the parameters files (`site_config/`) and the uploaded tables and outputs (`dat/`). By default this is the repository root. Paths which start with `./` are relative to the workspace.

## Pages

1. **Data** - Upload raw data tables of the acquisition as `.csv` files in the GEO-TREES format, see `../templates/`, or format other tables with "Format raw data". The workspace and the directories of the raw data and of the outputs are set under "Where files are kept". Templates and the example data of the worked example can be loaded from this page. An existing parameters file can be uploaded, to autofill choices.
2. **Site and acquisition** - Site and acquisition IDs, filled from the plot table, the output version (`product_version`), and the author of the outputs. 
3. **Stem selection** - Which stems are used to estimate AGB and AGBD.
4. **Taxonomy** - How taxonomic names are matched to World Flora Online. After the step has run, names which were not matched can be matched by hand, from candidates given by World Flora Online or with a WFO ID.
5. **Wood density** - The source of wood density estimates.
6. **Height** - The height-diameter model, and the taper correction. A height-diameter model fitted to the height measurements needs a C++ toolchain, see Environment in `../README.md`. The page warns if none is found.
7. **Biomass allometry** - The AGB allometry, and the allometries of individual stems.
8. **Plots and quadrats** - The plot polygon method and the quadrat grid.
9. **Uncertainty** - The sources of error which are propagated to AGBD.
10. **Review and run** - The parameters file, and the full run.
11. **Results** - Site and plot summaries, figures, processing choices, and a download of the L1, L2 and L3 datasets.

## Files written by the app

* `./site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml` - Every choice made in the app. `<VERSION>` is the output version, `product_version`, e.g. `v1`.
* The uploaded tables, in `raw_dir`, e.g. `./dat/sites/<SITE>/INV/<ACQUISITION>/L0/v1/`. If different tables are already saved in this directory, the app asks before replacing.
* `./site_config/<SITE>/<ACQUISITION>/fmt.R` - A short format script which calls `appFmt()` in `./fmt.R` to tidy and check the uploaded tables. An acquisition which already has a format script written by hand keeps it.

The full run on the **Review and run** page is `runSite(p_file, clean = TRUE, batch = TRUE)`, so it gives the same outputs as:

```bash
Rscript run.R ./site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml --clean
# With another workspace
Rscript /path/to/INV_processing/run.R --workspace=<WORKSPACE> site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml --clean
```

## Uploaded tables

`appFmt()` accepts tables which are less strict than the templates:

* Columns of a template which are not in the file are added, empty. Each table has a few columns which are needed, see `app_tables` in `./fmt.R`.
* Columns which are not in the template are not used, with a message.
* `site_id` and `acquisition_id` come from the parameters, `record_id` is the row number, and `tree_id` is `stem_id`, if they are missing.
* `measurement_date` in the stem table can be a date, `YYYY-MM-DD`, `YYYY-MM` or `YYYY`, or a decimal year.
* Plot corners can be given as `longitude` and `latitude` in WGS84 decimal degrees, in place of UTM coordinates.

The tables are then checked with `colCheck()` and `valCheck()` in `../func.R`.

## Format raw data

Optional pages, opened with "Format raw data" on the **Data** page, for tables which are not in the GEO-TREES format. No measurement is changed, except to convert its units, and records are flagged, never corrected.

1. **Raw tables** - Upload the raw stem table, as one or more delimited text files with the same columns, and optionally raw tables of the plots, GNSS points, heights, wood density, repeat diameter measurements and field subplots.
2. **Columns and units** - Which column of each table holds each variable, with its units or date format, or one value for all rows. Columns are guessed from their names where there is one clear candidate.
3. **Codes** - The GEO-TREES code which each status and condition code of the raw table means, see `../templates/stem_codes.csv`.
4. **Plots** - Plot dimensions and measurement methods, read from the raw plot table or typed.
5. **Checks and save** - Records flagged by the single-census checks, with thresholds which can be changed, and figures of diameters, heights and stem maps. An error is a record which the pipeline does not accept, and must be resolved before the tables can be used. "Use these tables" passes the tables to the **Data** page.

The same tables can be made without the app:

```r
source("./app/raw.R")
map <- rawMapRead("<raw_dir>/fmt_map.yaml")
tabs <- rawFmt(rawReadAll(map, "<raw_dir>"), map)
```

## Files

* `./app.R` - The app.
* `./param.R` - Functions to build, write and read `param.yaml`.
* `./fmt.R` - Functions to format uploaded tables.
* `./help.R` - Help texts of the inputs.
* `./preview.R` - Figures and text which show the effect of choices.
* `./taxa.R` - Functions to choose a match for taxonomic names by hand.
* `./raw.R` - Functions to format raw tables as GEO-TREES tables.
* `./check.R` - Single-census checks of the formatted tables.
* `./raw_ui.R` - The pages "Format raw data", a Shiny module.
* `./www/geotrees.png` - The GEO-TREES logo, shown in the title bar.
* `../tests/test_app.R` - Tests of `./param.R`, `./fmt.R` and `./preview.R`.
* `../tests/test_raw.R` - Tests of `./raw.R` and `./check.R`.
