# Shiny app for processing a GEO-TREES tree inventory acquisition

A guided version of the processing workflow, modelled on the Shiny app of the `BIOMASS` package. It takes the user through the choices of `../templates/param.yaml` step by step, writes every choice to the parameters file of the acquisition, and runs the steps with `runSite()` in `../run.R`, as they are run without the app.

## Running the app

From the repository root, in an R session:

```r
shiny::runApp("./app")
```

The app needs the `shiny`, `bslib`, `callr`, `yaml` and `zip` packages, as well as the packages of the pipeline: `renv::install(c("shiny", "bslib", "callr", "zip"))`.

## Pages

1. **Data** - upload the tables of the acquisition as `.csv` files in the GEO-TREES format, see `../templates/`. Templates and the example data of the worked example can be loaded from this page. The example data come with their taxon table and their matches to World Flora Online, so they run without an internet connection. An existing parameters file can be uploaded first, to start from its choices: pages which the file fills are marked in the sidebar, and can be skipped to go straight to **Review and run**. Every entry of the file is checked when it is loaded: entries which are not parameters of the pipeline, or whose value is not valid, are listed with the reason, ignored, and not written to the parameters file which the app saves.
2. **Site and acquisition** - site and acquisition IDs, product and raw data versions, and the author of the outputs. The IDs are filled from `site_id` and `acquisition_id` of the plot table, and can be changed. The directories of the raw data and of the outputs are filled in from the IDs once these are given, and shown in grey until then, under "Where files are kept". Another folder can be typed, or chosen with "Browse", which opens the folder dialog of the computer, see `appDirChoose()` in `./param.R`. A folder inside the repository is written relative to its root, e.g. `./dat/mydata`. The button of this page saves the tables and checks them.
3. **Stem selection**, 4. **Taxonomy**, 5. **Wood density**, 6. **Height**, 7. **Biomass allometry**, 8. **Plots and quadrats**, 9. **Uncertainty** - the methods of each processing step. Inputs which are needed are marked with a red asterisk, and messages about an input use its name on the page. Each input has a help text, shown with the `?` beside its label, see `./help.R`. After the **Taxonomy** step has run, names which were not matched are listed with their number of stems. For each one, the app asks World Flora Online for candidates, and the name chosen, or a WFO ID typed in, is saved in the cache of name matches of the acquisition, `wfo_cache.csv`, as method "MANUAL", as an interactive run of `runSite()` does, see `./taxa.R`. The step is then run again to use the choices. "Match names interactively" on the page turns this on or off: without it the names are only counted, and stay unmatched. A light at the top of the **Taxonomy** page shows whether World Flora Online is answering, checked when the page is opened: green, amber if it takes more than 3 seconds, or red. The address of the API which is used, its endpoint, is shown under the light, and "Change API endpoint" sets another one for the session, e.g. a mirror. If World Flora Online stops answering during a run from the app, the query is tried three times, then the step carries on with the names which were matched before, with a warning, and the others are left unmatched until the step is run again. The page also chooses whether names resolved in an uploaded taxonomy table are matched to World Flora Online or used as they are, `taxon_method`, and has one choice for the names matched in earlier runs, which is not a parameter: reuse them and look up new names, reuse them only, without an internet connection, or match every name again. Custom models have an advanced panel for the uncertainty of their parameters: a covariance matrix (`vcov`), a file of draws (`draws`), or a model fitted with brms in place of the equation (`model`, with its `variables`). The two files are uploaded as the tables are on the **Data** page, checked, and saved with the tables in the raw data directory, e.g. `agb_custom_draws.csv`, and their paths are written to the parameters file. The species terms of a taper model, `taper_species`, are typed on the **Height** page. Formulas of custom models are checked as they are typed: characters and functions which are not allowed, names which are not variables or parameters, and parameters which the formula doesn't use. The **Biomass allometry** page lists the values of `agb_allometry` in the stem table, and asks for an allometry for each value which is not built in, written to `stem_allometry_custom`. With diameter measurement error estimated from repeat measurements, the **Uncertainty** page shows the error model fitted to the uploaded tables, as the step fits it, see `appDiamError()` in `./preview.R` and `dupPairs()` in `../func.R`. Other choices show what they do to the uploaded tables as they are made, see the `appInfo*()` functions in `./preview.R`: the stems without a diameter or without coordinates, the stems outside their plot, the error of GNSS points estimated from the plot polygon fit or the RMS errors, where the wood density of stems would come from, the height measurements against the stems, the multi-stemmed trees, and the taper correction. Where a choice can have no effect on the uploaded tables, the page says so, e.g. no stem is broken, no name was matched before, the allometry does not use height, quadrats fill every plot exactly, or no GNSS point is an outlier. Reloading the page in the browser starts the app again with empty pages, so a parameters file is loaded again, and the browser asks before leaving a page on which something was entered. The **Stem selection**, **Height**, **Biomass allometry** and **Plots and quadrats** pages each have a figure which shows the effect of the choices on the uploaded tables, and is redrawn as the choices change, before anything is run, see `./preview.R`: the diameters of the stems which are used for AGB density, the height-diameter model over the height measurements, the allometries compared, the quadrat grid in each plot, and the GNSS points of each plot with the plot polygon fitted by each polygon method, as BIOMASS::check_plot_coords() draws it. The button of each page runs its step, and the steps before it which have not been run with the current choices, then shows the figures and tables which check its results. After the **Height** and **Biomass allometry** steps, a figure of every stem against its diameter shows the plot, stem and tree IDs of the stem under the pointer, and lists the stems which are clicked.
10. **Review and run** - the parameters file, and the full run.
11. **Results** - site and plot summaries, figures, processing choices, and a download of the L1, L2 and L3 datasets.

## Reproducibility

The app writes three things, which are all a run needs:

* `../site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml` - every choice made in the app. Parameters the app doesn't edit, `opt_s3`, `s3_dir` and the `license` of the outputs, are kept from a parameters file which was loaded.
* The uploaded tables, in `raw_dir`/`raw_version`, e.g. `../dat/sites/<SITE>/INV/<ACQUISITION>/L0/v1/`. If different tables are already saved for this raw data version, the app asks before it replaces them. Each table has a "Remove" button on the **Data** page: an upload which is not saved yet is forgotten, and a table saved before is deleted from this directory when the data are next saved, after the app asks.
* `../site_config/<SITE>/<ACQUISITION>/01_fmt.R` - a short format script which calls `appFmt()` in `./fmt.R` to tidy and check the uploaded tables. An acquisition which already has a format script written by hand keeps it: the app then uses the raw data the script reads, and there is nothing to upload.

The full run on the page **Review and run** is `runSite(p_file, clean = TRUE, batch = TRUE)`, so it gives the same outputs as:

```bash
Rscript run.R ./site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml --clean
```

The runs of each page are previews. On the **Uncertainty** page they use 50 simulations by default, to be faster. The full run always uses all simulations.

## Uploaded tables

`appFmt()` accepts tables which are less strict than the templates:

* Columns of a template which are not in the file are added, empty. Each table has a few columns which are needed, see `app_tables` in `./fmt.R`.
* Columns which are not in the template are not used, with a message.
* `site_id` and `acquisition_id` come from the parameters, `record_id` is the row number, and `tree_id` is `stem_id`, if they are missing.
* `measurement_date` in the stem table can be a date, `YYYY-MM-DD`, `YYYY-MM` or `YYYY`, or a decimal year.
* Plot corners can be given as `longitude` and `latitude` in WGS84 decimal degrees, in place of UTM coordinates.

The tables are then checked with `colCheck()` and `valCheck()` in `../func.R`.

While steps run, a progress bar under the list of pages shows the step which is running, out of the steps of the run, and where it has got to within the Taxonomy and Uncertainty steps, read from the log of the run. Before a run or a save overwrites files which were not made in this session of the app, the app asks to confirm: a parameters file with other choices, or outputs of an earlier run in the output directory. It asks once for each, so steps can then be run again freely. "Cancel the run", in the run log at the foot of the page, ends the run: steps which had finished are kept, and the step which was running is run again next time.

The steps are run in a separate R session, started without `.Rprofile`, with the library paths of the session which runs the app.

## Limits

* Raw data in other formats, e.g. exports from ForestGEO, need a format script, see `../network_conv/`.
* One run at a time. The app is meant to be run locally, by one user.

## Files

* `./app.R` - the app
* `./param.R` - functions to build, write and read `param.yaml`, without shiny
* `./fmt.R` - functions to format uploaded tables
* `./help.R` - help texts of the inputs
* `./preview.R` - figures of the effect of choices, without shiny
* `./taxa.R` - functions to choose a match for taxonomic names by hand, without shiny
* `./www/geotrees.png` - the GEO-TREES logo, shown in the title bar
* `../tests/test_app.R` - tests of `./param.R`, `./fmt.R` and `./preview.R`
