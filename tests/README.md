# Tests

Tests of the functions in `./func.R` and `./run.R`, of the Shiny app, and of the whole pipeline. Paths are relative to the repository root. Run the tests from the repository root:

```r
testthat::test_dir("./tests")
```

`./tests/test_runSite.R` runs the whole pipeline on the example data of the worked example, one 25 ha plot with 5000 stems, with the format script and parameters in `./tests/fixture/`, and checks the L1, L2 and L3 datasets. It takes a few minutes. Set the environment variable `INV_TEST_SKIP_RUN` to skip it.

`./tests/test_param.R` checks that `./00_param.R` accepts every valid value of each parameter in `param.yaml`, and rejects invalid values with a message naming the parameter.

`./tests/test_export.R` checks that `./zz_export.R` copies the datasets of a run to the directories of official uploads.

`./tests/test_app.R` checks the functions of the Shiny app which build and check `param.yaml` and format uploaded tables, and that an acquisition set up as the app does runs with `runSite()`. The app itself is not started.

## Simulated sites

`./tests/sim/` simulates sites to test the pipeline on edge cases and on every option of `param.yaml`:

* `./tests/sim/simSite.R` - `simSite()` simulates the L0 tables of an acquisition, in the format of `./templates/`. By default it gives a clean site of two 1 ha plots. Its arguments add the problems found in real data, e.g. dead, fallen, broken and missing stems, stems without a diameter, code, coordinates or name, multi-stemmed trees, palms and lianas, repeat measurements of a stem, stems outside plots, plots without stems, plot dimensions which are not a multiple of the quadrat dimensions, rotated plots, plots in two UTM zones, repeated and outlying GNSS points, distorted plot corners, field subplots which are missing or wrong, and the optional tables. `simSiteWrite()` writes a simulated site to a directory, laid out as a real site, with a format script and a `param.yaml`. Taxonomic names come from the WFO cache of the worked example, so name matching does not need the WFO API.
* `./tests/sim/scenarios.R` - scenarios, each a simulated site with some parameters, e.g. `messy_stems`, `quad_offset`, `corner_error_rms`, `diam_error_field_large`, `crown`. Every run is checked for properties all runs must have, e.g. no missing quadrat AGBD, ordered 95% intervals, stems used to estimate AGBD are a subset of stems with AGB, every simulation of every quadrat is present, crown allocation doesn't change plot AGB, every figure listed in `figures.csv` exists. Each scenario adds its own checks, e.g. the number of quadrats, or that stems with a diameter are imputed. Warnings are checked strictly: a run may only give the warnings its scenario expects, so new warnings are noticed. Some scenarios check that the pipeline stops with a clear error, e.g. `corner_error: "rms"` without RMS errors.
* `./tests/test_scenarios.R` - runs every scenario as a test, with 50 simulations in AGB error propagation, about 10 seconds each. Set `INV_TEST_SCENARIOS` to a comma-separated list of scenarios to run only those, `INV_TEST_BRMS` to also run scenarios which fit models with brms, or `INV_TEST_SKIP_RUN` to skip them all.
* `./tests/test_simSite.R` - checks that the simulated tables pass `colCheck()` and `valCheck()`, and that each argument of `simSite()` adds the edge case it describes.
* `./tests/sim/run_scenarios.R` - runs scenarios outside the tests, keeping the simulated data and all outputs in `./dat/sim/<SCENARIO>/`, to look at the figures and tables, and writes a table of results to `./dat/sim/scenario_results.csv`. With `--site`, it runs a real site with each variant of its parameters in `site_variants` in `./tests/sim/scenarios.R`, e.g. each `polygon_method`, `corner_error`, `crown_method`, and checks each run in the same way. The raw data of the site are linked, not copied or changed, and its WFO cache is copied.
* `./tests/sim/complex_example.R` - writes one simulated site which uses as many options of `param.yaml` and as much auxiliary data as possible, to `./dat/sim/complex/`, with tables as a user of the Shiny app might give them, and files which the app should refuse. `--run` runs the pipeline on it, and `--brms` gives two of its allometries as models fitted with `brms`. See the top of the script.

```bash
Rscript tests/sim/run_scenarios.R --list
Rscript tests/sim/run_scenarios.R baseline messy_stems crown
Rscript tests/sim/run_scenarios.R --all
Rscript tests/sim/run_scenarios.R --site=./site_config/Bicuar/2024/v1/param.yaml --all
```

The number of simulations in AGB error propagation can be lowered with `options(inv.nsim = )`, or `--nsim` of `./tests/sim/run_scenarios.R`, only to run tests faster. `runSite()` gives a message when it is set.

To add a scenario, add an item to `scenarios` in `./tests/sim/scenarios.R`, with the arguments of `simSite()` which simulate the edge case, the parameters, the warnings it should give, and its own checks. If the edge case can't be simulated yet, add an argument to `simSite()`, and a test of it to `./tests/test_simSite.R`.
