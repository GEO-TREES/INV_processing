# Tests running the whole pipeline on simulated sites, one per scenario
# Run from the repository root: testthat::test_file("./tests/test_scenarios.R")

# Each scenario in ./tests/sim/scenarios.R simulates a site with
# `simSite()`, see ./tests/sim/simSite.R, runs the pipeline on it with some
# options of param.yaml, and checks the outputs. AGB error propagation uses
# 50 simulations, see `options(inv.nsim = )`. Each scenario takes about 10
# seconds, about 7 minutes in all.
#
# Environment variables:
#   INV_TEST_SKIP_RUN - if set, skip all scenarios, as for
#     ./tests/test_runSite.R
#   INV_TEST_SCENARIOS - comma-separated names of scenarios to run, e.g.
#     "baseline,crown". All by default
#   INV_TEST_BRMS - if set, also run scenarios which fit models with brms
#
# To keep the outputs of a scenario and look at them, e.g. the figures, use
# ./tests/sim/run_scenarios.R

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")

# The pipeline uses paths relative to the repository root
old_wd <- setwd(root)
suppressPackageStartupMessages(source("./run.R"))
source("./tests/sim/simSite.R")
source("./tests/sim/scenarios.R")

sc_run <- strsplit(Sys.getenv("INV_TEST_SCENARIOS"), ",")[[1]]
if (length(sc_run) == 0) {
  sc_run <- names(scenarios)
}
sc_bad <- setdiff(sc_run, names(scenarios))
if (length(sc_bad) > 0) {
  stop("Unknown scenarios in INV_TEST_SCENARIOS: ", paste(sc_bad, collapse = ", "))
}

for (sc in scenarios[sc_run]) {
  test_that(paste0("scenario ", sc$name, ": ", sc$description), {
    skip_if_not(file.exists("./dat/BIOMASS/cache/E.bil"),
      "BIOMASS cache not found, would be downloaded")
    skip_if(nzchar(Sys.getenv("INV_TEST_SKIP_RUN")), "INV_TEST_SKIP_RUN is set")
    if (identical(sc$needs, "brms")) {
      skip_if(!nzchar(Sys.getenv("INV_TEST_BRMS")), "INV_TEST_BRMS not set")
    }

    dir <- tempfile(paste0("inv_sc_", sc$name, "_"))
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    global_before <- ls(globalenv())
    res <- runScenario(sc, dir, nsim = 50)

    # Nothing is written to the global environment, and options are restored
    expect_setequal(ls(globalenv()), global_before)
    expect_null(getOption("inv.nsim"))

    checkScenario(res)
  })
}

setwd(old_wd)
