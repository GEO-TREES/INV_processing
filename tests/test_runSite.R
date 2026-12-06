# Tests for running the pipeline from end to end, see `runSite()` in ./run.R
# Run from the repository root: testthat::test_file("./tests/test_runSite.R")

# The pipeline is run with the example data of the worked example,
# ./vignettes/worked_example/data-raw/data/, one 25 ha plot with 5000 stems,
# and the format script ./tests/fixture/site_config/Site1/2024/fmt.R. Outputs
# are written to a temporary directory. The run takes about one minute

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")

# The pipeline uses paths relative to the repository root
old_wd <- setwd(root)
suppressPackageStartupMessages(source("./run.R"))

test_that("steps read files which are defined", {
  e <- new.env()
  e$ver_dir <- "out"
  files <- stepFiles(e)
  param <- list(height_method = "regional", diam_error = "field")
  inputs <- stepInputs(param)

  expect_setequal(names(inputs), step_order)
  expect_true(all(unlist(inputs) %in% names(files)))
  expect_true(all(file.exists(paste0("./", setdiff(step_order, "fmt"), ".R"))))

  # Each file is written by a step which runs before the steps which read it
  for (s in step_order) {
    dir_in <- basename(dirname(vapply(files[inputs[[s]]], `[[`, character(1), "file")))
    dir_in <- setdiff(dir_in, "report")
    expect_true(all(match(dir_in, step_order) < match(s, step_order)), info = s)
  }

  # Objects read only with some methods
  expect_true("plot_cent" %in% inputs[["07_agb_mc"]])
  expect_false("height_mod" %in% inputs[["07_agb_mc"]])
  expect_true("height_mod" %in% 
    stepInputs(list(height_method = "field", diam_error = "none"))[["07_agb_mc"]])
})

test_that("cleanOutputs() only empties the directories written by the pipeline", {
  d <- tempfile("clean_")
  for (i in c("fmt", "01_taxa", "L1", "report/sub", "L0", "v0-1/fmt")) {
    dir.create(file.path(d, i), recursive = TRUE)
  }
  keep <- file.path(d, c("notes.txt", "L0/stem.csv", "v0-1/fmt/stem.csv", 
    "01_taxa/wfo_cache.csv", "01_taxa/wfo_cache_previous.csv"))
  gone <- file.path(d, c("fmt/stem.csv", "01_taxa/taxa.csv", "L1/a_stem.csv", 
    "report/sub/fig.png"))
  for (i in c(keep, gone)) {
    writeLines("a", i)
  }
  suppressMessages(cleanOutputs(d))
  expect_true(all(file.exists(keep)))
  expect_false(any(file.exists(gone)))
  expect_false(dir.exists(file.path(d, "report")))
  # A directory which does not exist yet is not an error
  expect_no_error(suppressMessages(cleanOutputs(file.path(d, "none"))))
})

test_that("runSite() checks its arguments", {
  expect_error(runSite("./no/such/param.yaml"), "not found")
  p <- tempfile(fileext = ".yaml")
  writeLines("site_id: Site1", p)
  expect_error(runSite(p, from = "nonsense"), "should be one of")
  expect_error(runSite(p, from = "07_agb_mc", to = "01_taxa"), "is after")
  expect_error(runSite(p, clean = TRUE, from = "07_agb_mc"), "clean")
  expect_error(runSite(p), "Missing parameters")
})

test_that("runSiteAll() carries on after an error", {
  p <- tempfile(fileext = ".yaml")
  writeLines("site_id: Site1", p)
  runs <- suppressMessages(runSiteAll(p_files = c(p, p)))
  expect_equal(nrow(runs), 2)
  expect_equal(runs$status, c("error", "error"))
  expect_match(runs$message[1], "Missing parameters")
  expect_error(runSiteAll(sites = "NoSuchSite"), "No parameters files")
})

# Set up the example site in a temporary directory: raw data, WFO cache,
# format script and parameters file
fixtureSite <- function(dir) {
  data_dir <- "./vignettes/worked_example/data-raw/data"
  acq_dir <- file.path(dir, "site_config", "Site1", "2024")
  dir.create(file.path(dir, "L0", "v1"), recursive = TRUE)
  dir.create(file.path(acq_dir, "v1"), recursive = TRUE)
  file.copy(
    file.path(data_dir, paste0(c("stem", "plot", "pt", "hd", "wd", "subplot"), ".csv")),
    file.path(dir, "L0", "v1"))
  file.copy(file.path(data_dir, "wfo_cache.csv"), file.path(dir, "L0"))
  file.copy("./tests/fixture/site_config/Site1/2024/fmt.R", acq_dir)

  param <- yaml::read_yaml("./tests/fixture/site_config/Site1/2024/v1/param.yaml")
  param$out_dir <- file.path(dir, "out")
  param$raw_dir <- file.path(dir, "L0", "v1")
  p_file <- file.path(acq_dir, "v1", "param.yaml")
  yaml::write_yaml(param, p_file)
  p_file
}

test_that("the WFO cache is kept with the outputs, and can start from one with the raw data", {
  d <- tempfile("wfo_")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  dir.create(file.path(d, "L0", "v1"), recursive = TRUE)
  wfo_ex <- "./vignettes/worked_example/data-raw/data/wfo_cache.csv"
  func <- new.env(parent = globalenv())
  source("./func.R", local = func)
  e <- list2env(list(param = list(raw_dir = file.path(d, "L0", "v1")), 
    ver_dir = file.path(d, "out"), acq_dir = file.path(d, "acq"),
    wfoCacheRead = func$wfoCacheRead, wfoCacheWrite = func$wfoCacheWrite))
  wfo_out <- file.path(d, "out", "01_taxa", "wfo_cache.csv")

  # No cache anywhere: nothing is written with the raw data
  expect_equal(suppressMessages(wfoCacheLoad(e)), wfo_out)
  expect_length(list.files(file.path(d, "L0"), recursive = TRUE), 0)
  unlink(file.path(d, "out"), recursive = TRUE)

  # A cache in the directory containing `raw_dir` is copied, `raw_dir` first
  file.copy(wfo_ex, file.path(d, "L0"))
  writeLines(readLines(wfo_ex)[1:3], file.path(d, "L0", "v1", "wfo_cache.csv"))
  expect_equal(suppressMessages(wfoCacheLoad(e)), wfo_out)
  expect_equal(readLines(wfo_out), readLines(wfo_ex)[1:3])

  # A cache in the outputs is not replaced
  file.copy(wfo_ex, wfo_out, overwrite = TRUE)
  suppressMessages(wfoCacheLoad(e))
  expect_equal(unname(tools::md5sum(wfo_out)), unname(tools::md5sum(wfo_ex)))

  # Matching afresh keeps the previous cache with the outputs
  old <- options(inv.wfo_fresh = TRUE)
  suppressMessages(wfoCacheLoad(e))
  options(old)
  expect_equal(unname(tools::md5sum(file.path(d, "out", "01_taxa", "wfo_cache_previous.csv"))), 
    unname(tools::md5sum(wfo_ex)))
  expect_setequal(list.files(file.path(d, "L0"), recursive = TRUE), 
    c("wfo_cache.csv", "v1/wfo_cache.csv"))
})

test_that("pipeline runs from end to end on the example site", {
  skip_if_not(file.exists("./dat/BIOMASS/cache/E.bil"), 
    "BIOMASS cache not found, would be downloaded")
  skip_if(nzchar(Sys.getenv("INV_TEST_SKIP_RUN")), "INV_TEST_SKIP_RUN is set")

  dir <- tempfile("inv_run_")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  p_file <- fixtureSite(dir)

  global_before <- ls(globalenv())
  raw_before <- tools::md5sum(list.files(file.path(dir, "L0"), recursive = TRUE, 
    full.names = TRUE))
  run <- suppressWarnings(suppressMessages(runSite(p_file, clean = TRUE)))

  # The WFO cache is kept with the outputs, starting from the one supplied 
  # with the raw data. Nothing is written with the raw data
  expect_true(file.exists(file.path(dir, "out", "01_taxa", "wfo_cache.csv")))
  expect_equal(tools::md5sum(list.files(file.path(dir, "L0"), recursive = TRUE, 
    full.names = TRUE)), raw_before)

  # Nothing is written to the global environment, and options are restored
  expect_setequal(ls(globalenv()), global_before)
  expect_null(getOption("inv.batch"))

  # Return value
  expect_equal(run$param$site_id, "Site1")
  expect_setequal(names(run$step_time), step_order)
  expect_true(all(run$step_time >= 0))

  # L1, L2, L3 datasets, each with its parameters and metadata
  for (i in c("L1", "L2", "L3")) {
    expect_true(all(c("param.yaml", "ro-crate-metadata.json") %in% 
      list.files(run$L_dir[[i]])), info = i)
  }
  expect_length(list.files(run$L_dir$L1, "_(stem|plot|pt)\\.csv$"), 3)
  expect_length(list.files(run$L_dir$L2, "_stem\\.csv$"), 1)
  l3_file <- list.files(run$L_dir$L3, "_quad\\.gpkg$", full.names = TRUE)
  expect_length(l3_file, 1)

  # Outputs are in `out_dir` itself, without a directory of the software
  # version. Files are named by the product version and the software 
  # version, which is also in the RO-Crate
  expect_equal(run$ver_dir, run$param$out_dir)
  expect_equal(basename(l3_file), paste0("Site1_INV_2024_v1_", 
    gsub("\\.", "-", run$param$software_version), "_L3_quad.gpkg"))
  crate <- jsonlite::fromJSON(file.path(run$L_dir$L3, "ro-crate-metadata.json"),
    simplifyVector = FALSE)$`@graph`
  crate_type <- lapply(crate, function(i) unlist(i$`@type`))
  software <- crate[[which(vapply(crate_type, function(i) "SoftwareApplication" %in% i, logical(1)))]]
  expect_equal(software$version, run$param$software_version)
  root_crate <- crate[[which(vapply(crate, function(i) identical(i$`@id`, "./"), logical(1)))]]
  expect_equal(root_crate$version, "v1")

  # The datasets are copied to the directories of official uploads, which
  # have a level for the software version, see ./zz_export.R
  source("./zz_export.R", local = TRUE)
  up <- suppressMessages(exportSite(p_file, dest = file.path(dir, "upload")))
  up_dir <- file.path(dir, "upload", "Site1", "INV", "2024", "v1", 
    gsub("\\.", "-", run$param$software_version))
  expect_setequal(list.files(up_dir), c("L1", "L2", "L3"))
  for (i in c("L1", "L2", "L3")) {
    expect_setequal(list.files(file.path(up_dir, i)), list.files(run$L_dir[[i]]))
  }
  expect_true(any(grepl(file.path(up_dir, "L3", basename(l3_file)), 
    readLines(file.path(up_dir, "L3", "ro-crate-metadata.json")), fixed = TRUE)))

  # L3: 100 quadrats of 50 x 50 m in a 500 x 500 m plot
  l3 <- sf::st_read(l3_file, quiet = TRUE)
  expect_equal(nrow(l3), 100)
  expect_equal(sum(l3$Quadrat_area), 25, tolerance = 0.01)
  agbd_col <- c("AGBD_stand_estimate", "AGBD_stand_median", 
    "AGBD_stand_uncertainty", "AGBD_stand_ci_lower", "AGBD_stand_ci_upper")
  expect_false(anyNA(sf::st_drop_geometry(l3)[, agbd_col]))
  expect_true(all(l3$AGBD_stand_ci_lower <= l3$AGBD_stand_median &
    l3$AGBD_stand_median <= l3$AGBD_stand_ci_upper))

  # Mean AGB density of quadrats, Mg ha-1, from a run on 2026-11-27. The 
  # random seed is fixed, so the tolerance only allows for differences
  # among versions of packages
  expect_equal(mean(l3$AGBD_stand_estimate), 92.37, tolerance = 0.01)

  # Stem selection is made once, by ./05_record_fil.R, and all stems used to
  # estimate AGB density have an AGB estimate
  record_agbd <- readLines(file.path(run$ver_dir, "05_record_fil", "record_agbd.txt"))
  record_fil <- readLines(file.path(run$ver_dir, "05_record_fil", "record_fil.txt"))
  expect_true(all(record_agbd %in% record_fil))
  stem_agb <- read.csv(file.path(run$ver_dir, "04_agb_stem", "stem_agb.csv"))
  expect_false(anyNA(stem_agb$agb_Mg[stem_agb$record_id %in% record_agbd]))

  # Later steps can be repeated from the outputs of earlier steps
  run2 <- suppressWarnings(suppressMessages(runSite(p_file, from = "08_stem_summ")))
  expect_equal(names(run2$step_time), 
    c("08_stem_summ", "09_quad_summ", "10_brm", "11_report"))
  l3_2 <- sf::st_read(l3_file, quiet = TRUE)
  expect_equal(l3_2$AGBD_stand_estimate, l3$AGBD_stand_estimate)

  # A step fails with a message if the files it reads are missing
  unlink(file.path(run$ver_dir, "07_agb_mc", "quad_agb.csv"))
  expect_error(suppressWarnings(suppressMessages(
    runSite(p_file, from = "09_quad_summ"))), "quad_agb")
})

setwd(old_wd)
