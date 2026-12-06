# Tests for copying datasets to the directories of official GEO-TREES
# uploads, see `exportSite()` in ./zz_export.R
# Run from the repository root: testthat::test_file("./tests/test_export.R")

# Each test makes the L1, L2 and L3 directories of a run in a temporary
# workspace, with empty data files and RO-Crate metadata as ./10_brm.R writes
# them, so the pipeline is not run

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")

source(file.path(root, "zz_export.R"))

# Make the datasets of a run in a new workspace, which is returned
# @param software version of the code in the RO-Crate metadata, by level
# @param param parameters which replace or add to those of the run
exportFixture <- function(software = c(L1 = "v0.1", L2 = "v0.1", L3 = "v0.1"),
  param = list()) {
  ws <- tempfile("export_")
  p <- utils::modifyList(list(site_id = "Site1", acquisition_id = "2024",
    product_version = "v2", out_dir = "./dat/sites/Site1/INV/2024/v2"), param)
  p_dir <- file.path(ws, "site_config", "Site1", "2024", "v2")
  dir.create(p_dir, recursive = TRUE)
  yaml::write_yaml(p, file.path(p_dir, "param.yaml"))
  label <- gsub("[^A-Za-z0-9-]+", "-", 
    if (is.null(p$product_version)) basename(p$out_dir) else p$product_version)
  suffix <- list(L1 = c("stem.csv", "plot.csv", "pt.csv"), L2 = c("stem.csv", "poly.gpkg"),
    L3 = "quad.gpkg")
  for (i in names(suffix)) {
    d <- file.path(p$out_dir, i)
    dir.create(file.path(ws, d), recursive = TRUE)
    f <- file.path(d, paste("Site1_INV_2024", label, gsub("\\.", "-", software[[i]]),
      i, suffix[[i]], sep = "_"))
    for (j in c(f, file.path(d, "param.yaml"))) {
      writeLines(j, file.path(ws, j))
    }
    graph <- c(
      list(list(`@id` = "./", `@type` = "Dataset"),
        list(`@id` = "TERMS.md", `@type` = list("File", "CreativeWork")),
        list(`@id` = "param.yaml", `@type` = "File"),
        list(`@id` = paste0("#INV_processing_", software[[i]]),
          `@type` = list("SoftwareApplication", "SoftwareSourceCode"),
          version = software[[i]])),
      lapply(f, function(j) list(`@id` = j, `@type` = "File")))
    jsonlite::write_json(list(`@graph` = graph),
      file.path(ws, d, "ro-crate-metadata.json"), auto_unbox = TRUE, pretty = TRUE)
  }
  ws
}

p_file <- "./site_config/Site1/2024/v2/param.yaml"

test_that("datasets are copied to the directories of official uploads", {
  ws <- exportFixture()
  # A file left by a run with another version of the code is not copied
  old <- file.path(ws, "dat/sites/Site1/INV/2024/v2/L3/Site1_INV_2024_v2_v0-0_L3_quad.gpkg")
  writeLines("old", old)
  wd <- getwd()
  expect_message(out <- exportSite(p_file, workspace = ws), "L3: 3 files copied")
  expect_equal(getwd(), wd)

  up <- file.path(ws, "dat/upload/Site1/INV/2024/v2/v0-1")
  expect_setequal(list.files(up), c("L1", "L2", "L3"))
  expect_setequal(list.files(file.path(up, "L1")), c("param.yaml", "ro-crate-metadata.json",
    paste0("Site1_INV_2024_v2_v0-1_L1_", c("stem", "plot", "pt"), ".csv")))
  expect_setequal(list.files(file.path(up, "L3")), c("param.yaml", "ro-crate-metadata.json",
    "Site1_INV_2024_v2_v0-1_L3_quad.gpkg"))
  expect_equal(nrow(out), 5 + 4 + 3)
  expect_true(all(file.exists(file.path(ws, out$to))))

  # The outputs of the run are not changed
  expect_true(file.exists(old))
  crate_run <- readLines(file.path(ws, "dat/sites/Site1/INV/2024/v2/L3/ro-crate-metadata.json"))
  expect_true(any(grepl("./dat/sites/Site1/INV/2024/v2/L3/Site1", crate_run, fixed = TRUE)))

  # The metadata of the copy has the paths of the copies
  crate_up <- readLines(file.path(up, "L3", "ro-crate-metadata.json"))
  expect_true(any(grepl("./dat/upload/Site1/INV/2024/v2/v0-1/L3/Site1_INV_2024_v2_v0-1_L3_quad.gpkg",
    crate_up, fixed = TRUE)))
  expect_false(any(grepl("./dat/sites/", crate_up, fixed = TRUE)))
  expect_equal(exportSoftwareVersion(file.path(up, "L3", "ro-crate-metadata.json")), "v0.1")
})

test_that("files in the upload directories are only replaced when asked", {
  ws <- exportFixture()
  suppressMessages(exportSite(p_file, dest = "./up", workspace = ws))
  stale <- file.path(ws, "up/Site1/INV/2024/v2/v0-1/L2/stale.csv")
  writeLines("a", stale)
  expect_error(exportSite(p_file, dest = "./up", workspace = ws), "already in")
  expect_true(file.exists(stale))
  suppressMessages(exportSite(p_file, dest = "./up", workspace = ws, overwrite = TRUE))
  expect_false(file.exists(stale))
  expect_length(list.files(file.path(ws, "up/Site1/INV/2024/v2/v0-1/L2")), 4)
})

test_that("the product version of a file without `product_version` is the name of `out_dir`", {
  ws <- exportFixture(param = list(product_version = NULL,
    out_dir = "./dat/sites/Site1/INV/2024/big quads"))
  suppressMessages(exportSite(p_file, workspace = ws))
  expect_true(dir.exists(file.path(ws, "dat/upload/Site1/INV/2024/big-quads/v0-1/L1")))
})

test_that("underscores of the product version are hyphens in the upload directories", {
  ws <- exportFixture(param = list(product_version = "v2_test", 
    out_dir = "./dat/sites/Site1/INV/2024/v2_test"))
  suppressMessages(exportSite(p_file, workspace = ws))
  expect_true(file.exists(file.path(ws, "dat/upload/Site1/INV/2024/v2-test/v0-1/L3", 
    "Site1_INV_2024_v2-test_v0-1_L3_quad.gpkg")))
})

test_that("runs which can't be exported stop with a reason", {
  ws <- exportFixture(software = c(L1 = "v0.1", L2 = "v0.1", L3 = "v0.2"))
  expect_error(exportSite(p_file, workspace = ws), "different versions of the code")
  expect_false(dir.exists(file.path(ws, "dat/upload")))

  ws <- exportFixture()
  unlink(file.path(ws, "dat/sites/Site1/INV/2024/v2/L2"), recursive = TRUE)
  expect_error(exportSite(p_file, workspace = ws), "Datasets not found.*L2")
  expect_error(exportSite("./none/param.yaml", workspace = ws), "Parameters file not found")
})
