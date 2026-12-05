# Tests for reading and checking param.yaml, see ./00_param.R
# Run from the repository root: testthat::test_file("./tests/test_param.R")

# Each test writes a parameters file which differs from the default
# parameters of simulated sites, `simParam()` in ./tests/sim/simSite.R, in
# one parameter, and checks that ./00_param.R accepts or rejects it

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")

# ./00_param.R uses paths relative to the repository root
old_wd <- setwd(root)
suppressPackageStartupMessages({
  library(dplyr)
  library(yaml)
})
source("./tests/sim/simSite.R")

# Run ./00_param.R on parameters which replace those of `simParam()`. A NULL
# value removes a parameter. Lists are merged with those of `simParam()`, 
# e.g. `rocrate`. Or `file`, the text of the parameters file. The file is in
# ./site_config/SimSite/2024/v1/ of a temporary directory. Returns the environment 
# of the run, with `param`
paramRun <- function(..., file = NULL) {
  dir <- tempfile("param_")
  acq_dir <- file.path(dir, "site_config", "SimSite", "2024", "v1")
  dir.create(acq_dir, recursive = TRUE)
  p <- simParam()
  p$out_dir <- file.path(dir, "out")
  p$raw_dir <- file.path(dir, "L0")
  p <- modifyList(p, list(...))
  p_file <- file.path(acq_dir, "param.yaml")
  if (is.null(file)) {
    yaml::write_yaml(p, p_file)
  } else {
    writeLines(file, p_file)
  }
  e <- new.env(parent = globalenv())
  source("./func.R", local = e)
  e$p_file <- p_file
  source("./00_param.R", local = e)
  e
}

test_that("default parameters of simulated sites are valid", {
  e <- paramRun()
  expect_equal(e$param$site_id, "SimSite")
  expect_equal(e$param$quad_origin, "centre")
  expect_equal(e$param$agb_method, "regional")
  expect_false(e$param$stem_allometry)
  expect_equal(e$agb_allom_default, "chave2014")
  # Outputs are written to `out_dir` itself, without a directory of the
  # software version
  expect_equal(e$ver_dir, e$param$out_dir)
  expect_equal(e$report_dir, file.path(e$param$out_dir, "report"))
})

test_that("optional parameters take their defaults when left out", {
  e <- paramRun(quad_origin = NULL, missing_diam_method = NULL, taper_method = NULL,
    corner_error = NULL, crown_method = NULL, agb_method = NULL, stem_allometry = NULL)
  expect_equal(e$param$quad_origin, "centre")
  expect_equal(e$param$missing_diam_method, "exclude")
  expect_equal(e$param$taper_method, "none")
  expect_equal(e$param$corner_error, "none")
  expect_equal(e$param$crown_method, "none")
  expect_equal(e$param$agb_method, "regional")
  expect_false(e$param$stem_allometry)
})

test_that("required parameters must be present", {
  for (i in c("site_id", "quad_dim", "height_method", "wd_method", "polygon_method",
    "outside_max_dist_m", "corner_outlier_dist_m", "quad_grid_tol", "height_field",
    "agbd_diam_min_cm", "include_broken", "multi_stem_method", "unmapped_method",
    "diam_error", "rocrate")) {
    args <- setNames(list(NULL), i)
    expect_error(do.call(paramRun, args), "Missing parameters", info = i)
  }
  # `rocrate` would be merged with the default by modifyList(), so the file
  # is written directly
  for (i in c("author_name", "author_email", "affiliation", "license")) {
    p <- simParam()
    p$out_dir <- "out"
    p$raw_dir <- "L0"
    p$rocrate[[i]] <- NULL
    expect_error(paramRun(file = yaml::as.yaml(p)), "Missing `rocrate` parameters.*", 
      info = i)
  }
})

test_that("`s3_dir` is only needed if `opt_s3` is true", {
  expect_silent(paramRun(s3_dir = NULL, opt_s3 = FALSE))
  expect_error(paramRun(s3_dir = NULL, opt_s3 = TRUE), "s3_dir")
})

test_that("unrecognised and renamed parameters", {
  expect_warning(paramRun(not_a_param = 1), "Unrecognised parameters.*not_a_param")
  expect_error(paramRun(height_field = NULL, height_model = "best"), "now called")
})

test_that("parameters with a set of choices reject other values", {
  choices <- list(
    height_method = "local", wd_method = "global", polygon_method = "rotate",
    height_field = "power", multi_stem_method = "largest",
    unmapped_method = "nearest", missing_diam_method = "zero",
    taper_method = "metcalf", crown_method = "regional", agb_method = "local")
  for (i in names(choices)) {
    expect_error(do.call(paramRun, setNames(list(choices[[i]]), i)),
      i, info = i)
  }
})

test_that("every valid choice is accepted", {
  for (m in c("exact", "affine", "procrustes")) {
    expect_equal(paramRun(polygon_method = m)$param$polygon_method, m)
  }
  for (m in c("regional", "field", "local")) {
    expect_equal(paramRun(wd_method = m)$param$wd_method, m)
  }
  for (m in c("best", "log1", "log2", "weibull", "michaelis")) {
    expect_equal(paramRun(height_field = m)$param$height_field, m)
  }
  for (m in c("equivalent", "stem")) {
    expect_equal(paramRun(multi_stem_method = m)$param$multi_stem_method, m)
  }
  for (m in c("random", "exclude")) {
    expect_equal(paramRun(unmapped_method = m)$param$unmapped_method, m)
    expect_equal(paramRun(missing_diam_method = c(impute = "impute",
      exclude = "exclude")[[if (m == "random") "impute" else "exclude"]])$param$missing_diam_method,
      if (m == "random") "impute" else "exclude")
  }
  for (m in c("none", "cushman2014", "cushman2021")) {
    expect_equal(paramRun(taper_method = m)$param$taper_method, m)
  }
})

test_that("numeric parameters are checked", {
  expect_error(paramRun(quad_dim = 50), "quad_dim")
  expect_error(paramRun(quad_dim = c(50, 50, 50)), "quad_dim")
  expect_error(paramRun(quad_dim = c("a", "b")), "quad_dim")
  expect_error(paramRun(quad_dim = c(50, 0)), "quad_dim")
  expect_error(paramRun(quad_dim = c(-50, 50)), "quad_dim")
  expect_error(paramRun(outside_max_dist_m = -1), "outside_max_dist_m")
  expect_error(paramRun(outside_max_dist_m = "1"), "outside_max_dist_m")
  expect_equal(paramRun(outside_max_dist_m = 0)$param$outside_max_dist_m, 0)
  expect_error(paramRun(corner_outlier_dist_m = 0), "corner_outlier_dist_m")
  expect_error(paramRun(quad_grid_tol = 1.1), "quad_grid_tol")
  expect_equal(paramRun(quad_grid_tol = 1)$param$quad_grid_tol, 1)
  expect_error(paramRun(quad_grid_tol = -0.1), "quad_grid_tol")
  expect_equal(paramRun(taxon_method = NULL)$param$taxon_method, "wfo")
  expect_equal(paramRun(taxon_method = "table")$param$taxon_method, "table")
  expect_error(paramRun(taxon_method = "none"), "taxon_method")
  expect_equal(paramRun(quad_grid_tol = 0)$param$quad_grid_tol, 0)
  expect_error(paramRun(agbd_diam_min_cm = -5), "agbd_diam_min_cm")
  expect_error(paramRun(agbd_diam_min_cm = c(5, 10)), "agbd_diam_min_cm")
})

test_that("logical parameters must be true or false", {
  expect_error(paramRun(include_broken = "yes please"), "include_broken")
  expect_error(paramRun(include_broken = c(TRUE, FALSE)), "include_broken")
  # YAML `yes` and `no` are read as true and false
  p <- simParam()
  p$out_dir <- tempfile("out_")
  p$raw_dir <- tempfile("L0_")
  p$include_broken <- NULL
  y <- paste0(yaml::as.yaml(p), "include_broken: no\n")
  expect_false(paramRun(file = y)$param$include_broken)
  expect_error(paramRun(stem_allometry = "yes please"), "stem_allometry")
})

test_that("retired `raw_version` is unrecognised", {
  expect_warning(paramRun(raw_version = "v1"), "Unrecognised parameters.*raw_version")
})

test_that("`product_version` names the outputs, and need not name `out_dir`", {
  # Not given: the name of the output directory, without a message
  expect_no_message(e <- paramRun(), message = "product_version")
  expect_equal(e$param$product_version, "out")
  expect_equal(e$out_label, "out")
  # Given: it labels the files, and the output directory can have another name
  expect_message(e <- paramRun(product_version = "v2"), "is not named as `product_version` \"v2\"")
  expect_equal(e$out_label, "v2")
  expect_equal(e$ver_dir, e$param$out_dir)
  expect_no_message(paramRun(product_version = "out"), message = "product_version")
  # A number is read as a name
  expect_equal(suppressMessages(paramRun(product_version = 2))$out_label, "2")
  # Underscores are allowed, and are hyphens in file names, where 
  # underscores separate the parts of a name
  e <- suppressMessages(paramRun(product_version = "v1_b"))
  expect_equal(e$param$product_version, "v1_b")
  expect_equal(e$out_label, "v1-b")
  # A file without `product_version` in a directory named with an underscore
  e <- paramRun(out_dir = file.path(tempdir(), "big_quads"))
  expect_equal(e$param$product_version, "big_quads")
  # Only letters, numbers, hyphens and underscores
  expect_error(paramRun(product_version = "v1.2"), "product_version")
  expect_error(paramRun(product_version = "v 1"), "product_version")
  expect_error(paramRun(product_version = c("v1", "v2")), "product_version")
})

test_that("`diam_error` is a method or a positive standard deviation", {
  for (m in c("chave2004", "field", "none")) {
    expect_equal(paramRun(diam_error = m)$param$diam_error, m)
  }
  expect_equal(paramRun(diam_error = 0.5)$param$diam_error, 0.5)
  expect_error(paramRun(diam_error = 0), "diam_error")
  expect_error(paramRun(diam_error = -1), "diam_error")
  expect_error(paramRun(diam_error = "chave2014"), "diam_error")
})

test_that("`corner_error` is a method or a standard deviation >= 0", {
  for (m in c("none", "residual", "rms")) {
    expect_equal(paramRun(corner_error = m)$param$corner_error, m)
  }
  expect_equal(paramRun(corner_error = 0)$param$corner_error, 0)
  expect_equal(paramRun(corner_error = 1.5)$param$corner_error, 1.5)
  expect_error(paramRun(corner_error = -1), "corner_error")
  expect_error(paramRun(corner_error = "gnss"), "corner_error")
  expect_error(paramRun(corner_error = c(1, 2)), "corner_error")
})

test_that("`quad_origin` is centre, corner or an offset", {
  expect_equal(paramRun(quad_origin = "corner")$param$quad_origin, "corner")
  expect_equal(paramRun(quad_origin = c(10, 5))$param$quad_origin, c(10, 5))
  expect_equal(paramRun(quad_origin = c(0, 0))$param$quad_origin, c(0, 0))
  expect_error(paramRun(quad_origin = c(-1, 5)), "quad_origin")
  expect_error(paramRun(quad_origin = 10), "quad_origin")
  expect_error(paramRun(quad_origin = "center"), "quad_origin")
})

test_that("`growth_form_exclude` is a list of growth forms", {
  expect_equal(paramRun(growth_form_exclude = c("liana", "strangler"))$param$growth_form_exclude,
    c("liana", "strangler"))
  expect_equal(paramRun(growth_form_exclude = list("liana", "strangler"))$param$growth_form_exclude,
    c("liana", "strangler"))
  expect_error(paramRun(growth_form_exclude = c(1, 2)), "growth_form_exclude")
})

test_that("custom taper models must match `taper_method`", {
  taper <- list(formula = "a + b1 * log(D)", parameters = list(a = 0.1, b1 = -0.01))
  expect_error(paramRun(taper_method = "custom"), "taper_custom")
  expect_error(paramRun(taper_custom = taper), "taper_method")
  e <- paramRun(taper_method = "custom", taper_custom = taper)
  expect_equal(e$taper_custom$variables, "D")
  expect_error(paramRun(taper_method = "custom",
    taper_custom = list(formula = "a * D")), "taper_custom")
})

test_that("`taper_species` are named numbers", {
  expect_silent(paramRun(taper_method = "cushman2014",
    taper_species = list("Ceiba pentandra" = 0.05)))
  expect_error(paramRun(taper_species = list(0.05)), "taper_species")
  expect_error(paramRun(taper_species = list("Ceiba pentandra" = "high")), "taper_species")
})

test_that("site and acquisition IDs only have letters, numbers and hyphens", {
  # The file is not in a directory of these names, which is only a warning
  expect_equal(suppressWarnings(paramRun(site_id = "Sim-Site2"))$param$site_id, "Sim-Site2")
  expect_error(paramRun(site_id = "Sim_Site"), "site_id")
  expect_error(paramRun(site_id = "Sim Site"), "site_id")
  expect_error(paramRun(site_id = "Sim/Site"), "site_id")
  expect_error(paramRun(site_id = ""), "site_id")
  expect_error(paramRun(acquisition_id = "2024.1"), "acquisition_id")
  expect_error(paramRun(acquisition_id = c("2024", "2025")), "acquisition_id")
  expect_equal(suppressWarnings(paramRun(acquisition_id = "2024-b"))$param$acquisition_id, 
    "2024-b")
})

test_that("custom height models are needed and checked if `height_method` is custom", {
  expect_error(paramRun(height_method = "custom"), "height_custom")
  expect_error(paramRun(height_method = "custom", height_custom = list(formula = "a * D")),
    "height_custom")
  e <- paramRun(height_method = "custom", height_custom = list(formula = "a * D^b",
    parameters = list(a = 2, b = 0.5), sigma = 0.2))
  expect_equal(e$param$height_method, "custom")
})

test_that("custom AGB allometries must match `agb_method` and height", {
  eq <- list(formula = "a * D^b", parameters = list(a = 0.1, b = 2.5), sigma = 0.3,
    link = "log", units = "kg")
  # `agb_custom` without `agb_method`
  expect_error(paramRun(agb_method = NULL, agb_custom = eq), "agb_method")
  expect_error(paramRun(agb_method = "custom"), "agb_custom")
  e <- paramRun(agb_method = "custom", agb_custom = eq)
  expect_equal(e$agb_allom_default, "custom")
  expect_true("custom" %in% names(e$agb_allometries))
  # Units are needed
  expect_error(paramRun(agb_method = "custom", agb_custom = modifyList(eq, list(units = NULL))),
    "units")
  expect_error(paramRun(agb_method = "custom", agb_custom = modifyList(eq, list(units = "g"))),
    "units")
  # `sigma` may be 0, an allometry treated as exact, but not negative
  e <- paramRun(agb_method = "custom", agb_custom = modifyList(eq, list(sigma = 0)))
  expect_equal(e$agb_allometries$custom$parameters$sigma, 0)
  expect_error(paramRun(agb_method = "custom", agb_custom = modifyList(eq, list(sigma = -1))),
    "sigma")
  e <- paramRun(stem_allometry = TRUE,
    stem_allometry_custom = list(exact = modifyList(eq, list(sigma = 0))))
  expect_equal(e$param$stem_allometry_custom$exact$sigma, 0)
  # An allometry with height needs a height-diameter model
  eq_h <- modifyList(eq, list(formula = "a * (D^2 * H)^b"))
  expect_error(paramRun(agb_method = "custom", agb_custom = eq_h), "height")
  # Unknown variables
  expect_error(paramRun(agb_method = "custom",
    agb_custom = modifyList(eq, list(formula = "a * D^b * X"))), "X")
  # A model which does not exist
  expect_error(paramRun(agb_method = "custom", agb_custom = list(model = "no.rds",
    units = "kg")), "not found")
  # Stem allometries can't reuse built-in names
  expect_error(paramRun(stem_allometry = TRUE,
    stem_allometry_custom = list(goodman2013 = eq)), "in use")
})

test_that("crown allometries are needed and checked if `crown_method` is custom", {
  expect_error(paramRun(crown_method = "custom"), "crown_custom")
  crown <- list(formula = "a * D^b", parameters = list(a = 0.57, b = 1.34), sigma = 0.5)
  expect_equal(paramRun(crown_method = "custom", crown_custom = crown)$param$crown_method,
    "custom")
  expect_error(paramRun(crown_method = "custom",
    crown_custom = modifyList(crown, list(sigma = -1))), "sigma")
  expect_error(paramRun(crown_method = "custom",
    crown_custom = modifyList(crown, list(formula = "-a * D^b"))), "positive")
  expect_error(paramRun(crown_method = "custom", 
    crown_custom = list(model = "no_such_model.rds")), "not found")
})

test_that("a crown allometry fitted with brms uses one posterior draw per simulation", {
  e <- new.env(parent = globalenv())
  source("./func.R", local = e)
  crownArea <- e$crownArea
  # As `crownCustom()` returns for a model fitted with brms
  m <- list(formula = quote(exp(beta0 + beta1 * log(D))), 
    parameters = list(beta0 = -0.5, beta1 = 1.3), sigma = 0.5, link = "log",
    draws = data.frame(beta0 = c(-0.6, -0.4), beta1 = c(1.2, 1.4), sigma = c(0, 1)))
  expect_equal(crownArea(m, 10), exp(-0.5 + 1.3 * log(10)))
  expect_equal(crownArea(m, 10, sim = 1), exp(-0.6 + 1.2 * log(10)))
  expect_equal(crownArea(m, 10, z = 1, sim = 2), exp(-0.4 + 1.4 * log(10) + 1))
  # Draws are recycled, and an equation has no draws
  expect_equal(crownArea(m, 10, sim = 3), crownArea(m, 10, sim = 1))
  m$draws <- NULL
  expect_equal(crownArea(m, 10, sim = 2), crownArea(m, 10))
})

test_that("the location of param.yaml should match the site and acquisition", {
  expect_warning(paramRun(site_id = "OtherSite"), "does not match")
  expect_warning(paramRun(acquisition_id = "2023"), "does not match")
})

test_that("brms is needed for a local height model", {
  skip_if(requireNamespace("brms", quietly = TRUE), "brms is installed")
  expect_error(paramRun(height_method = "field"), "brms")
})

setwd(old_wd)
