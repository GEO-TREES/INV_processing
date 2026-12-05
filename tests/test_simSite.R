# Tests for the simulated data used to test the pipeline, see
# ./tests/sim/simSite.R
# Run from the repository root: testthat::test_file("./tests/test_simSite.R")

# The simulated tables must pass the checks of the L0 data, and each
# argument of `simSite()` must add the edge case it describes, otherwise the
# scenarios in ./tests/sim/scenarios.R don't test what they say they test

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")
old_wd <- setwd(root)
suppressPackageStartupMessages(library(dplyr))
source("./func.R")
source("./tests/sim/simSite.R")

cols <- lapply(c(plot = "plot", stem = "stem", pt = "pt", height = "height",
  wd = "wd", taxon = "taxon", dup = "stem_dup", subplot = "subplot"),
  function(x) read.csv(file.path("./templates", paste0(x, "_cols.csv"))))

# Check the simulated tables as ./tests/sim/01_fmt.R does
simCheck <- function(sim) {
  tabs <- c(plot = "plot", stem = "stem", pt = "pt", height = "height", wd = "wd",
    taxon = "taxon", dup = "stem_dup", subplot = "subplot")
  for (i in names(tabs)) {
    if (!is.null(sim[[tabs[[i]]]])) {
      colCheck(sim[[tabs[[i]]]], cols[[i]])
    }
  }
  valCheck(plot = sim$plot, stem = sim$stem, pt = sim$pt, taxon = sim$taxon,
    height = sim$height, wd = sim$wd, dup = sim$stem_dup, subplot = sim$subplot,
    cols = cols)
}

test_that("a clean simulated site passes the checks of L0 data without warnings", {
  sim <- simSite()
  expect_silent(simCheck(sim))
  expect_equal(nrow(sim$plot), 2)
  expect_equal(nrow(sim$stem), 800)
  expect_equal(nrow(sim$pt), 8)
  expect_null(sim$height)
  expect_null(sim$subplot)
  expect_true(all(sim$stem$code == "AS"))
  expect_false(anyNA(sim$stem$x_rel_m))
  expect_true(all(sim$stem$x_rel_m >= 0 & sim$stem$x_rel_m <= 100))
  expect_gte(sum(sim$stem$diam_cm >= 100), 2)
})

test_that("simulation is reproducible from its seed", {
  expect_identical(simSite(seed = 5), simSite(seed = 5))
  expect_false(identical(simSite(seed = 5)$stem, simSite(seed = 6)$stem))
})

test_that("all optional tables pass the checks", {
  sim <- simSite(n_height = 50, n_wd_taxa = 10, n_wd_single = 2, taxon = TRUE,
    n_dup = 40, subplot_dim = c(20, 20))
  expect_silent(simCheck(sim))
  expect_equal(nrow(sim$height), 50)
  expect_equal(nrow(sim$wd), 10)
  expect_equal(sum(is.na(sim$wd$wood_density_sd_gcm3)), 2)
  expect_equal(nrow(sim$stem_dup), 40)
  expect_equal(nrow(sim$subplot), 2 * 25)
  expect_true(all(sim$stem$taxon_name %in% sim$taxon$taxon_name))
  # Stems are in the subplot containing them
  i <- match(paste(sim$stem$plot_id, sim$stem$subplot_id),
    paste(sim$subplot$plot_id, sim$subplot$subplot_id))
  expect_false(anyNA(i))
  expect_true(all(sim$stem$x_rel_m >= sim$subplot$x_rel_min_m[i] &
    sim$stem$x_rel_m <= sim$subplot$x_rel_max_m[i]))
})

test_that("stem status and missing values are simulated", {
  sim <- simSite(seed = 2, prop_dead = 0.1, prop_fallen = 0.1, prop_broken = 0.1,
    prop_broken_below = 0.05, prop_missing = 0.05, prop_no_code = 0.05,
    prop_no_diam = 0.05, prop_below_min = 0.05)
  s <- sim$stem
  for (code in c("AS", "DS", "AF", "ASB", "AST", "M")) {
    expect_true(code %in% s$code, info = code)
  }
  expect_true(any(is.na(s$code)))
  expect_true(all(is.na(s$diam_cm[s$code %in% c("AST", "M")])))
  expect_true(any(is.na(s$diam_cm) & s$code %in% "AS"))
  expect_true(any(s$diam_cm < 10, na.rm = TRUE))
  # Data problems give warnings in the checks, as for real data
  w <- character(0)
  withCallingHandlers(simCheck(sim), warning = function(x) {
    w <<- c(w, conditionMessage(x))
    invokeRestart("muffleWarning")
  })
  expect_true(any(grepl("no `code`", w)))
  expect_true(any(grepl("below `meas_diam_min_cm`", w)))
})

test_that("multi-stemmed trees, coordinates and repeat measurements", {
  sim <- simSite(seed = 2, prop_multi = 0.3, prop_no_xy = 0.5, prop_tree_no_xy = 0.05,
    prop_outside = 0.05, outside_dist = 3, n_repeat = 4)
  s <- sim$stem
  n_stem <- table(paste(s$plot_id, s$tree_id))
  expect_true(any(n_stem > 1))
  # Stem IDs unique within plots, except repeat measurements
  expect_equal(sum(duplicated(paste(s$plot_id, s$stem_id))), 4)
  rep_id <- paste(s$plot_id, s$stem_id)[duplicated(paste(s$plot_id, s$stem_id))]
  expect_true(all(s$pom_m[paste(s$plot_id, s$stem_id) %in% rep_id] %in% c(1.3, 2.5)))
  # Some multi-stemmed trees have stems with and without coordinates
  part <- s %>% group_by(plot_id, tree_id) %>%
    summarise(n_xy = sum(!is.na(x_rel_m)), n = n(), .groups = "drop")
  expect_true(any(part$n_xy > 0 & part$n_xy < part$n))
  expect_true(any(part$n_xy == 0))
  # Stems outside the plot, by up to 3 m
  expect_true(any(s$x_rel_m < 0, na.rm = TRUE))
  expect_true(all(s$x_rel_m >= -3, na.rm = TRUE))
})

test_that("stems without tree or stem IDs", {
  sim <- simSite(seed = 2, prop_no_id = 0.1, prop_multi = 0.2)
  s <- sim$stem
  expect_true(any(is.na(s$tree_id)))
  expect_true(any(is.na(s$stem_id)))
  # Stems of multi-stemmed trees keep their IDs
  multi <- grepl("\\.", s$stem_id)
  expect_false(anyNA(s$tree_id[multi]))
  expect_warning(simCheck(sim), "no `stem_id`")
})

test_that("palms, lianas and taxa", {
  taxa <- simTaxa()
  sim <- simSite(seed = 2, prop_palm = 0.2, prop_liana = 0.1, prop_no_taxon = 0.05,
    palm_allometry = "palms_local")
  s <- sim$stem
  palm <- s$growth_form == "palm"
  expect_true(any(palm))
  expect_true(all(taxa$palm[match(s$taxon_name[palm & !is.na(s$taxon_name)],
    taxa$taxon_name)]))
  expect_true(all(s$agb_allometry[palm] == "palms_local"))
  expect_true(all(is.na(s$agb_allometry[!palm])))
  expect_true(any(s$growth_form == "liana"))
  expect_true(any(is.na(s$taxon_name)))
  # Names are in the WFO cache, so name matching does not need the API
  expect_true(all(na.omit(s$taxon_name) %in%
    read.csv("./vignettes/worked_example/data-raw/data/wfo_cache.csv")$submitted_name))
})

test_that("plot geometry and GNSS points", {
  sim <- simSite(n_plot = 3, plot_dim = list(c(110, 90), c(50, 200)), rotation = 30,
    gnss_rep = 3, gnss_sd = 0.5, gnss_extra = 4, gnss_outlier = 1, gnss_rms = TRUE,
    plot_n_stem = c(10, 0, 1), plot_prefix = "")
  expect_silent(simCheck(sim))
  expect_equal(sim$plot$plot_id, c("1", "2", "3"))
  expect_equal(sim$plot$plot_length_m, c(110, 50, 110))
  expect_equal(as.vector(table(sim$stem$plot_id)), c(10, 1))
  pt <- sim$pt
  # 4 corners x 3 measurements + 4 edge points, and one outlier in plot 1
  expect_equal(as.vector(table(pt$plot_id)), c(17, 16, 16))
  expect_equal(sum(!pt$corner), 12)
  expect_false(anyNA(pt$rover_easting_rms_m))
  # Rotated plots: side lengths match the plot dimensions
  p2 <- pt[pt$plot_id == "2" & pt$corner, ]
  sw <- colMeans(p2[p2$x_rel_m == 0 & p2$y_rel_m == 0,
    c("rover_easting_utm_m", "rover_northing_utm_m")])
  nw <- colMeans(p2[p2$x_rel_m == 0 & p2$y_rel_m == 200,
    c("rover_easting_utm_m", "rover_northing_utm_m")])
  expect_equal(sqrt(sum((nw - sw)^2)), 200, tolerance = 0.01)
})

test_that("plots in another UTM zone keep their location", {
  sim <- simSite(plot_epsg = c(32719, 32718))
  expect_equal(unique(sim$pt$crs_epsg[sim$pt$plot_id == "P2"]), 32718L)
  p <- sim$pt[sim$pt$plot_id == "P2", ]
  xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(p,
    coords = c("rover_easting_utm_m", "rover_northing_utm_m"), crs = 32718), 32719))
  expect_equal(unname(xy[2, 1] - xy[1, 1]), 100 * cos(20 * pi / 180), tolerance = 0.01)
})

test_that("field subplots can be dropped or wrong", {
  sim <- simSite(subplot_dim = c(20, 20), n_subplot_drop = 3, prop_wrong_subplot = 0.1)
  expect_equal(nrow(sim$subplot), 2 * 25 - 3)
  expect_warning(simCheck(sim), "missing from 'subplot'")
  sim <- simSite(subplot_dim = c(50, 50), subplot_table = FALSE)
  expect_null(sim$subplot)
  expect_false(anyNA(sim$stem$subplot_id))
})

test_that("repeat diameter measurements, with gross errors and unusable pairs", {
  sim <- simSite(n_dup = 50, n_dup_gross = 5, dup_bad = c("stem", "pom"))
  d <- sim$stem_dup
  expect_equal(nrow(d), 52)
  i <- dupMatch(d, sim$stem)
  expect_equal(sum(is.na(i)), 1)
  diff <- abs(d$diam_cm - sim$stem$diam_cm[i])
  expect_equal(sum(diff[1:50] >= 3), 5)
  expect_true(any(d$pom_m != sim$stem$pom_m[i], na.rm = TRUE))
})

test_that("simSiteWrite() lays out a site as runSite() expects", {
  dir <- tempfile("sim_")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  sim <- simSite(n_height = 10)
  p_file <- simSiteWrite(sim, dir, param = list(quad_dim = c(25, 25),
    agb_custom = list(model = "L0:model.rds"), wd_method = NULL))
  expect_equal(p_file, file.path(dir, "site_config", "SimSite", "2024", "v1", "param.yaml"))
  expect_true(file.exists(file.path(dir, "site_config", "SimSite", "2024", "01_fmt.R")))
  expect_true(file.exists(file.path(dir, "L0", "wfo_cache.csv")))
  expect_setequal(list.files(file.path(dir, "L0", "v1")),
    c("stem.csv", "plot.csv", "pt.csv", "height.csv"))
  p <- yaml::read_yaml(p_file)
  expect_equal(p$quad_dim, c(25, 25))
  expect_null(p$wd_method)
  expect_equal(p$agb_custom$model, file.path(dir, "L0", "v1", "model.rds"))
  expect_equal(p$raw_dir, file.path(dir, "L0", "v1"))
})

setwd(old_wd)
