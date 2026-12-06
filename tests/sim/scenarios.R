# Scenarios to test the pipeline from end to end on simulated data
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-12-03

# Each scenario is a simulated site, see `simSite()` in ./tests/sim/simSite.R,
# and parameters which differ from `simParam()`, chosen to cover one option
# of param.yaml or one kind of problem in the raw data. `runScenario()` runs
# the pipeline on it, and `checkRun()` checks properties which all runs must
# have, e.g. no missing AGB density estimates, stems used to estimate AGB
# density are a subset of stems with AGB. Each scenario can add its own
# checks, in `check`.
#
# Warnings are checked strictly: a run may only give the warnings in
# `warnings`, each of which it must give, and those in `warnings_allow`. Any
# other warning fails the scenario, so that new warnings, e.g. from a change
# in a package, are noticed.
#
# Scenarios are run by ./tests/test_scenarios.R, and can be run and inspected
# outside the tests with ./tests/sim/run_scenarios.R.
#
# Each scenario is a list:
#   name - short name, used for its directory
#   description - what it tests
#   sim - arguments to `simSite()`
#   param - parameters which replace those of `simParam()`
#   files - optional function(dir) writing extra raw data files to `dir`,
#     returning their paths named by file name, see `simSiteWrite()`
#   needs - optional, "brms" if the scenario fits a model with brms, which is
#     slow, so only run if the environment variable INV_TEST_BRMS is set
#   error - optional regular expression. The run must fail with this error
#   warnings - regular expressions of warnings the run must give
#   warnings_allow - regular expressions of warnings the run may give
#   check - optional function(res) with testthat expectations, see
#     `runScenario()` for `res`

library(testthat)

# Height-diameter model of Martinez-Cano et al. (2019), with the covariance
# of its parameters, made up for the test
hd_custom <- list(
  formula = "a * D^b / (k + D^b)",
  parameters = list(a = 57.1, b = 0.73, k = 21.79),
  vcov = list(
    a = list(a = 4, b = 0.001, k = 0.1),
    b = list(a = 0.001, b = 0.0004, k = 0.002),
    k = list(a = 0.1, b = 0.002, k = 1)),
  sigma = 0.181,
  link = "log",
  reference = "Martinez-Cano et al. (2019)")

# Chave et al. (2014) Eq. 4, without the correction for the log-normal mean
agb_custom_eq <- list(
  formula = "a * (WD * D^2 * H)^b",
  parameters = list(a = 0.0632, b = 0.976),
  sigma = 0.357,
  link = "log",
  units = "kg",
  reference = "Chave et al. (2014) Eq. 4")

crown_custom <- list(
  formula = "a * D^b",
  parameters = list(a = 0.57, b = 1.34),
  sigma = 0.549,
  link = "log",
  reference = "Martinez-Cano et al. (2019)")

# Data problems of real sites, in one simulated site
sim_messy <- list(
  seed = 3,
  prop_multi = 0.15,
  prop_below_min = 0.05,
  prop_dead = 0.04,
  prop_fallen = 0.02,
  prop_broken = 0.03,
  prop_broken_below = 0.01,
  prop_missing = 0.01,
  prop_no_code = 0.01,
  prop_no_diam = 0.02,
  prop_no_xy = 0.3,
  prop_tree_no_xy = 0.03,
  prop_outside = 0.02,
  outside_dist = 4,
  prop_high_pom = 0.05,
  prop_palm = 0.05,
  prop_liana = 0.03,
  prop_no_taxon = 0.02,
  prop_no_id = 0.02,
  n_repeat = 5)

# Warnings of `valCheck()` for the data problems of `sim_messy`
warn_messy <- c(
  "stems have no `code`",
  "below `meas_diam_min_cm`",
  "`stem\\$x_rel_m` must be >= 0",
  "stems have no `stem_id`")

# Number of quadrats in each plot, from the plot and quadrat dimensions
nQuad <- function(plot_dim, quad_dim, offset = c(0, 0)) {
  prod(floor((plot_dim - offset) / quad_dim))
}

scenarios <- list(

  # Plots and quadrats -------------------------------------------------------

  list(
    name = "baseline",
    description = "clean site, two 1 ha plots, one rotated, default options",
    sim = list(),
    param = list(),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_equal(nrow(l3), 2 * nQuad(c(100, 100), c(20, 20)))
      expect_equal(sum(l3$Quadrat_area), 2, tolerance = 0.001)
      expect_true(all(l3$AGBD_stand_estimate > 0))
      # Every stem is alive and mapped inside its plot
      s <- readOut(res, "08_stem_summ/stem_summ.gpkg")
      expect_true(all(s$in_quadrat_calc))
      expect_equal(nrow(readOut(res, "report/stem_outside.csv")), 0)
      expect_equal(nrow(readOut(res, "report/tree_unmapped.csv")), 0)
      # Quadrat assignment matches the true stem locations
      tr <- res$sim$truth
      i <- match(s$record_id, tr$record_id)
      q <- readOut(res, "06_quad/quad_pt.gpkg")
      qx <- tapply(q$x_rel_m, q$quadrat_id, min)
      qy <- tapply(q$y_rel_m, q$quadrat_id, min)
      ok <- tr$x_true[i] >= qx[s$quadrat_id] - 0.1 &
        tr$x_true[i] <= qx[s$quadrat_id] + 20.1 &
        tr$y_true[i] >= qy[s$quadrat_id] - 0.1 &
        tr$y_true[i] <= qy[s$quadrat_id] + 20.1
      expect_true(all(ok))
    }),

  list(
    name = "numeric_plot_ids",
    description = "numeric plot IDs, 1 to 11, kept as character and ordered numerically",
    sim = list(n_plot = 11, plot_prefix = "", plot_dim = list(c(40, 40)),
      rotation = 0),
    param = list(),
    check = function(res) {
      p <- readOut(res, "07_agb_mc/plot_agb.csv")
      expect_setequal(as.character(p$plot_id), as.character(1:11))
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_setequal(unique(l3$Plot_name), as.character(1:11))
    }),

  list(
    name = "quad_centre_nonmultiple",
    description = "110 x 90 m plots, 25 m quadrats, grid centred, strips left out",
    sim = list(plot_dim = list(c(110, 90))),
    param = list(quad_dim = c(25, 25), quad_grid_tol = 0.3),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_equal(nrow(l3), 2 * nQuad(c(110, 90), c(25, 25)))
      # Stems in the strips are excluded from quadrats, not reported outside
      s <- readOut(res, "08_stem_summ/stem_summ.gpkg")
      expect_true(any(s$grid_excl %in% TRUE))
      expect_false(any(s$in_quadrat_calc & s$grid_excl %in% TRUE))
      expect_equal(nrow(readOut(res, "report/stem_outside.csv")), 0)
      # Strips of 5 m on each side in x, 7.5 m in y
      q <- readOut(res, "06_quad/quad_pt.gpkg")
      expect_equal(range(q$x_rel_m), c(5, 105))
      expect_equal(range(q$y_rel_m), c(7.5, 82.5))
    }),

  list(
    name = "quad_corner",
    description = "quadrat grid from the origin corner of the plot",
    sim = list(plot_dim = list(c(110, 90))),
    param = list(quad_dim = c(25, 25), quad_grid_tol = 0.3, quad_origin = "corner"),
    check = function(res) {
      q <- readOut(res, "06_quad/quad_pt.gpkg")
      expect_equal(range(q$x_rel_m), c(0, 100))
      expect_equal(range(q$y_rel_m), c(0, 75))
    }),

  list(
    name = "quad_offset",
    description = "quadrat grid offset [10, 5] m from the origin corner",
    sim = list(plot_dim = list(c(100, 100))),
    param = list(quad_dim = c(25, 25), quad_grid_tol = 0.5, quad_origin = c(10, 5)),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_equal(nrow(l3), 2 * nQuad(c(100, 100), c(25, 25), c(10, 5)))
      q <- readOut(res, "06_quad/quad_pt.gpkg")
      expect_equal(min(q$x_rel_m), 10)
      expect_equal(min(q$y_rel_m), 5)
    }),

  list(
    name = "quad_grid_tol_exceeded",
    description = "more of the plot left out of the quadrat grid than `quad_grid_tol`",
    sim = list(plot_dim = list(c(110, 90))),
    param = list(quad_dim = c(25, 25), quad_grid_tol = 0.05),
    error = "grid_tol|tolerance|not a multiple"),

  list(
    name = "quad_rectangular",
    description = "rectangular 50 x 20 m quadrats",
    sim = list(),
    param = list(quad_dim = c(50, 20)),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_equal(nrow(l3), 2 * nQuad(c(100, 100), c(50, 20)))
      expect_equal(unique(l3$quadrat_dim_x_m), 50)
      expect_equal(unique(l3$quadrat_dim_y_m), 20)
    }),

  list(
    name = "quad_whole_plot",
    description = "one plot of one quadrat, with few stems",
    sim = list(n_plot = 1, plot_dim = list(c(20, 20)), plot_n_stem = 5, n_large = 0),
    param = list(),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_equal(nrow(l3), 1)
      expect_true(l3$AGBD_stand_uncertainty > 0)
    }),

  list(
    name = "plot_empty",
    description = "a plot without stems, and a plot with a single stem",
    sim = list(n_plot = 3, plot_n_stem = c(200, 0, 1), plot_dim = list(c(50, 50)),
      n_large = 1),
    param = list(quad_dim = c(25, 25)),
    check = function(res) {
      p <- readOut(res, "07_agb_mc/plot_agb.csv")
      expect_setequal(p$plot_id, c("P1", "P2", "P3"))
      expect_equal(p$agbd_Mg_ha_mc_mean[p$plot_id == "P2"], 0)
      expect_true(p$agbd_Mg_ha_mc_mean[p$plot_id == "P3"] > 0)
    }),

  list(
    name = "plot_no_agbd_stems",
    description = "high `agbd_diam_min_cm`, so many quadrats have no stems",
    sim = list(n_large = 1),
    param = list(agbd_diam_min_cm = 60),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_true(any(l3$AGBD_stand_estimate == 0))
      st <- readOut(res, "05_record_fil/record_status.csv")
      expect_true("AGB only: below diameter threshold" %in% st$status)
    }),

  list(
    name = "utm_two_zones",
    description = "plots with coordinates in two UTM zones, transformed to the most common",
    sim = list(n_plot = 3, plot_epsg = c(32719, 32718, 32719)),
    param = list(),
    check = function(res) {
      poly <- readOut(res, "06_quad/plot_poly.gpkg")
      expect_equal(sf::st_crs(poly)$epsg, 32719L)
      chk <- readOut(res, "06_quad/plot_poly_check.csv")
      expect_true(all(abs(chk$area_diff_pct) < 1))
    }),

  list(
    name = "many_quadrats",
    description = "5 x 5 m quadrats, 400 in each plot",
    sim = list(),
    param = list(quad_dim = c(5, 5)),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_equal(nrow(l3), 2 * 400)
    }),

  list(
    name = "mc_chunks",
    description = paste0("a plot with 12000 stems, split into groups of quadrats ",
      "for error propagation, with stems without a diameter"),
    sim = list(n_plot = 1, plot_n_stem = 12000, prop_no_diam = 0.01),
    param = list(),
    check = function(res) {
      s <- readOut(res, "08_stem_summ/stem_summ.gpkg")
      expect_true(sum(s$diam_imputed) > 50)
      expect_true(all(s$in_quadrat_calc[s$diam_imputed]))
      p <- readOut(res, "07_agb_mc/plot_agb.csv")
      expect_lt(abs(p$diff_pct), 10)
    }),

  # GNSS and plot polygons ---------------------------------------------------

  list(
    name = "polygon_exact",
    description = "`polygon_method` exact",
    sim = list(),
    param = list(polygon_method = "exact")),

  list(
    name = "polygon_affine",
    description = "`polygon_method` affine, with GNSS error and extra points",
    sim = list(gnss_rep = 2, gnss_sd = 0.5, gnss_extra = 4),
    param = list(polygon_method = "affine")),

  list(
    name = "gnss_outlier",
    description = "a gross GNSS outlier in the first plot, removed in the polygon fit",
    sim = list(gnss_rep = 3, gnss_sd = 0.3, gnss_outlier = 1),
    param = list(),
    check = function(res) {
      chk <- readOut(res, "06_quad/plot_poly_check.csv")
      expect_equal(chk$n_gnss_outlier[chk$plot_id == "P1"], 1)
      expect_equal(chk$n_gnss_outlier[chk$plot_id == "P2"], 0)
      expect_true(all(abs(chk$area_diff_pct) < 2))
    }),

  list(
    name = "plot_distorted",
    description = "a corner of the first plot 14 m from its position, polygon area differs",
    sim = list(distort = 10),
    param = list(polygon_method = "exact"),
    warnings = "Fitted polygon area differs",
    warnings_allow = "Simulated plot AGB density differs"),

  list(
    name = "corner_error_residual",
    description = "`corner_error` residual, from repeated GNSS points",
    sim = list(gnss_rep = 3, gnss_sd = 0.5, gnss_extra = 4),
    param = list(corner_error = "residual"),
    check = function(res) {
      expect_true(file.exists(file.path(res$ver_dir, "06_quad", "quad_area_simu.rds")))
      ce <- readOut(res, "06_quad/corner_error.csv")
      expect_true(all(ce$corner_sd_m > 0.2 & ce$corner_sd_m < 1))
    }),

  list(
    name = "corner_error_rms",
    description = "`corner_error` rms, from the RMS errors of the GNSS receiver",
    sim = list(gnss_rep = 2, gnss_sd = 0.5, gnss_rms = TRUE),
    param = list(corner_error = "rms"),
    check = function(res) {
      ce <- readOut(res, "06_quad/corner_error.csv")
      expect_true(all(ce$corner_sd_m > 0))
    }),

  list(
    name = "corner_error_rms_missing",
    description = "`corner_error` rms, but the GNSS points have no RMS errors",
    sim = list(gnss_rep = 2, gnss_sd = 0.5, gnss_rms = FALSE),
    param = list(corner_error = "rms"),
    error = "no GNSS points used in the plot polygon fit have"),

  list(
    name = "corner_error_residual_no_df",
    description = "`corner_error` residual, but only one GNSS point per corner",
    sim = list(gnss_rep = 1),
    param = list(corner_error = "residual", polygon_method = "exact"),
    error = "can't be estimated from the plot polygon fit"),

  list(
    name = "corner_error_numeric",
    description = "`corner_error` as a standard deviation, 2 m",
    sim = list(),
    param = list(corner_error = 2),
    check = function(res) {
      a <- readRDS(file.path(res$ver_dir, "06_quad", "quad_area_simu.rds"))
      expect_equal(ncol(a), res$nsim)
      expect_true(all(apply(a, 1, sd) > 0))
      # Quadrat AGB density is more uncertain than without corner error
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_true(all(l3$AGBD_stand_uncertainty > 0))
    }),

  # Stems --------------------------------------------------------------------

  list(
    name = "messy_stems",
    description = paste0("dead, fallen, broken, missing stems, stems without ",
      "diameter, code, coordinates or name, multi-stemmed trees, palms, lianas, ",
      "repeat measurements, stems outside plots"),
    sim = sim_messy,
    param = list(agbd_diam_min_cm = 10, growth_form_exclude = "liana",
      outside_max_dist_m = 2, stem_allometry = TRUE),
    warnings = warn_messy,
    warnings_allow = c("broken below POM\\) have a diameter",
      "Simulated plot AGB density differs", 
      "multi-stemmed trees have stems with different taxonomic names"),
    check = function(res) {
      st <- readOut(res, "05_record_fil/record_status.csv")$status
      for (i in c("included in AGB density", "included in AGB density, diameter imputed",
        "excluded: no code", "excluded: missing", "excluded: broken below POM",
        "excluded: repeat measurement of stem", "AGB only: dead",
        "AGB only: not standing", "AGB only: below diameter threshold",
        "AGB only: excluded growth form (liana)")) {
        expect_true(i %in% st, info = i)
      }
      s <- readOut(res, "08_stem_summ/stem_summ.gpkg")
      agbd <- readOut(res, "05_record_fil/record_agbd.txt")
      # Dead stems have AGB, but are not in AGB density
      dead <- s$code %in% "DS"
      expect_true(all(is.finite(s$agb_Mg[dead])))
      expect_false(any(as.character(s$record_id[dead]) %in% agbd))
      # Lianas are excluded from AGB density
      expect_false(any(as.character(s$record_id[s$growth_form %in% "liana"]) %in% agbd))
      # Repeat measurements: the measurement at the higher POM is used
      fil <- readOut(res, "05_record_fil/record_fil.txt")
      # Stems without `stem_id` are not repeat measurements
      key <- ifelse(is.na(s$stem_id), NA, paste(s$plot_id, s$stem_id))
      r <- s[!is.na(key) & key %in% key[duplicated(key)] &
        as.character(s$record_id) %in% fil, ]
      expect_equal(nrow(r), 5)
      expect_true(all(r$pom_m == 2.5))
      # Stems without a diameter are imputed, and listed
      imp <- readOut(res, "report/diam_imputed.csv")
      expect_true(nrow(imp) > 0)
      expect_true(all(s$diam_imputed[s$record_id %in% imp$record_id]))
      # Stems of trees with other mapped stems take the tree's coordinates
      expect_true(any(s$xy_from_tree))
      # Trees without coordinates are placed at random within the plot
      un <- readOut(res, "report/tree_unmapped.csv")
      expect_true(nrow(un) > 0)
      expect_true(all(un$location == "plot"))
      un_rec <- s$record_id[is.na(s$x_rel_m) & as.character(s$record_id) %in% agbd &
        !s$xy_from_tree]
      expect_true(all(s$in_quadrat_calc[s$record_id %in% un_rec]))
      # Stems up to 2 m outside the plot are assigned to the nearest quadrat
      out <- readOut(res, "report/stem_outside.csv")
      expect_true(all(out$action[out$dist_m <= 2] == "assigned to nearest quadrat"))
      expect_true(all(out$action[out$dist_m > 2] == "excluded"))
      # Palms use their own allometry
      expect_match(readLines(file.path(res$ver_dir, "report", "processing_choices.md")),
        "oodman", all = FALSE)
    }),

  list(
    name = "messy_stems_exclude",
    description = paste0("as messy_stems, excluding broken stems, stems without ",
      "a diameter, and trees without coordinates, AGB of each stem separately"),
    sim = sim_messy,
    param = list(agbd_diam_min_cm = 10, growth_form_exclude = "liana",
      include_broken = FALSE, missing_diam_method = "exclude",
      unmapped_method = "exclude", multi_stem_method = "stem"),
    warnings = warn_messy,
    warnings_allow = c("broken below POM\\) have a diameter",
      "Simulated plot AGB density differs"),
    check = function(res) {
      s <- readOut(res, "08_stem_summ/stem_summ.gpkg")
      fil <- readOut(res, "05_record_fil/record_fil.txt")
      agbd <- readOut(res, "05_record_fil/record_agbd.txt")
      expect_false(any(is.na(s$diam_cm[as.character(s$record_id) %in% fil])))
      expect_false(any(as.character(s$record_id[grepl("B", s$code)]) %in% agbd))
      expect_false(any(s$diam_imputed))
      # Trees without coordinates are not in quadrat AGB density
      unm <- is.na(s$x_rel_m) & !s$xy_from_tree
      expect_false(any(s$in_quadrat_calc[unm]))
      expect_false(file.exists(file.path(res$ver_dir, "report", "diam_imputed.csv")))
    }),

  list(
    name = "outside_excluded",
    description = "stems up to 8 m outside plots, `outside_max_dist_m` 0, all excluded",
    sim = list(prop_outside = 0.05, outside_dist = 8),
    param = list(outside_max_dist_m = 0),
    warnings = "`stem\\$x_rel_m` must be >= 0",
    warnings_allow = "Simulated plot AGB density differs",
    check = function(res) {
      out <- readOut(res, "report/stem_outside.csv")
      expect_true(nrow(out) > 0)
      expect_true(all(out$action == "excluded"))
      s <- readOut(res, "08_stem_summ/stem_summ.gpkg")
      expect_false(any(s$in_quadrat_calc[s$record_id %in% out$record_id]))
    }),

  list(
    name = "dates_year_only",
    description = "measurement dates with a resolution of a year",
    sim = list(date_res = "YYYY"),
    check = function(res) {
      cd <- readOut(res, "report/census_dates.csv")
      expect_true(all(cd$census_date_res == "YYYY"))
    }),

  # Taxonomy and wood density ------------------------------------------------

  list(
    name = "wd_field",
    description = "local wood density with the GWDD, taxon table, single samples",
    sim = list(n_wd_taxa = 30, n_wd_single = 5, taxon = TRUE, prop_no_taxon = 0.02),
    param = list(wd_method = "field"),
    check = function(res) {
      wd <- readOut(res, "02_wd/stem_wd.csv")
      expect_false(anyNA(wd$meanWD))
      expect_false(anyNA(wd$sdWD))
      expect_true(all(wd$meanWD > 0))
    }),

  list(
    name = "wd_local",
    description = "local wood density only, other taxa from genus, family, dataset",
    sim = list(n_wd_taxa = 40, n_wd_single = 5, prop_no_taxon = 0.02),
    param = list(wd_method = "local"),
    check = function(res) {
      wd <- readOut(res, "02_wd/stem_wd.csv")
      expect_false(anyNA(wd$meanWD))
      expect_false(anyNA(wd$sdWD))
      expect_true(all(c("species", "dataset") %in% wd$levelWD))
    }),

  list(
    name = "wd_field_no_data",
    description = "`wd_method` field without wood density measurements",
    sim = list(),
    param = list(wd_method = "field"),
    error = "there are no wood density measurements"),

  # Height and AGB allometry -------------------------------------------------

  list(
    name = "height_custom",
    description = "published height-diameter model with parameter covariance",
    sim = list(),
    param = list(height_method = "custom", height_custom = hd_custom),
    check = function(res) {
      h <- readOut(res, "03_height/stem_height.csv")
      expect_true(all(h$height_m_pred > 0 & h$height_m_pred < 60))
      expect_true(file.exists(file.path(res$ver_dir, "03_height", "height_mod.rds")))
      # Repeating AGB error propagation and the steps after it reads the 
      # height model from file, and gives the same quadrat AGB density
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      opt <- options(inv.nsim = res$nsim)
      on.exit(options(opt), add = TRUE)
      utils::capture.output(suppressMessages(runSite(res$p_file, from = "07_agb_mc",
        batch = TRUE)))
      expect_equal(readOut(res, "L3", "_quad\\.gpkg$")$AGBD_stand_estimate,
        l3$AGBD_stand_estimate)
    }),

  list(
    name = "agb_custom_stem_allometry",
    description = paste0("custom AGB allometry for the site, palms with a ",
      "custom allometry for stems"),
    sim = list(prop_palm = 0.1, palm_allometry = "palms_local"),
    param = list(height_method = "custom", height_custom = hd_custom,
      agb_method = "custom", agb_custom = agb_custom_eq, stem_allometry = TRUE,
      stem_allometry_custom = list(palms_local = list(
        formula = "a * D^b", parameters = list(a = 0.035, b = 2.75), sigma = 0.59,
        link = "log", units = "kg", reference = "Made up palm allometry")))),

  list(
    name = "agb_custom_draws",
    description = "custom AGB allometry with sets of parameter values from a file",
    sim = list(),
    files = function(dir) {
      f <- file.path(dir, "agb_draws.csv")
      set.seed(1)
      write.csv(data.frame(a = rnorm(200, 0.0632, 0.002), b = rnorm(200, 0.976, 0.005)),
        f, row.names = FALSE)
      list(agb_draws.csv = f)
    },
    param = list(height_method = "custom", height_custom = hd_custom,
      agb_method = "custom",
      agb_custom = modifyList(agb_custom_eq, list(parameters = NULL,
        draws = "L0:agb_draws.csv")))),

  list(
    name = "agb_custom_identity",
    description = "custom AGB allometry of D only, identity link, in Mg",
    sim = list(),
    param = list(agb_method = "custom", agb_custom = list(
      formula = "a * D^b", parameters = list(a = 0.0001, b = 2.5), sigma = 0.05,
      link = "identity", units = "Mg", reference = "Made up")),
    warnings_allow = "Simulated plot AGB density differs"),

  list(
    name = "agb_custom_needs_height",
    description = "custom AGB allometry using height, with regional height",
    sim = list(),
    param = list(agb_method = "custom", agb_custom = agb_custom_eq),
    error = "need a height-diameter model"),

  list(
    name = "height_field",
    description = "local Bayesian height-diameter model fitted with brms",
    needs = "brms",
    sim = list(n_height = 150),
    param = list(height_method = "field"),
    check = function(res) {
      comp <- readOut(res, "03_height/height_mod_comp.csv")
      expect_equal(sum(comp$used), 1)
      expect_true(all(comp$bayes_rhat_max[comp$used] <= 1.05))
    }),

  list(
    name = "height_field_no_data",
    description = "`height_method` field without height measurements",
    sim = list(),
    param = list(height_method = "field"),
    error = "there are no height measurements"),

  list(
    name = "height_field_too_few",
    description = "`height_method` field with 10 height measurements",
    sim = list(n_height = 10),
    param = list(height_method = "field"),
    error = "only 10 height measurements with a diameter"),

  # Taper --------------------------------------------------------------------

  list(
    name = "taper_cushman2021",
    description = "taper correction of stems measured above 1.3 m, palms not corrected",
    sim = list(prop_high_pom = 0.2, prop_palm = 0.05, n_repeat = 3),
    param = list(taper_method = "cushman2021", stem_allometry = TRUE),
    check = function(res) {
      h <- readOut(res, "03_height/stem_height.csv")
      s <- res$sim$stem
      i <- match(h$record_id, s$record_id)
      high <- s$pom_m[i] > 1.3 & !is.na(s$diam_cm[i]) & s$growth_form[i] != "palm"
      expect_true(all(h$diam_cm_taper[high] >= s$diam_cm[i][high]))
      expect_true(any(h$diam_cm_taper[high] > s$diam_cm[i][high]))
      low <- s$pom_m[i] <= 1.3 | s$growth_form[i] == "palm"
      expect_equal(h$diam_cm_taper[low %in% TRUE], s$diam_cm[i][low %in% TRUE])
    }),

  list(
    name = "taper_cushman2014_species",
    description = "Cushman et al. (2014) taper with species terms",
    sim = list(prop_high_pom = 0.2),
    param = list(taper_method = "cushman2014",
      taper_species = list("Virola sebifera" = 0.05))),

  list(
    name = "taper_custom",
    description = "custom taper model",
    sim = list(prop_high_pom = 0.2),
    param = list(taper_method = "custom", taper_custom = list(
      formula = "a + b1 * log(D) + b2 * log(HOM) + b3 * log(WD)",
      parameters = list(a = 0.151, b1 = -0.025, b2 = -0.02, b3 = -0.021),
      reference = "Cushman et al. (2021), Model 1"))),

  # Diameter measurement error -----------------------------------------------

  list(
    name = "diam_error_field_large",
    description = "250 repeat measurements, large errors estimated, unusable pairs",
    sim = list(n_dup = 250, n_dup_gross = 12, dup_bad = "pom"),
    param = list(diam_error = "field"),
    warnings = "repeat diameter measurements have a different `pom_m` to the original",
    warnings_allow = "trees are larger than the largest repeat diameter",
    check = function(res) {
      de <- readOut(res, "07_agb_mc/diam_error.csv")
      expect_true(de$large_estimated)
      expect_true(de$a > 0)
      dup <- readOut(res, "report/diam_dup.csv")
      expect_true(all(c("used", "excluded: different POM") %in% dup$status))
      # Gross errors of 3-8 cm are estimated as large errors
      expect_gte(sum(dup$prob_large > 0.5, na.rm = TRUE), 6)
      expect_true(file.exists(file.path(res$ver_dir, "report", "07_diam_error.png")))
    }),

  list(
    name = "diam_error_dup_unmatched",
    description = "a repeat diameter measurement of a stem which is not in the stem table",
    sim = list(n_dup = 60, dup_bad = "stem"),
    param = list(diam_error = "field"),
    error = "repeat diameter measurements have a `plot_id` and `stem_id` which are not in"),

  list(
    name = "diam_error_field_small",
    description = "60 repeat measurements, large errors from Chave et al. (2004)",
    sim = list(n_dup = 60),
    param = list(diam_error = "field"),
    warnings_allow = "trees are larger than the largest repeat diameter",
    check = function(res) {
      de <- readOut(res, "07_agb_mc/diam_error.csv")
      expect_false(de$large_estimated)
      expect_equal(de$p_large, 0.05)
    }),

  list(
    name = "diam_error_field_too_few",
    description = "10 repeat measurements, too few, Chave et al. (2004) used",
    sim = list(n_dup = 10),
    param = list(diam_error = "field"),
    warnings = "Only 10 repeat diameter measurements",
    check = function(res) {
      expect_false(file.exists(file.path(res$ver_dir, "07_agb_mc", "diam_error.csv")))
    }),

  list(
    name = "diam_error_numeric",
    description = "`diam_error` as a standard deviation, 0.5 cm",
    sim = list(),
    param = list(diam_error = 0.5)),

  list(
    name = "diam_error_none",
    description = "`diam_error` none",
    sim = list(),
    param = list(diam_error = "none")),

  # Field subplots and crowns ------------------------------------------------

  list(
    name = "subplots",
    description = paste0("subplot table, trees without coordinates placed in ",
      "their subplot, stems with the wrong subplot, subplots missing"),
    sim = list(subplot_dim = c(20, 20), prop_tree_no_xy = 0.05,
      prop_wrong_subplot = 0.02, n_subplot_drop = 2),
    param = list(),
    warnings = "field subplots in 'stem' are missing from 'subplot'",
    check = function(res) {
      un <- readOut(res, "report/tree_unmapped.csv")
      expect_true("field subplot, from subplot table" %in% un$location)
      sub_un <- un[un$location == "field subplot, from subplot table", ]
      expect_true(all(sub_un$x_max - sub_un$x_min == 20))
      out <- readOut(res, "report/stem_outside_subplot.csv")
      expect_true(all(c("outside subplot bounds", "subplot not in subplot table") %in%
        out$issue))
      expect_true(file.exists(file.path(res$ver_dir, "report", "06_subplot_map.png")))
      expect_true(file.exists(file.path(res$ver_dir, "report",
        "07_subplot_unmapped_map.png")))
    }),

  list(
    name = "subplots_no_table",
    description = "subplot IDs without a subplot table, bounds from mapped stems",
    sim = list(subplot_dim = c(50, 50), subplot_table = FALSE, prop_tree_no_xy = 0.05),
    param = list(),
    check = function(res) {
      un <- readOut(res, "report/tree_unmapped.csv")
      expect_true(all(un$location == "field subplot, from stems with coordinates"))
      expect_false(file.exists(file.path(res$ver_dir, "report", "06_subplot_map.png")))
    }),

  list(
    name = "crown",
    description = "crown-distributed AGB density",
    sim = list(prop_multi = 0.1, prop_tree_no_xy = 0.02),
    param = list(crown_method = "custom", crown_custom = crown_custom),
    check = function(res) {
      l3 <- readOut(res, "L3", "_quad\\.gpkg$")
      expect_true(all(c("AGBD_crown_estimate", "AGBD_crown_ci_upper") %in% names(l3)))
      expect_false(anyNA(l3$AGBD_crown_estimate))
      expect_true(file.exists(file.path(res$ver_dir, "report", "07_crown_map.png")))
    })
)
names(scenarios) <- vapply(scenarios, `[[`, character(1), "name")

#' Read an output of a run
#'
#' @param res result of `runScenario()`
#' @param path path of the file, relative to the outputs of the run. If
#'     `pattern` is given, the directory containing the file
#' @param pattern optional regular expression matching the file name
#'
#' @return data frame from a .csv file, sf object from a .gpkg file,
#'     character vector from a .txt file
#'
readOut <- function(res, path, pattern = NULL) {
  f <- file.path(res$ver_dir, path)
  if (!is.null(pattern)) {
    f <- list.files(f, pattern, full.names = TRUE)
    if (length(f) != 1) stop("Expected one file matching ", pattern, " in ", path)
  }
  if (!file.exists(f)) stop("Output not found: ", f)
  switch(tools::file_ext(f),
    # Plot IDs are character, even if they look like numbers
    csv = read.csv(f, colClasses = if ("plot_id" %in% names(read.csv(f, nrows = 1))) {
      c(plot_id = "character")
    } else NA),
    gpkg = sf::st_read(f, quiet = TRUE),
    txt = readLines(f),
    stop("Don't know how to read ", f))
}

#' Run the pipeline on a scenario
#'
#' @param sc scenario, an item of `scenarios`
#' @param dir directory for the simulated site and the outputs, replaced if
#'     it exists
#' @param nsim number of simulations in AGB error propagation, see
#'     `options(inv.nsim = )` in ./run.R
#' @param quiet logical, if TRUE messages of the run are not shown
#' @param p_file optional parameters file of a site already written, e.g. by
#'     `runSiteVariant()`. If given, no site is simulated
#'
#' @return list with the scenario `sc`, the simulated tables `sim`, the
#'     parameters file `p_file`, the outputs directory `ver_dir`, the value of
#'     `runSite()` `run`, the `error` message if the run failed, the
#'     `warnings` given, `nsim`, and the run time `secs`
#'
runScenario <- function(sc, dir, nsim = 50, quiet = TRUE, p_file = NULL) {
  sim <- NULL
  if (is.null(p_file)) {
    unlink(dir, recursive = TRUE)
    dir.create(dir, recursive = TRUE)
    sim <- do.call(simSite, sc$sim)
    files <- if (!is.null(sc$files)) sc$files(dir) else list()
    # A scenario without `param` uses the default parameters
    p_file <- simSiteWrite(sim, dir, if (is.null(sc$param)) list() else sc$param, files)
  }

  opt_old <- options(inv.nsim = nsim)
  on.exit(options(opt_old), add = TRUE)
  warn <- character(0)
  t0 <- Sys.time()
  run <- NULL
  err <- tryCatch({
    run <- withCallingHandlers(
      if (quiet) {
        # Steps also print tables and messages of sf to the console
        utils::capture.output(r <- suppressMessages(
          runSite(p_file, clean = TRUE, batch = TRUE)))
        r
      } else {
        runSite(p_file, clean = TRUE, batch = TRUE)
      },
      warning = function(w) {
        warn <<- c(warn, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    NA_character_
  }, error = function(e) conditionMessage(e))

  list(sc = sc, sim = sim, p_file = p_file,
    ver_dir = file.path(dir, "out"),
    run = run, error = err, warnings = unique(warn), nsim = nsim,
    secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

#' Check the warnings given by a run
#'
#' @param res result of `runScenario()`
#'
#' @return list with `missing`, expected warnings which were not given, and
#'     `unexpected`, warnings which were not expected or allowed
#'
checkWarnings <- function(res) {
  w <- res$warnings
  # Packages built under another version of R, and the WFO API not
  # answering, are not problems of the pipeline. Without the API,
  # `correctTaxo()` uses the WFO cache, which has all simulated names, see
  # `simTaxa()`
  w <- w[!grepl("was built under R version|WFO API unreachable", w)]
  # `[[`, as `$` would partially match `warnings_allow`
  expected <- as.character(res$sc[["warnings"]])
  allowed <- c(expected, res$sc[["warnings_allow"]])
  ok <- vapply(w, function(x) any(vapply(allowed, grepl, logical(1), x = x)), logical(1))
  list(
    missing = expected[!vapply(expected, function(p) any(grepl(p, w)), logical(1))],
    unexpected = w[!ok])
}

#' Check properties which every run must have
#'
#' @param res result of `runScenario()` or `runSiteVariant()`, of a run 
#'     which did not fail
#'
checkRun <- function(res) {
  v <- res$ver_dir
  # The formatted tables of the run, so that the checks also apply to runs on
  # real sites, see `runSiteVariant()`
  sim <- list(
    stem = read.csv(file.path(v, "fmt", "stem.csv"),
      colClasses = c(record_id = "integer", plot_id = "character")),
    plot = read.csv(file.path(v, "fmt", "plot.csv"), 
      colClasses = c(plot_id = "character")))

  # L1, L2, L3 datasets with their parameters and metadata
  for (i in c("L1", "L2", "L3")) {
    expect_true(all(c("param.yaml", "ro-crate-metadata.json") %in%
      list.files(file.path(v, i))), info = i)
  }

  # Stem selection: stems in AGB density have AGB, stems with AGB are a
  # subset of the stem table
  fil <- readOut(res, "05_record_fil/record_fil.txt")
  agbd <- readOut(res, "05_record_fil/record_agbd.txt")
  expect_true(all(agbd %in% fil))
  expect_true(all(fil %in% as.character(sim$stem$record_id)))
  stem_agb <- readOut(res, "04_agb_stem/stem_agb.csv")
  expect_equal(nrow(stem_agb), nrow(sim$stem))
  has_d <- as.character(sim$stem$record_id[!is.na(sim$stem$diam_cm)])
  a <- stem_agb$agb_Mg[as.character(stem_agb$record_id) %in% intersect(fil, has_d)]
  expect_true(all(is.finite(a) & a >= 0))

  # Stem summary: one row per stem record, stems in quadrat AGB density are
  # used to estimate AGB density, and are in a quadrat or placed at random
  s <- readOut(res, "08_stem_summ/stem_summ.gpkg")
  expect_equal(nrow(s), nrow(sim$stem))
  expect_true(all(as.character(s$record_id[s$in_quadrat_calc]) %in% agbd))
  mc <- readOut(res, "07_agb_mc/stem_agb_mc.csv")
  expect_setequal(as.character(mc$record_id), fil)
  expect_true(all(mc$agb_Mg_sd[is.finite(mc$agb_Mg_mean)] >= 0))

  # Quadrats: every simulation, no missing values, intervals ordered
  l3 <- readOut(res, "L3", "_quad\\.gpkg$")
  quad_sim <- readOut(res, "07_agb_mc/quad_agb_mc.csv")
  expect_true(nrow(l3) > 0)
  expect_equal(as.vector(table(paste(quad_sim$plot_id, quad_sim$quadrat_id))),
    rep(res$nsim, nrow(l3)))
  expect_false(anyNA(quad_sim$agbd_Mg_ha))
  agbd_col <- c("AGBD_stand_estimate", "AGBD_stand_median", "AGBD_stand_uncertainty",
    "AGBD_stand_ci_lower", "AGBD_stand_ci_upper", "Quadrat_area")
  l3_df <- sf::st_drop_geometry(l3)
  expect_false(anyNA(l3_df[, agbd_col]))
  expect_true(all(l3_df[, agbd_col] >= 0))
  expect_true(all(l3$Quadrat_area > 0))
  eps <- 1e-8
  expect_true(all(l3$AGBD_stand_ci_lower <= l3$AGBD_stand_median + eps &
    l3$AGBD_stand_median <= l3$AGBD_stand_ci_upper + eps))
  expect_true(all(l3$AGBD_stand_ci_lower <= l3$AGBD_stand_estimate + eps &
    l3$AGBD_stand_estimate <= l3$AGBD_stand_ci_upper + eps))
  # Quadrats are within the fitted plot polygons, so their area is at most
  # that of the polygons
  poly <- readOut(res, "06_quad/plot_poly_check.csv")
  expect_true(sum(l3$Quadrat_area) <= sum(poly$area_ha_poly) * 1.001)
  # Census date of a quadrat is within the dates of its stems
  d <- sim$stem$measurement_date
  if (length(d) > 0) {
    cd <- l3$Census_date[!is.na(l3$Census_date)]
    expect_true(all(cd >= min(d) & cd <= max(d)))
  }
  # Quadrats of stems in quadrat AGB density are in the L3 dataset
  q_stem <- s$quadrat_id[s$in_quadrat_calc & !is.na(s$quadrat_id)]
  expect_true(all(q_stem %in% l3$Quadrat_name))
  # Plots: one row per plot with quadrats
  p <- readOut(res, "07_agb_mc/plot_agb.csv")
  expect_setequal(p$plot_id, unique(l3$Plot_name))
  expect_true(all(is.finite(p$agbd_Mg_ha_mc_mean)))

  # Crown allocation moves AGB among quadrats of a plot, without changing
  # plot AGB
  if ("AGBD_crown_estimate" %in% names(l3)) {
    agb_stem <- tapply(l3$AGBD_stand_estimate * l3$Quadrat_area, l3$Plot_name, sum)
    agb_crown <- tapply(l3$AGBD_crown_estimate * l3$Quadrat_area, l3$Plot_name, sum)
    expect_equal(agb_crown, agb_stem, tolerance = 1e-6)
  }

  # Report tables, and every figure listed in figures.csv
  rep_dir <- file.path(v, "report")
  expect_true(all(c("site_summary.csv", "plot_summary.csv", "census_dates.csv",
    "processing_choices.csv", "processing_choices.md", "figures.csv") %in%
    list.files(rep_dir)))
  figs <- read.csv(file.path(rep_dir, "figures.csv"))
  expect_true(all(file.exists(file.path(rep_dir, figs$file))))
  ss <- read.csv(file.path(rep_dir, "site_summary.csv"))
  expect_true(nrow(ss) > 0)
}

#' Run testthat expectations, collecting their results
#'
#' Used to check a scenario outside `test_that()`, see 
#' ./tests/sim/run_scenarios.R. Failed expectations don't stop the others
#'
#' @param code code with expectations
#'
#' @return list of expectations, and of errors which stopped `code`
#'
collectExpectations <- function(code) {
  out <- list()
  tryCatch(
    withCallingHandlers(code, expectation = function(e) {
      out[[length(out) + 1]] <<- e
      invokeRestart("continue_test")
    }),
    error = function(e) {
      out[[length(out) + 1]] <<- e
    })
  out
}

#' Check a run of a scenario: its error or warnings, the properties every
#' run must have, and the checks of the scenario
#'
#' @param res result of `runScenario()`
#'
checkScenario <- function(res) {
  sc <- res$sc
  if (!is.null(sc$error)) {
    expect_false(is.na(res$error), info = "the run should fail")
    if (!is.na(res$error)) {
      expect_match(res$error, sc$error)
    }
    return(invisible())
  }
  expect(is.na(res$error), paste0("The run failed: ", res$error))
  if (!is.na(res$error)) {
    return(invisible())
  }
  w <- checkWarnings(res)
  expect(length(w$missing) == 0, paste0("Expected warnings not given: ",
    paste(w$missing, collapse = " | ")))
  expect(length(w$unexpected) == 0, paste0("Unexpected warnings: ",
    paste(w$unexpected, collapse = " | ")))
  checkRun(res)
  if (!is.null(sc$check)) {
    sc$check(res)
  }
}

# Real sites ----------------------------------------------------------------

# Options of param.yaml to run on a real site, each replacing the parameters
# of its param.yaml, see `runSiteVariant()` and ./tests/sim/run_scenarios.R.
# Real data have their own problems, so warnings are reported, but don't
# fail a variant. Some variants need optional tables, e.g. "wd_local" needs
# wd.csv, and fail if the site does not supply them
site_variants <- list(
  as_is = list(description = "parameters of the site", param = list()),
  polygon_exact = list(description = "`polygon_method` exact",
    param = list(polygon_method = "exact")),
  polygon_affine = list(description = "`polygon_method` affine",
    param = list(polygon_method = "affine")),
  quad_corner = list(description = "quadrat grid from the origin corner",
    param = list(quad_origin = "corner")),
  quad_20 = list(description = "20 x 20 m quadrats",
    param = list(quad_dim = c(20, 20))),
  exclude_all = list(
    description = paste0("exclude broken stems, stems without a diameter, trees ",
      "without coordinates, AGB of each stem separately"),
    param = list(include_broken = FALSE, missing_diam_method = "exclude",
      unmapped_method = "exclude", multi_stem_method = "stem")),
  agbd_diam_min_10 = list(description = "`agbd_diam_min_cm` 10",
    param = list(agbd_diam_min_cm = 10)),
  diam_error_none = list(description = "`diam_error` none",
    param = list(diam_error = "none")),
  diam_error_numeric = list(description = "`diam_error` 0.5 cm",
    param = list(diam_error = 0.5)),
  corner_error_numeric = list(description = "`corner_error` 1 m",
    param = list(corner_error = 1)),
  corner_error_residual = list(description = "`corner_error` residual",
    param = list(corner_error = "residual")),
  taper_cushman2021 = list(description = "`taper_method` cushman2021",
    param = list(taper_method = "cushman2021")),
  height_custom = list(description = "published height-diameter model",
    param = list(height_method = "custom", height_custom = hd_custom)),
  crown = list(description = "crown-distributed AGB density",
    param = list(crown_method = "custom", crown_custom = crown_custom)),
  wd_field = list(description = "`wd_method` field, needs wd.csv",
    param = list(wd_method = "field")),
  wd_local = list(description = "`wd_method` local, needs wd.csv",
    param = list(wd_method = "local")),
  height_field = list(description = "`height_method` field, needs height.csv",
    param = list(height_method = "field"), needs = "brms")
)

#' Run the pipeline on a real site, with some parameters changed
#'
#' The acquisition's format script and parameters are copied to `dir`, laid
#' out as in ./site_config/, with the outputs in `dir`/out/. The raw data are not
#' copied or changed: `dir`/L0/<version> links to the raw data of the 
#' site, and the WFO cache of the site is copied, as ./01_taxa.R writes to it.
#'
#' @param p_file parameters file of the site, e.g. 
#'     ./site_config/Bicuar/2024/v1/param.yaml
#' @param variant item of `site_variants`, with `param`, parameters which
#'     replace those in `p_file`. A NULL value removes a parameter
#' @param dir directory for the outputs, replaced if it exists
#' @param nsim,quiet see `runScenario()`
#'
#' @return as `runScenario()`, with `sc` the variant, and without `sim`
#'
runSiteVariant <- function(p_file, variant, dir, nsim = 50, quiet = TRUE) {
  p <- yaml::read_yaml(p_file)
  acq_dir <- dirname(dirname(p_file))
  raw_in <- normalizePath(p$raw_dir, mustWork = TRUE)

  unlink(dir, recursive = TRUE)
  acq_new <- file.path(dir, "site_config", basename(dirname(acq_dir)), basename(acq_dir))
  dir.create(file.path(acq_new, "v1"), recursive = TRUE)
  dir.create(file.path(dir, "L0"))
  file.symlink(raw_in, file.path(dir, "L0", basename(p$raw_dir)))
  # The WFO cache is kept with the outputs of the site, else one may be
  # supplied with the raw data, see `wfoCacheLoad()` in ./run.R. It is copied
  # to the outputs of the variant
  wfo <- c(file.path(p$out_dir, "01_taxa", "wfo_cache.csv"),
    file.path(c(p$raw_dir, dirname(p$raw_dir), dirname(dirname(p$raw_dir))),
      "wfo_cache.csv"))
  wfo <- wfo[file.exists(wfo)]
  if (length(wfo) > 0) {
    dir.create(file.path(dir, "out", "01_taxa"), recursive = TRUE)
    file.copy(wfo[1], file.path(dir, "out", "01_taxa", "wfo_cache.csv"))
  }
  file.copy(list.files(acq_dir, "\\.R$", full.names = TRUE), acq_new)

  p$out_dir <- file.path(dir, "out")
  p$raw_dir <- file.path(dir, "L0", basename(p$raw_dir))
  p$opt_s3 <- FALSE
  p <- modifyList(p, variant$param)
  p_new <- file.path(acq_new, "v1", "param.yaml")
  yaml::write_yaml(p, p_new)

  sc <- c(variant, list(name = basename(dir)))
  res <- runScenario(sc, dir, nsim = nsim, quiet = quiet, p_file = p_new)
  res
}
