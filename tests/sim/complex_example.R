# A simulated site which uses as many options of param.yaml and as much
# auxiliary data as possible, to test the limits of the pipeline and the app
# Last updated: 2026-12-04

# Writes the raw data, a format script and param.yaml to `--out`, by default
# ./dat/sim/complex/, laid out as a real site, see `simSiteWrite()` in
# ./tests/sim/simSite.R. With `--run`, runs the pipeline on it. From the
# repository root:
#   Rscript tests/sim/complex_example.R
#   Rscript tests/sim/complex_example.R --run --nsim=50
#   Rscript tests/sim/complex_example.R --out=./dat/sim/complex2 --run
#   Rscript tests/sim/complex_example.R --run --height=field
#   Rscript tests/sim/complex_example.R --run --brms
#
# `--height` is the height method: "custom" (default), a published model with
# the covariance of its parameters, "field", a model fitted to the height
# table with brms, which is slow, or "regional".
# `--brms` gives the crown area allometry and the allometry of lianas as
# models fitted with brms, in place of equations. The two models are fitted 
# to made up data the first time, which takes a few minutes, and kept in 
# `<out>_brms/`, e.g. ./dat/sim/complex_brms/.
#
# To use it in the app, upload ./dat/sim/complex/site_config/Complex/2025/v1/param.yaml
# on the Data page, then the tables in ./dat/sim/complex/L0/v1/. The tables
# are written as a user of the app might give them, and are read by the
# format script of the app, `appFmt()` in ./app/fmt.R, also with `--run`.
#
# Files in ./dat/sim/complex/alt/ test other paths through the app:
#   pt_lonlat.csv - the GNSS points as longitude and latitude, to upload in
#     place of pt.csv
#   param_problems.yaml - the parameters with entries the app can't use,
#     which it lists and ignores: an unknown parameter, values which are not
#     valid, a model which can't be read, a method without its model
#   stem_missing_columns.csv - a stem table without `diam_cm` and `code`,
#     which is refused
#   stem_bad_values.csv - a stem table with text in `diam_cm`, and codes
#     with a letter which is not a code and in lower case, which the Stem
#     selection page points out. Refused when the data are checked
#   taxon_missing_names.csv - a taxon table without some names of the stem
#     table, refused when the data are checked
#   draws_bad.csv - a file of draws with a column of text, refused
#   not_a_model.rds - an .rds file which is not a model fitted with brms,
#     refused
#
# What it covers:
#   Plots - five plots of four shapes, with numeric IDs, different minimum
#     diameters, in two UTM zones, rotated, one distorted
#   Plot points - three GNSS measurements of each corner with error, points
#     which are not corners, one gross outlier, RMS errors of the receiver
#   Stems - dead, fallen, broken, missing stems, stems without diameter,
#     code, coordinates, name or IDs, stems below the minimum diameter, stems
#     outside plots, multi-stemmed trees, stems measured twice, stems measured
#     above 1.3 m, palms, lianas, stranglers, tree ferns, year-only dates in
#     one plot, codes which are not implemented (I, H)
#   Names - names not known to World Flora Online, left to be matched by
#     hand in the app, a morphospecies, a genus alone, a name in upper case,
#     names without a genus in the taxon table, one with only its family
#   Files - as a user might give them: a byte order mark, spaces around
#     values, logical columns as Yes and No, dates as text (YYYY-MM-DD, and
#     YYYY in one plot), columns which are not in the template, tables 
#     without `record_id`, `site_id`, `acquisition_id` and other optional 
#     columns, accented characters
#   Auxiliary tables - height, wood density (some taxa with one sample),
#     taxon, repeat diameter measurements (with gross errors and unusable
#     pairs), field subplots (some missing, some stems in the wrong subplot)
#   Parameters - rectangular quadrats offset from the origin corner, affine
#     plot polygons, corner error from the receiver RMS, stems outside
#     assigned to quadrats, wood density from field data and the GWDD, names
#     from the taxon table, a custom height-diameter model with parameter
#     covariance, a custom taper model with species terms, a custom AGB
#     allometry with parameter draws from a file, five allometries for
#     stems (built in, log and identity links, kg and Mg, D only and D, H
#     and WD, with parameter covariance), a crown area allometry, diameter
#     error from repeat measurements, tree-level AGB of multi-stemmed trees,
#     trees without coordinates placed at random. With `--brms`, a linear and
#     a non-linear model fitted with brms

suppressPackageStartupMessages(source("./run.R"))
source("./tests/sim/simSite.R")
source("./app/fmt.R")

args <- commandArgs(trailingOnly = TRUE)
argVal <- function(name, default) {
  x <- sub(paste0("^--", name, "="), "", args[startsWith(args, paste0("--", name, "="))])
  if (length(x) == 0) default else x
}
out <- argVal("out", "./dat/sim/complex")
nsim <- as.integer(argVal("nsim", 50))
height_method <- match.arg(argVal("height", "custom"), c("custom", "field", "regional"))
use_brms <- "--brms" %in% args

sim <- simSite(
  seed = 42,
  site_id = "Complex",
  acquisition_id = "2025",
  n_plot = 5,
  plot_prefix = "",
  plot_dim = list(c(100, 100), c(200, 100), c(130, 90), c(60, 240), c(100, 100)),
  stem_density = 450,
  rotation = c(0, 20, 75, 140, 290),
  plot_epsg = c(32719L, 32719L, 32719L, 32718L, 32718L),
  gnss_rep = 3,
  gnss_sd = 1.5,
  gnss_extra = 4,
  gnss_outlier = 1,
  gnss_rms = TRUE,
  distort = 3,
  meas_diam_min_cm = 10,
  prop_multi = 0.15,
  prop_below_min = 0.05,
  n_large = 8,
  prop_dead = 0.04,
  prop_fallen = 0.02,
  prop_broken = 0.03,
  prop_broken_below = 0.01,
  prop_missing = 0.01,
  prop_no_code = 0.01,
  prop_no_diam = 0.02,
  prop_no_xy = 0.3,
  prop_tree_no_xy = 0.04,
  prop_outside = 0.02,
  outside_dist = 4,
  prop_high_pom = 0.15,
  prop_palm = 0.08,
  palm_allometry = "palms_local",
  prop_liana = 0.03,
  prop_no_taxon = 0.02,
  prop_no_id = 0.02,
  n_repeat = 8,
  n_height = 400,
  n_wd_taxa = 40,
  n_wd_single = 6,
  taxon = TRUE,
  n_dup = 250,
  n_dup_gross = 12,
  dup_bad = "pom",
  subplot_dim = c(20, 20),
  n_subplot_drop = 3,
  prop_wrong_subplot = 0.02)

# Plots with different minimum diameters, at and below `agbd_diam_min_cm`.
# The largest allowed by `valCheck()` is 10 cm
sim$plot$meas_diam_min_cm <- c(10, 5, 10, 2, 1)

# One plot with dates known to the year only
yr <- sim$stem$plot_id == sim$plot$plot_id[3]
sim$stem$measurement_date[yr] <- floor(sim$stem$measurement_date[yr])
sim$stem$measurement_date_res[yr] <- "YYYY"

# More growth forms and allometries of stems
set.seed(42)
st <- sim$stem
tree <- st$growth_form %in% "tree"
palm <- which(st$growth_form %in% "palm")
# Half of the palms use the allometry of Goodman et al. (2013)
st$agb_allometry[sample(palm, length(palm) %/% 2)] <- "goodman2013"
# Lianas have their own allometry, of diameter only
st$agb_allometry[st$growth_form %in% "liana"] <- "liana_local"
# Tree ferns and stranglers
fern <- sample(which(tree), round(0.02 * sum(tree)))
st$growth_form[fern] <- "tree fern"
st$agb_allometry[fern] <- "fern_local"
strangler <- sample(setdiff(which(tree), fern), round(0.01 * sum(tree)))
st$growth_form[strangler] <- "strangler"
# Large trees use an allometry in Mg, with an identity link
big <- which(tree & !is.na(st$diam_cm) & st$diam_cm >= 70)
big <- setdiff(big, c(fern, strangler))
st$agb_allometry[big] <- "large_tree_local"
# Some trees are given Chave et al. (2014) by name, and some an allometry of
# D, H and WD with the covariance of its parameters
rest <- setdiff(which(tree), c(fern, strangler, big))
st$agb_allometry[sample(rest, 50)] <- "chave2014"
st$agb_allometry[sample(setdiff(rest, which(!is.na(st$agb_allometry))), 150)] <- "dry_forest_local"
st$height_allometry <- ifelse(is.na(st$agb_allometry), NA, "Height model of the site")

# Codes which are not implemented
alive <- which(st$code %in% "AS")
odd <- sample(alive, 12)
st$code[odd] <- rep(c("ASI", "ASH"), each = 6)

# Names which are not known to World Flora Online, to be matched by hand in
# the app: made up names, a morphospecies and a genus alone. A name in upper
# case, which is another name to the taxon table
named <- setdiff(which(tree & !is.na(st$taxon_name)), odd)
common <- names(sort(table(st$taxon_name[named]), decreasing = TRUE))
new_name <- sample(named, 60)
st$taxon_name[new_name] <- rep(c("Madeupia inventa", "Nonexistia ficta",
  "Indet sp. 1", sub(" .*", "", common[4]), toupper(common[5]),
  "Pouteria cf. caimito"), each = 10)
st$notes[new_name[1:3]] <- c("\u00e1rbol ca\u00eddo", "pr\u00e8s du layon", "na beira do c\u00f3rrego")
sim$stem <- st

# The taxon table must have every name. The new names, and three others,
# have no family or genus there, and one name has only its family
tx_new <- setdiff(unique(na.omit(st$taxon_name)), sim$taxon$taxon_name)
tx <- sim$taxon[rep(1, length(tx_new)), ]
tx$taxon_name <- tx_new
tx$taxon_family <- tx$taxon_genus <- tx$taxon_species <- NA
sim$taxon <- rbind(sim$taxon, tx)
blank <- sim$taxon$taxon_name %in% common[6:8]
sim$taxon$taxon_family[blank] <- NA
fam <- blank | sim$taxon$taxon_name == common[9]
sim$taxon$taxon_genus[fam] <- NA
sim$taxon$taxon_species[fam] <- NA

# Species terms of the taper model, for the three most common names
taper_sp <- names(sort(table(st$taxon_name[tree]), decreasing = TRUE))[1:3]
taper_species <- setNames(as.list(c(0.02, -0.01, 0.035)), taper_sp)

# Draws of the parameters of the AGB allometry of the site
draws_file <- file.path(tempdir(), "agb_draws.csv")
set.seed(1)
write.csv(data.frame(a = rnorm(400, 0.0632, 0.002), b = rnorm(400, 0.976, 0.005)),
  draws_file, row.names = FALSE)

param <- list(
  quad_dim = c(50, 40),
  quad_origin = c(5, 10),
  quad_grid_tol = 0.75,
  polygon_method = "affine",
  corner_error = "rms",
  corner_outlier_dist_m = 12,
  outside_max_dist_m = 2,
  agbd_diam_min_cm = 10,
  include_broken = TRUE,
  multi_stem_method = "equivalent",
  unmapped_method = "random",
  missing_diam_method = "impute",
  growth_form_exclude = c("liana", "strangler", "tree fern"),
  taxon_method = "table",
  wd_method = "field",
  height_method = height_method,
  height_field = "best",
  height_custom = if (height_method == "custom") list(
    formula = "a * D^b / (k + D^b)",
    parameters = list(a = 57.1, b = 0.73, k = 21.79),
    vcov = list(
      a = list(a = 4, b = 0.001, k = 0.1),
      b = list(a = 0.001, b = 0.0004, k = 0.002),
      k = list(a = 0.1, b = 0.002, k = 1)),
    sigma = 0.181,
    link = "log",
    reference = "Martinez-Cano et al. (2019), covariance made up"),
  taper_method = "custom",
  taper_custom = list(
    formula = "a + b1 * log(D) + b2 * log(HOM) + b3 * log(WD) + SP",
    parameters = list(a = 0.151, b1 = -0.025, b2 = -0.02, b3 = -0.021),
    reference = "Cushman et al. (2021), Model 1, with species terms"),
  taper_species = taper_species,
  agb_method = "custom",
  agb_custom = list(
    formula = "a * (WD * D^2 * H)^b",
    draws = "L0:agb_draws.csv",
    sigma = 0.357,
    link = "log",
    units = "kg",
    reference = "Chave et al. (2014) Eq. 4, draws made up"),
  stem_allometry = TRUE,
  stem_allometry_custom = list(
    palms_local = list(
      formula = "a * D^b",
      parameters = list(a = 0.035, b = 2.75),
      sigma = 0.59,
      link = "log",
      units = "kg",
      reference = "Made up palm allometry"),
    liana_local = list(
      formula = "exp(c0 + c1 * log(D))",
      parameters = list(c0 = -1.484, c1 = 2.657),
      sigma = 0.7,
      link = "log",
      units = "kg",
      reference = "After Schnitzer et al. (2006)"),
    fern_local = list(
      formula = "a + b * H",
      parameters = list(a = 0.5, b = 1.9),
      sigma = 2.5,
      link = "identity",
      units = "kg",
      reference = "Made up tree fern allometry, height only"),
    large_tree_local = list(
      formula = "a * D^2 + b * D",
      parameters = list(a = 0.0011, b = 0.004),
      sigma = 1.2,
      link = "identity",
      units = "Mg",
      reference = "Made up allometry of large trees, in Mg"),
    dry_forest_local = list(
      formula = "exp(la) * (WD * D^2 * H)^b",
      parameters = list(la = -2.9, b = 0.99),
      vcov = list(
        la = list(la = 0.0004, b = -0.00004),
        b = list(la = -0.00004, b = 0.000005)),
      sigma = 0.4,
      link = "log",
      units = "kg",
      reference = "Made up allometry with parameter covariance")),
  crown_method = "custom",
  crown_custom = list(
    formula = "a * D^b",
    parameters = list(a = 0.57, b = 1.34),
    sigma = 0.549,
    link = "log",
    reference = "Martinez-Cano et al. (2019)"),
  diam_error = "field",
  rocrate = list(
    author_name = "Test Author",
    author_email = "test@example.org",
    affiliation = "Test Institute",
    license = "TERMS.md"))

files <- list(agb_draws.csv = draws_file)

# Models fitted with brms, in place of the crown area allometry and the
# allometry of lianas: a linear model of logs, and a non-linear model. Kept
# between runs, as they are slow to fit
if (use_brms) {
  brms_dir <- paste0(sub("/+$", "", out), "_brms")
  dir.create(brms_dir, recursive = TRUE, showWarnings = FALSE)
  crown_file <- file.path(brms_dir, "crown_custom_model.rds")
  liana_file <- file.path(brms_dir, "liana_local_model.rds")
  set.seed(7)
  if (!file.exists(crown_file)) {
    d <- data.frame(dbh_cm = runif(300, 5, 150))
    d$crown_area_m2 <- 0.57 * d$dbh_cm^1.34 * exp(rnorm(300, 0, 0.5))
    saveRDS(brms::brm(log(crown_area_m2) ~ log(dbh_cm), data = d, chains = 2, 
      iter = 1000, refresh = 0, seed = 7), crown_file)
  }
  if (!file.exists(liana_file)) {
    d <- data.frame(dbh_cm = runif(300, 1, 25))
    d$agb_kg <- 0.23 * d$dbh_cm^2.66 * exp(rnorm(300, 0, 0.3))
    saveRDS(brms::brm(
      brms::bf(agb_kg ~ a * dbh_cm^b, a + b ~ 1, nl = TRUE), data = d,
      family = brms::lognormal(),
      prior = c(brms::prior(normal(-1.5, 1), nlpar = "a"), 
        brms::prior(normal(2.5, 0.5), nlpar = "b", lb = 0)),
      chains = 2, iter = 1000, refresh = 0, seed = 7), liana_file)
  }
  files$crown_custom_model.rds <- crown_file
  files$liana_local_model.rds <- liana_file
  param$crown_custom <- list(
    model = "L0:crown_custom_model.rds",
    variables = list(crown_area_m2 = "CA", dbh_cm = "D"),
    reference = "Made up crown area model")
  param$stem_allometry_custom$liana_local <- list(
    model = "L0:liana_local_model.rds",
    variables = list(agb_kg = "AGB", dbh_cm = "D"),
    units = "kg",
    reference = "Made up liana allometry")
}

unlink(out, recursive = TRUE)
p_file <- simSiteWrite(sim, out, param, files = files)
in_dir <- file.path(out, "L0", "v1")

# The tables as a user of the app might give them, read by the format script
# of the app in place of ./tests/sim/01_fmt.R
writeLines(app_fmt_script, file.path(dirname(dirname(p_file)), "01_fmt.R"))

# Decimal years as dates
isoDate <- function(x) {
  yr <- floor(x)
  start <- as.Date(paste0(yr, "-01-01"))
  format(start + round((x - yr) * as.numeric(as.Date(paste0(yr + 1, "-01-01")) - start)))
}
yesNo <- function(x) ifelse(is.na(x), NA, ifelse(x, "Yes", "No"))
writeCsv <- function(x, file, bom = FALSE) {
  con <- file(file.path(in_dir, file), "wb", encoding = "UTF-8")
  if (bom) {
    writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  }
  write.csv(x, con, row.names = FALSE, na = "")
  close(con)
}

# Stems: dates as text, a year alone in the plot with year-only dates, no
# record, site or acquisition IDs, no resolution of dates, spaces around
# some values, columns which are not in the template, a byte order mark
st <- sim$stem
st$measurement_date <- ifelse(yr, as.character(st$measurement_date),
  isoDate(st$measurement_date))
pad <- seq(1, nrow(st), by = 7)
st$taxon_name[pad] <- ifelse(is.na(st$taxon_name[pad]), NA, paste0(" ", st$taxon_name[pad], "  "))
st$code[pad] <- ifelse(is.na(st$code[pad]), NA, paste0(st$code[pad], " "))
st$field_team <- sample(c("A", "B"), nrow(st), replace = TRUE)
st$`Tag colour` <- "blue"
st <- st[, !names(st) %in% c("record_id", "site_id", "acquisition_id", "measurement_date_res")]
writeCsv(st, "stem.csv", bom = TRUE)

# Plots: logical columns as Yes and No, without the optional columns
pl <- sim$plot
lgl <- names(pl)[vapply(pl, is.logical, logical(1))]
lgl <- lgl[vapply(pl[lgl], function(i) any(!is.na(i)), logical(1))]
pl[lgl] <- lapply(pl[lgl], yesNo)
pl <- pl[, names(pl) %in% c(app_tables$plot$need, "notes_plot", "forest_status")]
pl$notes_plot <- c("Parcela de v\u00e1rzea", rep(NA, nrow(pl) - 1))
writeCsv(pl, "plot.csv")

# Repeat measurements without record, site or acquisition IDs
du <- sim$stem_dup
du$measurement_date <- isoDate(du$measurement_date)
writeCsv(du[, !names(du) %in% c("record_id", "site_id", "acquisition_id")], "stem_dup.csv")

# Files which test other paths through the app, see above
alt_dir <- file.path(out, "alt")
dir.create(alt_dir, showWarnings = FALSE)
pt <- sim$pt
ll <- do.call(rbind, lapply(split(seq_len(nrow(pt)), pt$crs_epsg), function(i) {
  xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(pt[i, ],
    coords = c("rover_easting_utm_m", "rover_northing_utm_m"), 
    crs = pt$crs_epsg[i[1]]), 4326))
  data.frame(i = i, longitude = xy[, 1], latitude = xy[, 2])
}))
pt$longitude[ll$i] <- ll$longitude
pt$latitude[ll$i] <- ll$latitude
write.csv(pt[, c("plot_id", "point_id", "corner", "x_rel_m", "y_rel_m", 
  "longitude", "latitude", "rover_easting_rms_m", "rover_northing_rms_m")],
  file.path(alt_dir, "pt_lonlat.csv"), row.names = FALSE, na = "")

p_bad <- yaml::read_yaml(p_file)
p_bad$not_a_parameter <- "something"
p_bad$polygon_method <- "wobbly"
p_bad$quad_dim <- 50
p_bad$diam_error <- -1
p_bad$software_version <- "v99"
p_bad$taper_custom <- list(formula = "a + b1 * log(D", parameters = list(a = 0.151, b1 = -0.025))
p_bad$crown_custom <- NULL
yaml::write_yaml(p_bad, file.path(alt_dir, "param_problems.yaml"))

write.csv(st[, !names(st) %in% c("diam_cm", "code")],
  file.path(alt_dir, "stem_missing_columns.csv"), row.names = FALSE, na = "")
st_bad <- st
st_bad$diam_cm[c(5, 50)] <- c("12,5", "about 30")
st_bad$code[which(st_bad$code == "AS")[1:12]] <- rep(c("ASX", "as"), each = 6)
write.csv(st_bad, file.path(alt_dir, "stem_bad_values.csv"), row.names = FALSE, na = "")
write.csv(sim$taxon[!sim$taxon$taxon_name %in% common[1:3], ],
  file.path(alt_dir, "taxon_missing_names.csv"), row.names = FALSE, na = "")
write.csv(data.frame(a = c("0.06", "0.07"), b = c("high", "low")),
  file.path(alt_dir, "draws_bad.csv"), row.names = FALSE)
saveRDS(list(formula = "a * D^b"), file.path(alt_dir, "not_a_model.rds"))
message("Raw data: ", in_dir, "\nParameters: ", p_file,
  "\nOther files to try in the app: ", alt_dir,
  "\n", nrow(sim$stem), " stem records in ", nrow(sim$plot), " plots")

if ("--run" %in% args) {
  options(inv.nsim = nsim, inv.offline = TRUE, warn = 1)
  runSite(p_file, clean = TRUE, batch = TRUE)
}
