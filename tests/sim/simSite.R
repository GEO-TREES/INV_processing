# Simulated tree inventory data, to test the pipeline on edge cases
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-12-03

# `simSite()` simulates the L0 tables of one acquisition, in the format of
# ./templates/, with arguments to add each kind of problem found in real
# data, e.g. dead stems, stems without coordinates, GNSS outliers. By default
# it gives a clean site. `simSiteWrite()` writes the tables, a format script
# and a parameters file to a directory, laid out as for a real site, so the
# pipeline can be run on it with `runSite()`. See ./tests/sim/scenarios.R
# for the scenarios run by ./tests/test_scenarios.R.
#
# Taxonomic names are taken from the WFO cache of the worked example, so
# that name matching in ./02_taxa.R does not need the WFO API.
#
# Run from the repository root.

#' Empty table with the columns of a template
#'
#' @param spec column spec table, e.g. ./templates/stem_cols.csv
#' @param n number of rows
#'
#' @return data frame with `n` rows of NA, with the columns and classes of
#'     `spec`, in the order of `spec`
#'
simTable <- function(spec, n) {
  out <- lapply(spec$class, function(cl) {
    switch(cl,
      character = rep(NA_character_, n),
      numeric = rep(NA_real_, n),
      integer = rep(NA_integer_, n),
      logical = rep(NA, n),
      POSIXct = as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC"),
      stop("Unknown class in template: ", cl))
  })
  out <- as.data.frame(setNames(out, spec$column_name), stringsAsFactors = FALSE)
  out[seq_len(n), , drop = FALSE]
}

#' Taxa for simulated stems
#'
#' @param wfo_file WFO cache of the worked example, with matched names
#'
#' @return data frame of `taxon_name`, `family`, `genus`, `species` and
#'     `palm`, names matched to species automatically in the WFO cache
#'
simTaxa <- function(wfo_file = "./vignettes/worked_example/data-raw/data/wfo_cache.csv") {
  w <- read.csv(wfo_file)
  w <- w[w$method %in% "AUTO" & w$rank %in% "species" &
    !is.na(w$speciesAcc) & !is.na(w$familyAcc), ]
  data.frame(
    taxon_name = w$submitted_name,
    family = w$familyAcc,
    genus = w$genusAcc,
    species = w$speciesAcc,
    palm = w$familyAcc == "Arecaceae")
}

#' Recycle a per-plot argument to the number of plots
#'
#' @param x vector, or list for arguments with several values per plot
#' @param n number of plots
#'
perPlot <- function(x, n) {
  if (is.list(x)) rep_len(x, n) else rep_len(x, n)
}

#' Simulate the L0 tables of one acquisition
#'
#' Proportions are of stems, or of trees where stated, and are drawn at random,
#' so a small proportion of a small site may give none. Use the `n_*`
#' arguments where an edge case must occur.
#'
#' @param seed random seed
#' @param site_id,acquisition_id site and acquisition IDs
#' @param n_plot number of plots
#' @param plot_prefix prefix of plot IDs, e.g. "P" for "P1", "P2". "" for 
#'     numeric IDs, "1", "2", which must still be read as character
#' @param plot_dim list of plot dimensions c(x, y) in m, recycled over plots.
#'     x is `plot_length_m`, y is `plot_width_m`
#' @param plot_n_stem optional number of stems in each plot, recycled, e.g. 0
#'     for a plot without stems. By default from `stem_density`
#' @param stem_density stems per ha
#' @param rotation rotation of each plot in degrees, anticlockwise from
#'     the x axis pointing east, recycled
#' @param epsg EPSG code of the UTM zone the plots are simulated in
#' @param plot_epsg optional EPSG code of the coordinates reported for each
#'     plot, recycled, e.g. to simulate plots in two UTM zones
#' @param gnss_rep number of GNSS measurements of each corner
#' @param gnss_sd standard deviation of GNSS error in m, in each of easting
#'     and northing
#' @param gnss_extra number of GNSS points which are not corners, on the
#'     edges of each plot
#' @param gnss_outlier number of plots with one gross GNSS outlier, 50 m from
#'     its corner
#' @param gnss_rms logical, whether RMS errors of the GNSS receiver are given
#' @param distort shift of the projected coordinates of the third corner of
#'     the first plot, in m, so that the fitted polygon area differs from the
#'     area from the relative coordinates
#' @param meas_diam_min_cm minimum diameter threshold of the plots
#' @param prop_multi proportion of trees with 2 or 3 stems
#' @param prop_below_min proportion of stems below `meas_diam_min_cm`
#' @param n_large number of stems with a diameter of 100-180 cm
#' @param prop_dead,prop_fallen,prop_broken,prop_broken_below,prop_missing,prop_no_code,prop_no_diam
#'     proportions of stems which are dead ("DS"), alive and fallen ("AF"),
#'     broken above the POM ("ASB"), broken below the POM ("AST", no
#'     diameter), missing ("M"), without a code, and alive and standing
#'     without a diameter ("AS")
#' @param prop_no_xy proportion of stems of multi-stemmed trees without
#'     coordinates, while other stems of the tree have them
#' @param prop_tree_no_xy proportion of trees where no stems have coordinates
#' @param prop_outside proportion of stems outside the plot, by up to
#'     `outside_dist` m
#' @param outside_dist maximum distance of stems outside the plot, m
#' @param prop_high_pom proportion of stems measured at 1.5-5 m ("ASU")
#' @param prop_palm proportion of trees which are palms, with `growth_form`
#'     "palm" and `agb_allometry` `palm_allometry`
#' @param palm_allometry `agb_allometry` of palms in the stem table
#' @param prop_liana proportion of stems with `growth_form` "liana"
#' @param prop_no_taxon proportion of stems without a taxonomic name
#' @param prop_no_id proportion of single-stemmed trees without `tree_id`, 
#'     and the same proportion without `stem_id`
#' @param date_res resolution of measurement dates, `measurement_date_res`
#' @param n_repeat number of stems measured twice, at 1.3 m and at a higher
#'     POM, with the same `stem_id`
#' @param n_height number of height measurements, 0 for no height table
#' @param n_wd_taxa number of taxa with local wood density measurements, 0
#'     for no wood density table
#' @param n_wd_single number of those taxa with a single measurement, without
#'     SD
#' @param taxon logical, whether to give a taxon table
#' @param n_dup number of repeat diameter measurements, 0 for no table
#' @param dup_sd_a,dup_sd_b standard deviation of diameter measurement error,
#'     a + b D cm
#' @param n_dup_gross number of repeat measurements with a gross error
#' @param dup_bad repeat measurements to add which can't be used: "stem", of
#'     a stem which is not in the stem table, "pom", at another POM
#' @param subplot_dim optional dimensions c(x, y) of field subplots in m,
#'     NULL for no subplot table and no `subplot_id`
#' @param subplot_table logical, whether to give the subplot table, if
#'     `subplot_dim` is given. If FALSE, stems still have `subplot_id`
#' @param n_subplot_drop number of field subplots missing from the subplot
#'     table
#' @param prop_wrong_subplot proportion of stems with the `subplot_id` of a
#'     neighbouring field subplot
#'
#' @return list of L0 tables: `stem`, `plot`, `pt`, and the optional `height`,
#'     `wd`, `taxon`, `stem_dup`, `subplot`, NULL if not simulated. Also
#'     `truth`, the true location of each stem, `x_true` and `y_true`
#'
simSite <- function(
  seed = 1,
  site_id = "SimSite",
  acquisition_id = "2024",
  n_plot = 2,
  plot_prefix = "P",
  plot_dim = list(c(100, 100)),
  plot_n_stem = NULL,
  stem_density = 400,
  rotation = c(0, 20),
  epsg = 32719L,
  plot_epsg = NULL,
  gnss_rep = 1,
  gnss_sd = 0,
  gnss_extra = 0,
  gnss_outlier = 0,
  gnss_rms = FALSE,
  distort = 0,
  meas_diam_min_cm = 10,
  prop_multi = 0,
  prop_below_min = 0,
  n_large = 2,
  prop_dead = 0,
  prop_fallen = 0,
  prop_broken = 0,
  prop_broken_below = 0,
  prop_missing = 0,
  prop_no_code = 0,
  prop_no_diam = 0,
  prop_no_xy = 0,
  prop_tree_no_xy = 0,
  prop_outside = 0,
  outside_dist = 5,
  prop_high_pom = 0,
  prop_palm = 0,
  palm_allometry = "goodman2013",
  prop_liana = 0,
  prop_no_taxon = 0,
  prop_no_id = 0,
  date_res = "YYYY-MM-DD",
  n_repeat = 0,
  n_height = 0,
  n_wd_taxa = 0,
  n_wd_single = 0,
  taxon = FALSE,
  n_dup = 0,
  dup_sd_a = 0.1,
  dup_sd_b = 0.005,
  n_dup_gross = 0,
  dup_bad = character(0),
  subplot_dim = NULL,
  subplot_table = TRUE,
  n_subplot_drop = 0,
  prop_wrong_subplot = 0) {

  set.seed(seed)
  cols <- function(x) read.csv(file.path("./templates", paste0(x, "_cols.csv")))
  taxa <- simTaxa()
  taxa_tree <- taxa[!taxa$palm, ]
  taxa_palm <- taxa[taxa$palm, ]

  plot_ids <- paste0(plot_prefix, seq_len(n_plot))
  dims <- do.call(rbind, perPlot(plot_dim, n_plot))
  rot <- perPlot(rotation, n_plot) * pi / 180
  date <- 2024.55

  # Plots
  plot <- simTable(cols("plot"), n_plot)
  plot$site_id <- site_id
  plot$acquisition_id <- acquisition_id
  plot$plot_id <- plot_ids
  plot$plot_planar <- TRUE
  plot$plot_length_m <- dims[, 1]
  plot$plot_width_m <- dims[, 2]
  plot$meas_diam_min_cm <- meas_diam_min_cm
  plot$meas_pom_default_m <- 1.3
  plot$meas_tree_stem <- TRUE
  plot$meas_tree_group <- TRUE
  plot$meas_dead <- TRUE
  plot$meas_fallen <- TRUE
  plot$meas_liana <- prop_liana > 0
  plot$meas_palm <- prop_palm > 0
  plot$meas_plot_loc <- "Simulated GNSS"
  plot$meas_stem_loc <- "Simulated stem map"
  plot$forest_status <- "simulated"

  # Plot origins, 1 km apart, from an origin in the UTM zone
  origin <- cbind(364000 + 1000 * (seq_len(n_plot) - 1), 9584000)
  toProj <- function(p, x, y) {
    cbind(
      origin[p, 1] + x * cos(rot[p]) - y * sin(rot[p]),
      origin[p, 2] + x * sin(rot[p]) + y * cos(rot[p]))
  }

  # GNSS points: each corner measured `gnss_rep` times, and `gnss_extra`
  # points along the edges of the plot which are not corners
  pt_list <- lapply(seq_len(n_plot), function(p) {
    lx <- dims[p, 1]
    ly <- dims[p, 2]
    corner_rel <- data.frame(x = c(0, lx, lx, 0), y = c(0, 0, ly, ly),
      id = c("SW", "SE", "NE", "NW"))
    out <- corner_rel[rep(1:4, each = gnss_rep), ]
    out$point_id <- paste0(out$id, if (gnss_rep > 1) paste0("_", sequence(rep(gnss_rep, 4))))
    out$corner <- TRUE
    if (gnss_extra > 0) {
      e <- (seq_len(gnss_extra) - 0.5) / gnss_extra
      side <- rep_len(1:4, gnss_extra)
      extra <- data.frame(
        x = ifelse(side == 1, e * lx, ifelse(side == 2, lx, ifelse(side == 3, (1 - e) * lx, 0))),
        y = ifelse(side == 1, 0, ifelse(side == 2, e * ly, ifelse(side == 3, ly, (1 - e) * ly))),
        id = NA)
      extra$point_id <- paste0("E", seq_len(gnss_extra))
      extra$corner <- FALSE
      out <- rbind(out, extra)
    }
    xy <- toProj(p, out$x, out$y) + matrix(rnorm(2 * nrow(out), 0, gnss_sd), ncol = 2)
    if (p == 1 && distort != 0) {
      ne <- out$id %in% "NE"
      xy[ne, ] <- xy[ne, ] + distort
    }
    if (p <= gnss_outlier) {
      out <- rbind(out, out[1, ])
      out$point_id[nrow(out)] <- "SW_outlier"
      xy <- rbind(xy, xy[1, ] + c(50, 0))
    }
    data.frame(plot_id = plot_ids[p], point_id = out$point_id, corner = out$corner,
      x_rel_m = out$x, y_rel_m = out$y, e = xy[, 1], n = xy[, 2])
  })
  pt_sim <- do.call(rbind, pt_list)
  pt <- simTable(cols("pt"), nrow(pt_sim))
  pt$site_id <- site_id
  pt$plot_id <- pt_sim$plot_id
  pt$point_id <- pt_sim$point_id
  pt$measurement_date <- "2024-07-01"
  pt$corner <- pt_sim$corner
  pt$x_rel_m <- pt_sim$x_rel_m
  pt$y_rel_m <- pt_sim$y_rel_m
  pt$rover_easting_utm_m <- pt_sim$e
  pt$rover_northing_utm_m <- pt_sim$n
  pt$rover_model <- "Simulated receiver"
  pt$crs_name <- "UTM"
  pt$crs_epsg <- as.integer(epsg)
  if (gnss_rms) {
    pt$rover_easting_rms_m <- pmax(abs(rnorm(nrow(pt), gnss_sd, gnss_sd / 4)), 0.01)
    pt$rover_northing_rms_m <- pmax(abs(rnorm(nrow(pt), gnss_sd, gnss_sd / 4)), 0.01)
  }
  # Coordinates of some plots in another UTM zone
  if (!is.null(plot_epsg)) {
    pe <- perPlot(plot_epsg, n_plot)
    for (p in which(pe != epsg)) {
      sel <- pt$plot_id == plot_ids[p]
      xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(
        data.frame(e = pt$rover_easting_utm_m[sel], n = pt$rover_northing_utm_m[sel]),
        coords = c("e", "n"), crs = epsg), pe[p]))
      pt$rover_easting_utm_m[sel] <- xy[, 1]
      pt$rover_northing_utm_m[sel] <- xy[, 2]
      pt$crs_epsg[sel] <- as.integer(pe[p])
    }
  }

  # Trees, then stems
  n_stem_plot <- if (is.null(plot_n_stem)) {
    round(stem_density * dims[, 1] * dims[, 2] / 10000)
  } else {
    perPlot(plot_n_stem, n_plot)
  }
  tree_list <- lapply(seq_len(n_plot), function(p) {
    n <- n_stem_plot[p]
    if (n == 0) return(NULL)
    # Number of stems of each tree, until there are `n` stems
    n_tree_stem <- integer(0)
    while (sum(n_tree_stem) < n) {
      n_tree_stem <- c(n_tree_stem,
        if (runif(1) < prop_multi) sample(2:3, 1) else 1L)
    }
    n_tree_stem[length(n_tree_stem)] <- n_tree_stem[length(n_tree_stem)] -
      (sum(n_tree_stem) - n)
    n_tree_stem <- n_tree_stem[n_tree_stem > 0]
    nt <- length(n_tree_stem)
    palm <- runif(nt) < prop_palm
    data.frame(
      plot = p,
      tree_id = sprintf("T%04d", seq_len(nt)),
      n_stem = n_tree_stem,
      x = runif(nt, 0, dims[p, 1]),
      y = runif(nt, 0, dims[p, 2]),
      palm = palm,
      liana = !palm & runif(nt) < prop_liana,
      taxon_name = ifelse(palm,
        sample(taxa_palm$taxon_name, nt, replace = TRUE),
        sample(taxa_tree$taxon_name, nt, replace = TRUE)),
      no_xy = runif(nt) < prop_tree_no_xy)
  })
  tree <- do.call(rbind, tree_list)

  if (is.null(tree)) {
    stem <- simTable(cols("stem"), 0)
    truth <- data.frame(record_id = integer(0), x_true = numeric(0), y_true = numeric(0))
  } else {
    s <- tree[rep(seq_len(nrow(tree)), tree$n_stem), ]
    s$stem_n <- sequence(tree$n_stem)
    n <- nrow(s)
    # Stems of a tree within 1.5 m of the tree
    s$x <- s$x + ifelse(s$n_stem > 1, runif(n, -1.5, 1.5), 0)
    s$y <- s$y + ifelse(s$n_stem > 1, runif(n, -1.5, 1.5), 0)
    s$x <- pmin(pmax(s$x, 0), dims[s$plot, 1])
    s$y <- pmin(pmax(s$y, 0), dims[s$plot, 2])
    x_true <- s$x
    y_true <- s$y

    stem <- simTable(cols("stem"), n)
    stem$record_id <- seq_len(n)
    stem$site_id <- site_id
    stem$acquisition_id <- acquisition_id
    stem$plot_id <- plot_ids[s$plot]
    stem$tree_id <- s$tree_id
    stem$stem_id <- ifelse(s$n_stem > 1, paste0(s$tree_id, ".", s$stem_n), s$tree_id)
    stem$measurement_date <- round(date + runif(n, 0, 0.05), 3)
    stem$measurement_date_res <- date_res
    stem$taxon_name <- s$taxon_name
    stem$taxon_name[runif(n) < prop_no_taxon] <- NA

    # Diameters, mostly small, with some large stems
    stem$diam_cm <- round(meas_diam_min_cm + rexp(n, 1 / 12), 1)
    stem$diam_cm <- pmin(stem$diam_cm, 250)
    below <- runif(n) < prop_below_min
    stem$diam_cm[below] <- round(runif(sum(below), 0.5, 0.95) * meas_diam_min_cm, 1)
    large <- sample(which(!s$palm), min(n_large, sum(!s$palm)))
    stem$diam_cm[large] <- round(runif(length(large), 100, 180), 1)
    stem$diam_cm[s$palm] <- round(runif(sum(s$palm), meas_diam_min_cm, 35), 1)

    stem$pom_m <- 1.3
    stem$code <- "AS"
    high <- runif(n) < prop_high_pom & !s$palm
    stem$pom_m[high] <- round(runif(sum(high), 1.5, 5), 1)
    stem$code[high] <- "ASU"

    # Stem status, each stem at most one
    status <- sample(
      c("ok", "dead", "fallen", "broken", "broken_below", "missing", "no_code", "no_diam"),
      n, replace = TRUE,
      prob = c(max(1 - prop_dead - prop_fallen - prop_broken - prop_broken_below -
        prop_missing - prop_no_code - prop_no_diam, 0), prop_dead, prop_fallen,
        prop_broken, prop_broken_below, prop_missing, prop_no_code, prop_no_diam))
    stem$code[status == "dead"] <- "DS"
    stem$code[status == "fallen"] <- "AF"
    stem$code[status == "broken"] <- "ASB"
    stem$code[status == "broken_below"] <- "AST"
    stem$code[status == "missing"] <- "M"
    stem$code[status == "no_code"] <- NA
    stem$diam_cm[status %in% c("broken_below", "missing", "no_diam")] <- NA
    stem$pom_m[status %in% c("broken_below", "missing", "no_diam")] <- NA

    stem$growth_form <- ifelse(s$palm, "palm", ifelse(s$liana, "liana", "tree"))
    stem$agb_allometry <- ifelse(s$palm, palm_allometry, NA_character_)

    # Coordinates, rounded to 0.1 m
    stem$x_rel_m <- round(s$x, 1)
    stem$y_rel_m <- round(s$y, 1)
    out <- runif(n) < prop_outside
    stem$x_rel_m[out] <- round(-runif(sum(out), 0.1, outside_dist), 1)
    stem_no_xy <- s$no_xy | (s$n_stem > 1 & s$stem_n > 1 & runif(n) < prop_no_xy)
    stem$x_rel_m[stem_no_xy] <- NA
    stem$y_rel_m[stem_no_xy] <- NA

    # Field subplots, from the true location of the stem
    if (!is.null(subplot_dim)) {
      sx <- floor(pmin(x_true, dims[s$plot, 1] - 1e-6) / subplot_dim[1]) + 1
      sy <- floor(pmin(y_true, dims[s$plot, 2] - 1e-6) / subplot_dim[2]) + 1
      wrong <- runif(n) < prop_wrong_subplot
      sx[wrong] <- ifelse(sx[wrong] > 1, sx[wrong] - 1, sx[wrong] + 1)
      stem$subplot_id <- paste0(sx, "_", sy)
    }

    # Single-stemmed trees without IDs
    if (prop_no_id > 0) {
      single <- which(s$n_stem == 1)
      stem$tree_id[single[runif(length(single)) < prop_no_id]] <- NA
      stem$stem_id[single[runif(length(single)) < prop_no_id]] <- NA
    }

    truth <- data.frame(record_id = stem$record_id, x_true = x_true, y_true = y_true)

    # Stems measured a second time, at a higher POM
    if (n_repeat > 0) {
      rep_i <- sample(which(!is.na(stem$diam_cm) & stem$code == "AS" & 
        !is.na(stem$stem_id)), n_repeat)
      r <- stem[rep_i, ]
      r$record_id <- n + seq_len(n_repeat)
      r$pom_m <- 2.5
      r$diam_cm <- round(r$diam_cm * 0.95, 1)
      r$code <- "ASU"
      stem <- rbind(stem, r)
      truth <- rbind(truth, data.frame(record_id = r$record_id,
        x_true = x_true[rep_i], y_true = y_true[rep_i]))
    }
  }

  # Height measurements, from a Chave et al. (2014) like curve
  height <- NULL
  if (n_height > 0) {
    d <- round(runif(n_height, 5, 120), 1)
    h <- exp(0.893 + 0.76 * log(d) - 0.034 * log(d)^2 + rnorm(n_height, 0, 0.2))
    height <- simTable(cols("height"), n_height)
    height$site_id <- site_id
    height$plot_id <- sample(plot_ids, n_height, replace = TRUE)
    height$taxon_name <- sample(taxa_tree$taxon_name, n_height, replace = TRUE)
    height$diam_cm <- d
    height$height_m <- round(pmin(h, 99), 1)
  }

  # Local wood density measurements
  wd <- NULL
  if (n_wd_taxa > 0) {
    wd_taxa <- unique(c(stem$taxon_name[!is.na(stem$taxon_name)], taxa_tree$taxon_name))
    wd_taxa <- wd_taxa[seq_len(min(n_wd_taxa, length(wd_taxa)))]
    single <- seq_along(wd_taxa) <= n_wd_single
    wd <- data.frame(
      site_id = site_id,
      taxon_name = wd_taxa,
      wood_density_gcm3 = round(runif(length(wd_taxa), 0.3, 0.9), 3),
      wood_density_sd_gcm3 = ifelse(single, NA, round(runif(length(wd_taxa), 0.02, 0.1), 3)),
      wood_density_n = ifelse(single, 1L, sample(2:20, length(wd_taxa), replace = TRUE)))
  }

  # Taxon table, every name in the stem, height and wood density tables
  taxon_tab <- NULL
  if (taxon) {
    nm <- sort(unique(na.omit(c(stem$taxon_name, height$taxon_name, wd$taxon_name))))
    i <- match(nm, taxa$taxon_name)
    taxon_tab <- simTable(cols("taxon"), length(nm))
    taxon_tab$site_id <- site_id
    taxon_tab$acquisition_id <- acquisition_id
    taxon_tab$taxon_name <- nm
    taxon_tab$taxon_family <- taxa$family[i]
    taxon_tab$taxon_genus <- taxa$genus[i]
    taxon_tab$taxon_species <- taxa$species[i]
  }

  # Repeat diameter measurements
  stem_dup <- NULL
  if (n_dup > 0) {
    cand <- which(!is.na(stem$diam_cm) & !is.na(stem$stem_id) &
      !duplicated(paste(stem$plot_id, stem$stem_id)))
    i <- sample(cand, min(n_dup, length(cand)))
    d <- stem$diam_cm[i]
    d_dup <- round(d + rnorm(length(i), 0, dup_sd_a + dup_sd_b * d), 1)
    gross <- seq_along(i) <= n_dup_gross
    d_dup[gross] <- round(d[gross] + sample(c(-1, 1), sum(gross), replace = TRUE) *
      runif(sum(gross), 3, 8), 1)
    d_dup <- pmax(d_dup, 0.1)
    stem_dup <- simTable(cols("stem_dup"), length(i))
    stem_dup$record_id <- seq_along(i)
    stem_dup$site_id <- site_id
    stem_dup$plot_id <- stem$plot_id[i]
    stem_dup$stem_id <- stem$stem_id[i]
    stem_dup$measurement_date <- stem$measurement_date[i] + 0.01
    stem_dup$diam_cm <- d_dup
    stem_dup$pom_m <- stem$pom_m[i]
    stem_dup$team <- "B"
    if ("stem" %in% dup_bad) {
      bad <- stem_dup[1, ]
      bad$record_id <- nrow(stem_dup) + 1
      bad$stem_id <- "NOT_A_STEM"
      stem_dup <- rbind(stem_dup, bad)
    }
    if ("pom" %in% dup_bad) {
      bad <- stem_dup[2, ]
      bad$record_id <- nrow(stem_dup) + 1
      bad$pom_m <- bad$pom_m + 1
      stem_dup <- rbind(stem_dup, bad)
    }
  }

  # Field subplots
  subplot <- NULL
  if (!is.null(subplot_dim) && subplot_table) {
    subplot <- do.call(rbind, lapply(seq_len(n_plot), function(p) {
      g <- expand.grid(
        sx = seq_len(ceiling(dims[p, 1] / subplot_dim[1])),
        sy = seq_len(ceiling(dims[p, 2] / subplot_dim[2])))
      out <- simTable(cols("subplot"), nrow(g))
      out$site_id <- site_id
      out$plot_id <- plot_ids[p]
      out$subplot_id <- paste0(g$sx, "_", g$sy)
      out$x_rel_min_m <- (g$sx - 1) * subplot_dim[1]
      out$x_rel_max_m <- pmin(g$sx * subplot_dim[1], dims[p, 1])
      out$y_rel_min_m <- (g$sy - 1) * subplot_dim[2]
      out$y_rel_max_m <- pmin(g$sy * subplot_dim[2], dims[p, 2])
      out
    }))
    if (n_subplot_drop > 0) {
      subplot <- subplot[-seq_len(min(n_subplot_drop, nrow(subplot) - 1)), ]
    }
  }

  list(stem = stem, plot = plot, pt = pt, height = height, wd = wd,
    taxon = taxon_tab, stem_dup = stem_dup, subplot = subplot, truth = truth)
}

#' Default parameters of simulated sites
#'
#' @param site_id,acquisition_id site and acquisition IDs
#'
#' @return list of parameters, as in param.yaml, with the defaults of
#'     optional parameters
#'
simParam <- function(site_id = "SimSite", acquisition_id = "2024") {
  list(
    site_id = site_id,
    acquisition_id = acquisition_id,
    out_dir = NA,
    raw_dir = NA,
    raw_version = "v1",
    s3_dir = "none",
    quad_dim = c(20, 20),
    quad_origin = "centre",
    opt_s3 = FALSE,
    product_version = "v1",
    height_method = "regional",
    wd_method = "regional",
    polygon_method = "procrustes",
    outside_max_dist_m = 0,
    corner_error = "none",
    corner_outlier_dist_m = 10,
    quad_grid_tol = 0.1,
    height_field = "best",
    agbd_diam_min_cm = 0,
    include_broken = TRUE,
    multi_stem_method = "equivalent",
    unmapped_method = "random",
    missing_diam_method = "impute",
    taper_method = "none",
    agb_method = "regional",
    stem_allometry = FALSE,
    crown_method = "none",
    diam_error = "chave2004",
    rocrate = list(
      author_name = "Test Author",
      author_email = "test@example.org",
      affiliation = "Test",
      license = "TERMS.md"))
}

#' Write a simulated site to a directory, laid out as a real site
#'
#' Writes the L0 tables to `dir`/L0/v1/, the WFO cache of the worked example
#' to `dir`/, the format script ./tests/sim/01_fmt.R to
#' `dir`/site_config/<SITE>/<ACQUISITION>/, and the parameters to
#' `dir`/site_config/<SITE>/<ACQUISITION>/v1/param.yaml. Outputs are written to
#' `dir`/out/.
#'
#' @param sim list of tables from `simSite()`
#' @param dir directory, created if it does not exist
#' @param param named list of parameters which replace those of `simParam()`.
#'     A NULL value removes a parameter
#' @param files optional named list of extra files to copy to the raw data
#'     directory, names are the file names, e.g. a model fitted with brms
#'
#' @return path of the parameters file
#'
simSiteWrite <- function(sim, dir, param = list(), files = list()) {
  site_id <- sim$plot$site_id[1]
  acq <- sim$plot$acquisition_id[1]
  raw_dir <- file.path(dir, "L0")
  in_dir <- file.path(raw_dir, "v1")
  acq_dir <- file.path(dir, "site_config", site_id, acq)
  dir.create(in_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(acq_dir, "v1"), recursive = TRUE, showWarnings = FALSE)

  for (i in c("stem", "plot", "pt", "height", "wd", "taxon", "stem_dup", "subplot")) {
    if (!is.null(sim[[i]])) {
      write.csv(sim[[i]], file.path(in_dir, paste0(i, ".csv")), row.names = FALSE)
    }
  }
  for (i in names(files)) {
    file.copy(files[[i]], file.path(in_dir, i), overwrite = TRUE)
  }
  file.copy("./vignettes/worked_example/data-raw/data/wfo_cache.csv", dir,
    overwrite = TRUE)
  file.copy("./tests/sim/01_fmt.R", acq_dir, overwrite = TRUE)

  p <- simParam(site_id, acq)
  p$out_dir <- file.path(dir, "out")
  p$raw_dir <- raw_dir
  p <- modifyList(p, param)
  # Paths of files in param.yaml, e.g. `model` of `agb_custom`, are relative
  # to the raw data directory if they start with "L0:"
  p <- rapply(p, function(x) {
    if (length(x) == 1 && startsWith(x, "L0:")) file.path(in_dir, sub("^L0:", "", x)) else x
  }, classes = "character", how = "replace")
  p_file <- file.path(acq_dir, "v1", "param.yaml")
  yaml::write_yaml(p, p_file)
  p_file
}
