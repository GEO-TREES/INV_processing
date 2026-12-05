# Single-census checks of tables formatted in the GEO-TREES Shiny app
# Used by the pages "Format raw data", see ./raw_ui.R

# Each check flags records of the stem table which are likely mistakes,
# and returns them as rows of a table of flags. Nothing is corrected. An
# "error" is a record which `valCheck()` in ../func.R stops on, so the
# tables cannot be processed until it is resolved in the raw table or the
# mapping. A "warning" is a likely mistake which the pipeline accepts.
# Thresholds are set so that a check flags few records in clean data

# The checks are those of the single-census part of the GEO-TREES quality
# control toolbox, https://github.com/GEO-TREES/PDA_QAQC, which also checks
# a census against earlier censuses of the same plots

#' Default thresholds of the checks
#'
#' `label` is the name of the threshold on the page
#'
raw_check_default <- list(
  diam_max_cm = list(value = 150, label = "List stems with a diameter of at least (cm)"),
  unit_ratio = list(value = 5, label = paste("Flag a plot whose median diameter differs",
    "from that of the other plots by a factor of at least")),
  pom_max_m = list(value = 10, label = "Flag a point of measurement above (m)"),
  height_max_m = list(value = 70, label = "Flag a height above (m)"),
  hd_sd = list(value = 3, label = paste("Flag a height further from the height-diameter",
    "model than this number of standard deviations")),
  date_diff_yr = list(value = 1, label = paste("Flag a measurement date further from",
    "the median date of its plot than (years)")),
  outside_pct = list(value = 10, label = "Flag a stem outside its plot by more than (% of the plot side)"),
  tree_dist_m = list(value = 5, label = "Flag stems of one tree further apart than (m)"))

#' Values of the default thresholds
#'
rawCheckDefault <- function() {
  lapply(raw_check_default, `[[`, "value")
}

#' Rows of the table of flags
#'
#' @param stem stem table
#' @param i logical vector or row numbers of the records to flag
#' @param check name of the check
#' @param group group of the check, e.g. "Diameter"
#' @param severity "error" or "warning"
#' @param column column of the stem table which is flagged, or NA
#' @param message what is wrong, one value, or one per record
#'
#' @return data frame with one row per record flagged, NULL if none are
#'
chkFlag <- function(stem, i, check, group, severity, column = NA_character_, message) {
  if (is.logical(i)) {
    i <- which(i)
  }
  if (length(i) == 0) {
    return(NULL)
  }
  val <- function(col) if (is.null(stem[[col]])) rep(NA_character_, length(i)) else
    as.character(stem[[col]][i])
  data.frame(group = group, check = check, severity = severity,
    record_id = stem$record_id[i], plot_id = val("plot_id"), stem_id = val("stem_id"),
    column = column, value = if (is.na(column)) NA_character_ else val(column),
    message = message, stringsAsFactors = FALSE)
}

#' A flag of a plot or of the whole table, with no record
#'
chkFlagPlot <- function(plot_id, check, group, severity, column = NA_character_,
  value = NA_character_, message) {
  if (length(plot_id) == 0) {
    return(NULL)
  }
  data.frame(group = group, check = check, severity = severity, record_id = NA_integer_,
    plot_id = as.character(plot_id), stem_id = NA_character_, column = column,
    value = as.character(value), message = message, stringsAsFactors = FALSE)
}

#' Flags of rows of a table other than the stem table
#'
#' @param table name of the table in `raw_tables`, see ./raw.R
#' @param x the table, from `rawFmtTable()` in ./raw.R
#' @param i logical vector or row numbers of the rows to flag
#' @param check name of the check
#' @param severity "error" or "warning"
#' @param column column which is flagged, or NA
#' @param message what is wrong
#' @param value value which is flagged, by default that of `column`
#'
#' @return data frame with one row per row flagged, with `row`, its row in
#'     the raw table, and without a `record_id`. NULL if none are
#'
chkFlagTab <- function(table, x, i, check, severity, column = NA_character_, message,
  value = NULL) {
  if (is.logical(i)) {
    i <- which(i)
  }
  if (length(i) == 0) {
    return(NULL)
  }
  val <- function(col) if (is.na(col) || is.null(x[[col]])) rep(NA_character_, length(i)) else
    as.character(x[[col]][i])
  data.frame(group = chk_groups[[table]], check = check, severity = severity,
    record_id = NA_integer_, plot_id = val("plot_id"), stem_id = val("stem_id"),
    column = column, value = if (is.null(value)) val(column) else as.character(value),
    message = message, file = NA_character_, row = as.integer(i), stringsAsFactors = FALSE)
}

#' Groups of the checks of tables other than the stem table
chk_groups <- c(plot = "Plot table", pt = "GNSS points", height = "Height-diameter table",
  wd = "Wood density table", stem_dup = "Repeat diameters", subplot = "Field subplots")

#' Check the site and acquisition IDs
#'
#' @param stem stem table
#'
#' @return table of flags. A table holds one acquisition of one site
#'
chkSite <- function(stem) {
  do.call(rbind, lapply(c("site_id", "acquisition_id"), function(v) {
    if (is.null(stem[[v]])) {
      return(NULL)
    }
    lab <- if (v == "site_id") "site ID" else "acquisition ID"
    x <- stem[[v]]
    n <- sort(table(x), decreasing = TRUE)
    rbind(
      chkFlag(stem, is.na(x), paste0("Stems without ", if (v == "site_id") "a " else "an ", lab),
        "IDs", "error", v, paste0("The ", lab, " is empty.")),
      if (length(n) > 1) chkFlag(stem, !is.na(x) & x != names(n)[1],
        paste0("More than one ", lab), "IDs", "error", v,
        paste0("Most stems have the ", lab, " ", names(n)[1], ". A stem table holds one ",
          if (v == "site_id") "site." else "acquisition of a site.")))
  }))
}

#' Check tables other than the stem table
#'
#' @param fmt formatted tables, from `rawFmt()` in ./raw.R
#' @param th thresholds, see `rawCheckDefault()`
#'
#' @return table of flags, see `chkFlagTab()`
#'
chkTables <- function(fmt, th = rawCheckDefault()) {
  stem <- fmt$stem
  plots <- unique(stem$plot_id[!is.na(stem$plot_id)])
  bad <- function(x, col) is.na(chkCol(x, col)) | chkCol(x, col) <= 0
  other <- function(t, x) {
    if (is.null(x$plot_id)) NULL else chkFlagTab(t, x, !is.na(x$plot_id) & !x$plot_id %in% plots,
      "Plots which are not in the stem table", "warning", "plot_id",
      "The stem table has no stem of this plot.")
  }
  out <- list()
  if (!is.null(fmt$height)) {
    x <- fmt$height
    out$height <- rbind(
      chkFlagTab("height", x, bad(x, "diam_cm"), "Diameters which are missing or not above zero",
        "error", "diam_cm", "Every row needs a diameter above zero."),
      chkFlagTab("height", x, bad(x, "height_m"), "Heights which are missing or not above zero",
        "error", "height_m", "Every row needs a height above zero."),
      chkFlagTab("height", x, !bad(x, "height_m") & x$height_m > th$height_max_m,
        "Heights which are very large", "warning", "height_m",
        paste0("The height is above ", th$height_max_m, " m. Are the units right?")),
      other("height", x))
  }
  if (!is.null(fmt$wd)) {
    x <- fmt$wd
    wd <- chkCol(x, "wood_density_gcm3")
    name <- chkCol(x, "taxon_name", NA_character_)
    out$wd <- rbind(
      chkFlagTab("wd", x, is.na(name), "Rows without a taxonomic name", "warning", "taxon_name",
        "The row has no taxonomic name, so its wood density is not used."),
      chkFlagTab("wd", x, bad(x, "wood_density_gcm3"),
        "Wood densities which are missing or not above zero", "error", "wood_density_gcm3",
        "Every row needs a wood density above zero."),
      chkFlagTab("wd", x, !is.na(name) & duplicated(name), "Names with more than one row",
        "warning", "taxon_name", paste("The name has more than one row. Its wood densities are",
          "pooled, weighted by the number of samples, so check they are not duplicates."),
        name[!is.na(name) & duplicated(name)]),
      chkFlagTab("wd", x, !bad(x, "wood_density_gcm3") & (wd < 0.08 | wd > 1.39),
        "Wood densities outside 0.08 to 1.39 g cm-3", "warning", "wood_density_gcm3",
        "Wood density of trees is seldom outside this range. Are the units right?"),
      chkFlagTab("wd", x, !is.na(chkCol(x, "wood_density_sd_gcm3")) &
        chkCol(x, "wood_density_sd_gcm3") <= 0, "Standard deviations which are not above zero",
        "error", "wood_density_sd_gcm3",
        "The standard deviation of wood density must be above zero, or empty."),
      chkFlagTab("wd", x, !is.na(chkCol(x, "wood_density_n")) & chkCol(x, "wood_density_n") <= 0,
        "Numbers of samples which are not above zero", "error", "wood_density_n",
        "The number of samples must be a whole number above zero, or empty."),
      chkFlagTab("wd", x, !is.na(name) & !name %in% stem$taxon_name,
        "Names which are not in the stem table", "warning", "taxon_name",
        "No stem has this taxonomic name, so this wood density is not used."))
  }
  if (!is.null(fmt$stem_dup)) {
    x <- fmt$stem_dup
    key <- paste(chkCol(x, "plot_id"), chkCol(x, "stem_id"), sep = "\r")
    i <- match(key, paste(stem$plot_id, stem$stem_id, sep = "\r"))
    d <- chkCol(x, "diam_cm")
    ratio <- d / chkCol(stem, "diam_cm")[i]
    out$stem_dup <- rbind(
      chkFlagTab("stem_dup", x, is.na(chkCol(x, "stem_id")), "Rows without a stem ID", "error",
        "stem_id", "Every row needs a stem ID, to match it to the stem table."),
      chkFlagTab("stem_dup", x, bad(x, "diam_cm"), "Diameters which are missing or not above zero",
        "error", "diam_cm", "Every row needs a diameter above zero."),
      chkFlagTab("stem_dup", x, !is.na(chkCol(x, "stem_id")) & is.na(i),
        "Stems which are not in the stem table", "error", "stem_id",
        "The stem table has no stem with this plot and stem ID. Correct the stem ID, or remove the row."),
      chkFlagTab("stem_dup", x, !is.na(ratio) & ratio > 0 & (ratio > 2 | ratio < 0.5),
        "Repeat diameters far from the first measurement", "warning", "diam_cm",
        "The diameter is more than twice, or less than half, that of the stem table. Are the units and the stem ID right?"))
  }
  if (!is.null(fmt$subplot)) {
    x <- fmt$subplot
    b <- c("x_rel_min_m", "x_rel_max_m", "y_rel_min_m", "y_rel_max_m")
    na <- Reduce(`|`, lapply(b, function(v) is.na(chkCol(x, v))))
    key <- paste(chkCol(x, "plot_id"), chkCol(x, "subplot_id"), sep = "\r")
    flip <- !na & (x$x_rel_min_m >= x$x_rel_max_m | x$y_rel_min_m >= x$y_rel_max_m)
    miss <- if (is.null(stem$subplot_id)) character(0) else setdiff(
      unique(paste(stem$plot_id, stem$subplot_id, sep = "\r")[!is.na(stem$subplot_id)]), key)
    out$subplot <- rbind(
      chkFlagTab("subplot", x, is.na(chkCol(x, "plot_id")) | is.na(chkCol(x, "subplot_id")),
        "Rows without a plot or a subplot", "error", "subplot_id",
        "Every row needs a plot and a subplot."),
      chkFlagTab("subplot", x, na, "Subplots without all four bounds", "error", NA_character_,
        "Every subplot needs its lowest and highest X and Y coordinates."),
      chkFlagTab("subplot", x, flip, "Subplots whose lowest coordinate is not below the highest",
        "error", NA_character_, "The lowest X or Y coordinate is not below the highest."),
      chkFlagTab("subplot", x, duplicated(key), "Subplots with more than one row", "error",
        "subplot_id", "The table has one row per subplot of a plot."),
      other("subplot", x),
      if (length(miss) > 0) cbind(chkFlagPlot(sub("\r.*$", "", miss),
        "Subplots of the stem table without bounds", chk_groups[["subplot"]], "warning",
        "subplot_id", sub("^.*\r", "", miss),
        "The stem table has stems in this subplot, and the table of subplot bounds does not have it."),
        file = NA_character_, row = NA_integer_))
  }
  do.call(rbind, unname(out))
}

#' Check values against the ranges which the pipeline accepts
#'
#' @param fmt formatted tables, from `rawFmt()` in ./raw.R
#' @param cols named list of the column spec tables of the templates, see
#'     ../templates/, e.g. `stem`, with `column_name`, `min_val` and
#'     `max_val`. `rangeCheck()` in ../func.R stops on values outside them
#'
#' @return list with `stem`, flags of the stem table, see `chkFlag()`, and
#'     `other`, flags of the other tables, see `chkFlagTab()`. Stem
#'     coordinates are not checked: `chkLoc()` does
#'
chkRange <- function(fmt, cols) {
  out <- list(stem = NULL, other = NULL)
  for (t in intersect(c("stem", "height", "stem_dup"), intersect(names(fmt), names(cols)))) {
    x <- fmt[[t]]
    k <- cols[[t]]
    if (is.null(x) || !all(c("min_val", "max_val") %in% names(k))) {
      next
    }
    # Diameters and heights of the stem table have their own checks, see
    # `chkDiam()` and `chkPomHeight()`
    skip <- c("record_id", "x_rel_m", "y_rel_m", if (t == "stem") c("diam_cm", "height_m"))
    for (v in setdiff(intersect(k$column_name, names(x)), skip)) {
      lo <- suppressWarnings(as.numeric(k$min_val[k$column_name == v]))
      hi <- suppressWarnings(as.numeric(k$max_val[k$column_name == v]))
      val <- suppressWarnings(as.numeric(x[[v]]))
      bad <- !is.na(val) & ((!is.na(lo) & val < lo) | (!is.na(hi) & val > hi))
      check <- "Values outside the range which the pipeline accepts"
      msg <- paste0("`", v, "` must be", if (!is.na(lo)) paste0(" at least ", lo),
        if (!is.na(lo) && !is.na(hi)) " and", if (!is.na(hi)) paste0(" at most ", hi),
        ". Are the units right?")
      if (t == "stem") {
        out$stem <- rbind(out$stem, chkFlag(x, bad, check, "Format", "error", v, msg))
      } else {
        out$other <- rbind(out$other, chkFlagTab(t, x, bad, check, "error", v, msg))
      }
    }
  }
  out
}

#' A column of the stem table, or NAs if the table doesn't have it
#'
chkCol <- function(stem, col, na = NA) {
  if (is.null(stem[[col]])) rep(na, nrow(stem)) else stem[[col]]
}

#' Does a stem have a code?
#'
chkHas <- function(code, x) {
  !is.na(code) & grepl(x, code, fixed = TRUE)
}

#' Check IDs
#'
#' @param stem stem table, from `rawFmt()` in ./raw.R
#'
#' @return table of flags, see `chkFlag()`
#'
chkId <- function(stem) {
  plot <- chkCol(stem, "plot_id", NA_character_)
  id <- chkCol(stem, "stem_id", NA_character_)
  tree <- chkCol(stem, "tree_id", NA_character_)
  taxon <- chkCol(stem, "taxon_name", NA_character_)
  key <- paste(plot, id, sep = "\r")
  dup <- !is.na(id) & !is.na(plot) & (duplicated(key) | duplicated(key, fromLast = TRUE))
  vals <- stem[, setdiff(names(stem), "record_id"), drop = FALSE]
  same <- duplicated(vals) | duplicated(vals, fromLast = TRUE)

  # Trees with more than one name. Tree IDs are unique within a plot, so
  # the same ID in two plots is two trees
  tree_key <- ifelse(is.na(tree) | is.na(plot), NA_character_, paste(plot, tree, sep = "\r"))
  ok <- !is.na(tree_key) & !is.na(taxon)
  n_taxon <- tapply(taxon[ok], tree_key[ok], function(i) length(unique(i)))
  multi_taxon <- ok & tree_key %in% names(n_taxon)[n_taxon > 1]

  rbind(
    chkFlag(stem, is.na(plot), "Stems without a plot", "IDs", "error", "plot_id",
      "The plot is empty. Every stem must have a plot."),
    chkFlag(stem, is.na(id), "Stems without a stem ID", "IDs", "warning", "stem_id",
      "The stem ID is empty, so the stem cannot be matched to other measurements."),
    chkFlag(stem, dup & !same, "Stem IDs used more than once in a plot", "IDs", "warning",
      "stem_id", "Another record of this plot has the same stem ID."),
    chkFlag(stem, same, "Rows which are identical", "IDs", "warning", NA_character_,
      "Another row has the same value in every column."),
    chkFlag(stem, multi_taxon, "Trees with more than one taxonomic name", "IDs", "warning",
      "taxon_name", "The stems of this tree have different taxonomic names."))
}

#' Check diameters
#'
#' @param stem stem table
#' @param plot plot table, from `rawFmtPlot()` in ./raw.R, or NULL
#' @param th thresholds, see `rawCheckDefault()`
#'
#' @return table of flags
#'
chkDiam <- function(stem, plot = NULL, th = rawCheckDefault()) {
  d <- chkCol(stem, "diam_cm", NA_real_)
  code <- chkCol(stem, "code", NA_character_)
  live <- chkHas(code, "A") & !chkHas(code, "F") & !chkHas(code, "M") & !chkHas(code, "T")
  d_min <- if (is.null(plot)) rep(NA_real_, nrow(stem)) else
    plot$meas_diam_min_cm[match(stem$plot_id, plot$plot_id)]

  # Plots whose diameters look like other units
  units <- NULL
  ok <- !is.na(d) & d > 0 & !is.na(stem$plot_id)
  med <- tapply(d[ok], stem$plot_id[ok], stats::median)
  n <- tapply(d[ok], stem$plot_id[ok], length)
  med <- med[n >= 10]
  if (length(med) > 1) {
    for (p in names(med)) {
      r <- med[[p]] / stats::median(med[names(med) != p])
      if (r >= th$unit_ratio || r <= 1 / th$unit_ratio) {
        units <- rbind(units, chkFlagPlot(p, "Plots whose diameters may be in other units",
          "Diameter", "warning", "diam_cm", signif(med[[p]], 3),
          paste0("The median diameter of this plot is ", signif(med[[p]], 3),
            " cm, ", signif(r, 2), " times that of the other plots.")))
      }
    }
  }
  # A table whose diameters are not plausible as cm
  if (sum(ok) >= 10) {
    m <- stats::median(d[ok])
    if (m > 100 || m < 1) {
      units <- rbind(units, chkFlagPlot(NA, "Diameters which may be in other units",
        "Diameter", "warning", "diam_cm", signif(m, 3),
        paste0("The median diameter is ", signif(m, 3), " cm after conversion. ",
          "Check the units of Diameter on the page Columns and units.")))
    }
  }

  rbind(
    chkFlag(stem, !is.na(d) & d <= 0, "Diameters of zero or less", "Diameter", "error",
      "diam_cm", "The diameter must be more than zero. Leave it empty if it was not measured."),
    chkFlag(stem, !is.na(d) & d > 1000, "Diameters above 1000 cm", "Diameter", "error",
      "diam_cm", "The diameter is above the maximum of the stem table, 1000 cm."),
    chkFlag(stem, live & is.na(d), "Live standing stems without a diameter", "Diameter",
      "warning", "diam_cm",
      "A stem which is alive, and not fallen, missing or broken below the POM, has no diameter."),
    chkFlag(stem, !is.na(d) & !is.na(d_min) & d > 0 & d < d_min,
      "Stems below the minimum diameter of the plot", "Diameter", "warning", "diam_cm",
      "The diameter is below the minimum diameter of the plot, so the stem is not included in AGB density estimates."),
    chkFlag(stem, !is.na(d) & d >= th$diam_max_cm & d <= 1000, "Very large stems", "Diameter",
      "warning", "diam_cm", paste0("The diameter is ", th$diam_max_cm,
        " cm or more. Large stems hold much of the biomass, so each one is worth checking.")),
    units)
}

#' Check points of measurement and heights
#'
#' @param stem stem table
#' @param plot plot table, or NULL
#' @param th thresholds
#'
#' @return table of flags
#'
chkPomHeight <- function(stem, plot = NULL, th = rawCheckDefault()) {
  pom <- chkCol(stem, "pom_m", NA_real_)
  h <- chkCol(stem, "height_m", NA_real_)
  d <- chkCol(stem, "diam_cm", NA_real_)
  code <- chkCol(stem, "code", NA_character_)
  pom_def <- if (is.null(plot)) rep(NA_real_, nrow(stem)) else
    plot$meas_pom_default_m[match(stem$plot_id, plot$plot_id)]
  moved <- chkHas(code, "U") | chkHas(code, "I")

  # Heights far from a height-diameter model fitted to the table
  hd <- NULL
  ok <- !is.na(h) & !is.na(d) & h > 0 & d > 0
  if (sum(ok) >= 30) {
    fit <- stats::lm(log(h[ok]) ~ log(d[ok]) + I(log(d[ok])^2))
    res <- rep(NA_real_, nrow(stem))
    res[ok] <- stats::residuals(fit) / stats::sd(stats::residuals(fit))
    out <- !is.na(res) & abs(res) > th$hd_sd
    hd <- chkFlag(stem, out, "Heights far from the height-diameter model", "Height",
      "warning", "height_m", paste0("The height is ",
        ifelse(res[out] > 0, "taller", "shorter"), " than expected for a diameter of ",
        signif(d[out], 3), " cm, by ", signif(abs(res[out]), 2), " standard deviations."))
  }

  rbind(
    chkFlag(stem, !is.na(pom) & pom <= 0, "Points of measurement of zero or less", "POM",
      "error", "pom_m", "The point of measurement must be more than zero."),
    chkFlag(stem, !is.na(pom) & pom > 50, "Points of measurement above 50 m", "POM",
      "error", "pom_m", "The point of measurement is above the maximum of the stem table, 50 m."),
    chkFlag(stem, !is.na(pom) & pom > th$pom_max_m & pom <= 50,
      "Points of measurement which may be in other units", "POM", "warning", "pom_m",
      paste0("The point of measurement is above ", th$pom_max_m,
        " m. Check the units of Point of measurement on the page Columns and units.")),
    chkFlag(stem, !is.na(pom) & !is.na(pom_def) & pom > 0 & pom <= th$pom_max_m &
        abs(pom - pom_def) > 0.05 & !moved,
      "Points of measurement which differ from the default", "POM", "warning", "pom_m",
      "The point of measurement is not the default of the plot, and the stem has no code for a buttress (U) or an irregular stem (I)."),
    chkFlag(stem, !is.na(h) & h <= 0, "Heights of zero or less", "Height", "error",
      "height_m", "The height must be more than zero. Leave it empty if it was not measured."),
    chkFlag(stem, !is.na(h) & h > 100, "Heights above 100 m", "Height", "error",
      "height_m", "The height is above the maximum of the stem table, 100 m."),
    chkFlag(stem, !is.na(h) & h > th$height_max_m & h <= 100, "Very tall trees", "Height",
      "warning", "height_m", paste0("The height is above ", th$height_max_m, " m.")),
    hd)
}

#' Check stem codes
#'
#' @param stem stem table
#'
#' @return table of flags
#'
chkCode <- function(stem) {
  code <- chkCol(stem, "code", NA_character_)
  d <- chkCol(stem, "diam_cm", NA_real_)
  pom <- chkCol(stem, "pom_m", NA_real_)
  h <- chkCol(stem, "height_m", NA_real_)
  none <- is.na(code) | code == ""
  both <- function(a, b) chkHas(code, a) & chkHas(code, b)
  rbind(
    chkFlag(stem, !none & grepl("[^ADSFMBTUIH]", code), "Codes which are not GEO-TREES codes",
      "Codes", "error", "code", "The code has characters other than A, D, S, F, M, B, T, U, I and H."),
    chkFlag(stem, both("A", "D"), "Stems both alive and dead", "Codes", "error", "code",
      "The code has both A (alive) and D (dead). Check the translation of the codes on the page Codes."),
    chkFlag(stem, chkHas(code, "M") & (!is.na(d) | !is.na(pom) | !is.na(h)),
      "Missing stems with a measurement", "Codes", "error", "code",
      "The stem is coded M (missing, not found), and has a diameter, point of measurement or height."),
    chkFlag(stem, none, "Stems without a code", "Codes", "warning", "code",
      "The stem has no code, so it is not included in AGB estimates."),
    chkFlag(stem, !none & !chkHas(code, "A") & !chkHas(code, "D"),
      "Stems neither alive nor dead", "Codes", "warning", "code",
      "The code has neither A (alive) nor D (dead), so the stem is not included in AGB density estimates."),
    chkFlag(stem, chkHas(code, "A") & !chkHas(code, "S") & !chkHas(code, "F") &
        !chkHas(code, "M"),
      "Live stems neither standing nor fallen", "Codes", "warning", "code",
      "The code has neither S (standing) nor F (fallen), so the stem is not included in AGB density estimates."),
    chkFlag(stem, chkHas(code, "T") & !is.na(d), "Stems broken below the POM with a diameter",
      "Codes", "warning", "code",
      "The stem is coded T (broken below the POM), where the diameter should not be measured."))
}

#' Check measurement dates
#'
#' @param stem stem table, with dates as `rawDate()` in ./raw.R gives them
#' @param th thresholds
#' @param today date of today, for tests
#'
#' @return table of flags
#'
chkDate <- function(stem, th = rawCheckDefault(), today = Sys.Date()) {
  date <- chkCol(stem, "measurement_date", NA_character_)
  # Decimal year of each date, at the start of the day, month or year
  yr <- suppressWarnings(as.numeric(substr(date, 1, 4)))
  dec <- ifelse(grepl("^\\d{4}\\.\\d+$", date), suppressWarnings(as.numeric(date)),
    yr + ifelse(grepl("^\\d{4}-\\d{2}", date),
      (suppressWarnings(as.numeric(substr(date, 6, 7))) - 0.5) / 12, 0.5))
  now <- as.numeric(format(today, "%Y")) + as.numeric(format(today, "%j")) / 366
  # Dates which `stemValCheck()` in ../func.R stops on: a decimal year, see
  # `decDate()`, after the start of next year. A month or a year is placed at
  # its midpoint, so any month or year from next year on
  next_yr <- as.numeric(format(today, "%Y")) + 1
  late <- !is.na(dec) & ifelse(grepl("^\\d{4}-\\d{2}-\\d{2}$", date),
    date > paste0(next_yr, "-01-01"),
    ifelse(grepl("^\\d{4}\\.\\d+$", date), dec > next_yr, yr >= next_yr)) %in% TRUE
  ok <- !is.na(dec) & !is.na(stem$plot_id)
  med <- tapply(dec[ok], stem$plot_id[ok], stats::median)
  far <- ok & abs(dec - med[as.character(stem$plot_id)]) > th$date_diff_yr
  rbind(
    chkFlag(stem, late, "Dates after the start of next year", "Dates", "error",
      "measurement_date", paste0("The measurement date is after 1 January ", next_yr,
        ", the latest date which the pipeline accepts.")),
    chkFlag(stem, !is.na(dec) & dec < 1900, "Dates before 1900", "Dates", "error",
      "measurement_date", "The measurement date is before 1900."),
    chkFlag(stem, !is.na(dec) & dec > now + 1 / 12 & !late,
      "Dates in the future", "Dates", "warning", "measurement_date",
      "The measurement date is in the future."),
    chkFlag(stem, far & dec >= 1900, "Dates far from the other dates of the plot", "Dates",
      "warning", "measurement_date", paste0("The measurement date is more than ",
        th$date_diff_yr, " years from the median date of the plot. ",
        "Day and month may be the wrong way round, or the record is of another census.")))
}

#' Check stem coordinates
#'
#' @param stem stem table
#' @param plot plot table, or NULL
#' @param pt table of GNSS points, from `rawFmtPt()` in ./raw.R, or NULL
#' @param th thresholds
#'
#' @return table of flags
#'
chkLoc <- function(stem, plot = NULL, pt = NULL, th = rawCheckDefault()) {
  if (is.null(stem$x_rel_m) || is.null(stem$y_rel_m)) {
    return(NULL)
  }
  x <- stem$x_rel_m
  y <- stem$y_rel_m
  has <- !is.na(x) & !is.na(y)
  part <- xor(is.na(x), is.na(y))

  # Extent of each plot: of its GNSS points, or from its dimensions, where
  # the longer side may be along X or Y
  ext <- NULL
  if (!is.null(pt) && all(c("plot_id", "x_rel_m", "y_rel_m") %in% names(pt))) {
    ext <- do.call(rbind, lapply(split(pt, pt$plot_id), function(i) {
      data.frame(plot_id = i$plot_id[1],
        x_min = min(i$x_rel_m, na.rm = TRUE), x_max = max(i$x_rel_m, na.rm = TRUE),
        y_min = min(i$y_rel_m, na.rm = TRUE), y_max = max(i$y_rel_m, na.rm = TRUE))
    }))
  }
  if (!is.null(plot)) {
    side <- pmax(plot$plot_length_m, plot$plot_width_m)
    e2 <- data.frame(plot_id = plot$plot_id, x_min = 0, x_max = side, y_min = 0, y_max = side)
    e2 <- e2[!is.na(side) & !e2$plot_id %in% ext$plot_id, , drop = FALSE]
    ext <- rbind(ext, e2)
  }
  outside <- rep(FALSE, nrow(stem))
  if (!is.null(ext) && nrow(ext) > 0) {
    e <- ext[match(stem$plot_id, ext$plot_id), ]
    tol_x <- (e$x_max - e$x_min) * th$outside_pct / 100
    tol_y <- (e$y_max - e$y_min) * th$outside_pct / 100
    outside <- has & !is.na(e$x_min) & is.finite(e$x_min) &
      (x < e$x_min - tol_x | x > e$x_max + tol_x | y < e$y_min - tol_y | y > e$y_max + tol_y)
  }

  # Stems of one tree far apart
  apart <- rep(FALSE, nrow(stem))
  tree <- chkCol(stem, "tree_id", NA_character_)
  key <- ifelse(is.na(tree) | is.na(stem$plot_id) | !has, NA_character_,
    paste(stem$plot_id, tree, sep = "\r"))
  multi <- names(which(table(key) > 1))
  if (length(multi) > 0) {
    i <- which(key %in% multi)
    span <- tapply(i, key[i], function(j) {
      sqrt(diff(range(x[j]))^2 + diff(range(y[j]))^2)
    })
    apart[i] <- span[key[i]] > th$tree_dist_m
  }

  # Plots where some stems have coordinates, and some do not
  n_miss <- tapply(!has, stem$plot_id, sum)
  n_all <- tapply(!has, stem$plot_id, length)
  some <- names(n_miss)[n_miss > 0 & n_miss < n_all]

  rbind(
    chkFlag(stem, part, "Stems with one coordinate", "Location", "warning",
      ifelse(is.na(x[part]), "x_rel_m", "y_rel_m"),
      "The stem has an X or a Y coordinate, but not both."),
    chkFlag(stem, outside, "Stems outside their plot", "Location", "warning", "x_rel_m",
      paste0("The stem is more than ", th$outside_pct, "% of the plot side outside its plot, at X ",
        signif(x[outside], 4), ", Y ", signif(y[outside], 4), ".")),
    chkFlag(stem, apart, "Stems of one tree far apart", "Location", "warning", "tree_id",
      paste0("The stems of this tree are more than ", th$tree_dist_m, " m apart.")),
    chkFlagPlot(some, "Plots with stems without coordinates", "Location", "warning",
      "x_rel_m", n_miss[some], paste0(n_miss[some], " of ", n_all[some],
        " stems of this plot have no coordinates.")))
}

#' Check taxonomic names
#'
#' @param stem stem table
#' @param n_max names are compared with each other only if there are no
#'     more than this many
#'
#' @return table of flags
#'
chkTaxon <- function(stem, n_max = 3000) {
  nm <- chkCol(stem, "taxon_name", NA_character_)
  code <- chkCol(stem, "code", NA_character_)
  if (all(is.na(nm))) {
    return(chkFlagPlot(NA, "No taxonomic names", "Taxonomy", "warning", "taxon_name", NA,
      "No stem has a taxonomic name, so wood density is the mean of the plot for every stem."))
  }
  genus <- sub("\\s.*$", "", nm)
  odd <- !is.na(nm) & (grepl("[0-9]", nm) | grepl("aceae$", genus, ignore.case = TRUE) |
    grepl("[^[:alpha:][:space:].×x-]", nm))
  no_sp <- !is.na(nm) & (!grepl("\\s", trimws(nm)) |
    grepl("\\s(sp|spp|indet|sp[0-9]+)\\.?$", nm, ignore.case = TRUE) |
    grepl("^(indet|unknown|unidentified|desconocido|nn)", nm, ignore.case = TRUE))

  # Names which differ from a more frequent name by one letter
  near <- rep(FALSE, nrow(stem))
  near_to <- rep(NA_character_, nrow(stem))
  n <- sort(table(nm), decreasing = TRUE)
  u <- names(n)
  if (length(u) > 1 && length(u) <= n_max) {
    d <- utils::adist(tolower(u))
    for (j in seq_along(u)[-1]) {
      k <- which(d[j, seq_len(j - 1)] == 1)
      # Names of the same genus with epithets of one letter are not typos
      if (length(k) > 0 && nchar(u[j]) > 5) {
        near[nm %in% u[j]] <- TRUE
        near_to[nm %in% u[j]] <- u[k[1]]
      }
    }
  }
  # Genera which differ from a more frequent genus by one letter
  g <- sort(table(genus[!near]), decreasing = TRUE)
  ug <- names(g)
  if (length(ug) > 1 && length(ug) <= n_max) {
    d <- utils::adist(tolower(ug))
    for (j in seq_along(ug)[-1]) {
      k <- which(d[j, seq_len(j - 1)] == 1)
      if (length(k) > 0 && nchar(ug[j]) > 4) {
        hit <- !near & genus %in% ug[j]
        near[hit] <- TRUE
        near_to[hit] <- ug[k[1]]
      }
    }
  }
  rbind(
    chkFlag(stem, is.na(nm) & !chkHas(code, "M"), "Stems without a taxonomic name",
      "Taxonomy", "warning", "taxon_name",
      "The stem has no taxonomic name, so its wood density is the mean of the plot."),
    chkFlag(stem, odd, "Names with unusual characters", "Taxonomy", "warning", "taxon_name",
      "The name has digits or symbols, or a family name in place of the genus."),
    chkFlag(stem, near, "Names which may be misspelt", "Taxonomy", "warning", "taxon_name",
      paste0("The name, or its genus, differs by one letter from a more frequent one, ",
        near_to[near], ".")),
    chkFlag(stem, no_sp & !odd, "Names not identified to species", "Taxonomy", "warning",
      "taxon_name", "The name has no species epithet, so wood density is that of the genus, the family or the plot."))
}

#' Check tables which were formatted from raw tables
#'
#' @param fmt formatted tables, from `rawFmt()` in ./raw.R
#' @param th thresholds, see `rawCheckDefault()`
#' @param cols optional named list of the column spec tables of the
#'     templates, to flag values outside the ranges which the pipeline
#'     accepts as errors, see `chkRange()`
#'
#' @return table of flags, one row per record and check, most severe
#'     first: `group`, `check`, `severity`, `record_id`, `plot_id`,
#'     `stem_id`, `column`, `value`, `message`, and `file` and `row`, where
#'     the record is in the raw tables. Flags of a plot, of the whole
#'     table, or of a table other than the stem table have no `record_id`
#'
rawCheck <- function(fmt, th = rawCheckDefault(), cols = NULL) {
  rng <- if (is.null(cols)) list() else chkRange(fmt, cols)
  th <- utils::modifyList(rawCheckDefault(), th[!vapply(th, is.null, logical(1))])
  stem <- fmt$stem

  # Values which could not be read
  pr <- fmt$problems[fmt$problems$table == "stem", , drop = FALSE]
  bad <- if (nrow(pr) > 0) {
    i <- match(pr$record_id, stem$record_id)
    data.frame(group = "Format", check = paste0("Values which could not be read: ", pr$message),
      severity = "error", record_id = pr$record_id,
      plot_id = as.character(chkCol(stem, "plot_id")[i]),
      stem_id = as.character(chkCol(stem, "stem_id")[i]),
      column = pr$column, value = pr$value,
      message = paste0(pr$message, ", in column ", pr$raw_column, " of the raw table."),
      stringsAsFactors = FALSE)
  }
  # Values of the other tables which could not be read: errors in the
  # columns which are needed
  pp <- fmt$problems[fmt$problems$table != "stem", , drop = FALSE]
  bad_tab <- if (nrow(pp) > 0) {
    need <- mapply(function(t, v) isTRUE(raw_vars[[t]][[v]]$need), pp$table, pp$column)
    data.frame(group = unname(chk_groups[pp$table]),
      check = paste0("Values which could not be read: ", pp$message),
      severity = ifelse(need, "error", "warning"), record_id = NA_integer_,
      plot_id = NA_character_, stem_id = NA_character_, column = pp$column, value = pp$value,
      message = paste0(pp$message, ", in column ", pp$raw_column, " of the raw ",
        vapply(pp$table, function(t) raw_tables[[t]]$name, character(1)), "."),
      file = NA_character_, row = as.integer(pp$record_id), stringsAsFactors = FALSE)
  }

  # Plots of the stem table without GNSS points
  no_pt <- if (!is.null(fmt$pt)) {
    chkFlagPlot(setdiff(unique(stem$plot_id[!is.na(stem$plot_id)]), fmt$pt$plot_id),
      "Plots without GNSS points", "IDs", "error", "plot_id", NA,
      "The stem table has this plot, and the table of GNSS points does not.")
  }

  # A default point of measurement and a minimum diameter which the
  # pipeline warns about
  pom <- if (!is.null(fmt$plot$meas_pom_default_m)) {
    i <- which(!is.na(fmt$plot$meas_pom_default_m) & fmt$plot$meas_pom_default_m > 2)
    chkFlagPlot(fmt$plot$plot_id[i], "Default point of measurement above 2 m", "POM",
      "warning", "meas_pom_default_m", fmt$plot$meas_pom_default_m[i],
      "The default point of measurement of the plot is above 2 m. Are the units right?")
  }
  pom <- rbind(pom, if (!is.null(fmt$plot$meas_diam_min_cm)) {
    i <- which(!is.na(fmt$plot$meas_diam_min_cm) & fmt$plot$meas_diam_min_cm > 10)
    chkFlagPlot(fmt$plot$plot_id[i], "Minimum diameter above 10 cm", "Diameter",
      "warning", "meas_diam_min_cm", fmt$plot$meas_diam_min_cm[i],
      "The minimum diameter of stems measured in the plot is above 10 cm. Are the units right?")
  })

  out <- rbind(bad, rng$stem, pom, chkSite(stem), chkId(stem), no_pt, chkDiam(stem, fmt$plot, th),
    chkPomHeight(stem, fmt$plot, th), chkCode(stem), chkDate(stem, th),
    chkLoc(stem, fmt$plot, fmt$pt, th), chkTaxon(stem))
  if (is.null(out)) {
    out <- data.frame(group = character(0), check = character(0), severity = character(0),
      record_id = integer(0), plot_id = character(0), stem_id = character(0),
      column = character(0), value = character(0), message = character(0),
      stringsAsFactors = FALSE)
  }
  src <- fmt$source[match(out$record_id, fmt$source$record_id), c("file", "row"), drop = FALSE]
  out$file <- src$file
  out$row <- src$row
  out <- rbind(out, bad_tab, rng$other, chkTables(fmt, th))
  out <- out[order(out$severity != "error"), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Number of records flagged by each check
#'
#' @param flags table of flags, from `rawCheck()`
#'
#' @return data frame with one row per check, errors first: `group`,
#'     `check`, `severity` and `n`
#'
rawCheckSummary <- function(flags) {
  if (nrow(flags) == 0) {
    return(data.frame(group = character(0), check = character(0),
      severity = character(0), n = integer(0)))
  }
  key <- paste(flags$severity, flags$group, flags$check, sep = "\r")
  first <- !duplicated(key)
  out <- data.frame(group = flags$group[first], check = flags$check[first],
    severity = flags$severity[first], n = as.integer(table(key)[key[first]]),
    stringsAsFactors = FALSE)
  out <- out[order(out$severity != "error", -out$n), , drop = FALSE]
  rownames(out) <- NULL
  out
}
