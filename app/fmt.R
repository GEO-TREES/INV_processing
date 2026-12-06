# Format tables uploaded in the GEO-TREES Shiny app
# Used by the format script the app writes for an acquisition, 
# ./site_config/<SITE>/<ACQUISITION>/fmt.R, see `app_fmt_script` below

# Tables uploaded in the app are already in the GEO-TREES format, see
# ./templates/, so they are only tidied, checked, and written to `outdir` 
# under the file names expected by the other steps. The same function runs
# when an acquisition is processed again without the app, so the result is 
# the same

#' Tables of an acquisition which can be uploaded in the app
#'
#' `file` is the name of the table in the raw data directory, `out` its 
#' name in the outputs of the format step, fmt, `cols` the name of its 
#' column spec table, see ./00_param.R, and `need` the columns which must be
#' uploaded.
#' Other columns of the template are added, empty, if they are missing
#'
app_tables <- list(
  plot = list(label = "Plot meta-data", file = "plot.csv", out = "plot.csv",
    cols = "plot_cols", required = TRUE,
    need = c("plot_id", "plot_planar", "plot_length_m", "plot_width_m", 
      "meas_diam_min_cm", "meas_pom_default_m", "meas_tree_stem", 
      "meas_tree_group", "meas_dead", "meas_fallen", "meas_liana", 
      "meas_palm", "meas_bamboo", "meas_plot_loc", "meas_stem_loc"),
    help = "One row per plot: dimensions and measurement methods."),
  pt = list(label = "Plot GNSS survey points", file = "pt.csv", out = "plot_pt.csv",
    cols = "pt_cols", required = TRUE,
    need = c("plot_id", "point_id", "x_rel_m", "y_rel_m"),
    help = "One row per GNSS survey point: plot corners, and any points between them."),
  stem = list(label = "Stem measurements", file = "stem.csv", out = "stem.csv",
    cols = "stem_cols", required = TRUE,
    need = c("plot_id", "stem_id", "taxon_name", "diam_cm", "code"),
    help = "One row per stem measurement."),
  taxon = list(label = "Taxonomy", file = "taxon.csv", out = "taxon.csv",
    cols = "taxon_cols", required = FALSE, need = c("taxon_name"),
    help = "Family, genus and species of each taxonomic name."),
  height = list(label = "Height-diameter measurements", file = "height.csv", 
    out = "height.csv", cols = "height_cols", required = FALSE, 
    need = c("diam_cm", "height_m"),
    help = "Used to fit a local height-diameter model."),
  wd = list(label = "Wood density measurements", file = "wd.csv", out = "wd.csv",
    cols = "wd_cols", required = FALSE, need = c("taxon_name", "wood_density_gcm3"),
    help = "Local wood density estimates for taxonomic names."),
  stem_dup = list(label = "Repeat diameter measurements", file = "stem_dup.csv", 
    out = "stem_dup.csv", cols = "stem_dup_cols", required = FALSE, 
    need = c("plot_id", "stem_id", "diam_cm"),
    help = "Used to estimate diameter measurement error."),
  subplot = list(label = "Field subplot bounds", file = "subplot.csv", 
    out = "subplot.csv", cols = "subplot_cols", required = FALSE, 
    need = c("plot_id", "subplot_id", "x_rel_min_m", "x_rel_max_m", 
      "y_rel_min_m", "y_rel_max_m"),
    help = "Used to place stems without coordinates."))

#' Format script written by the app for an acquisition
#'
#' The first line marks the script as written by the app, so the app can 
#' replace it. Format scripts written by hand are never replaced
#'
app_fmt_script <- c(
  "# Format tables uploaded in the GEO-TREES Shiny app",
  "# Written by ./app/app.R. The tables in the raw data directory are in the",
  "# GEO-TREES format, see ./templates/, or are raw tables with a mapping,",
  "# `fmt_map.yaml`, which says how they are formatted. They are formatted,",
  "# tidied and checked by `appFmt()` in ./app/fmt.R, and written to `outdir`",
  "# `code_dir`, the directory of the pipeline code, is set by `runSite()`",
  "",
  "source(file.path(code_dir, \"app\", \"fmt.R\"), local = TRUE)",
  "appFmt(indir, outdir, param, environment())")

#' Was a format script written by the app?
#'
#' @param file path of ./site_config/<SITE>/<ACQUISITION>/fmt.R
#'
#' @return logical, FALSE if the file does not exist
#'
appFmtIsApp <- function(file) {
  file.exists(file) && identical(readLines(file, n = 1), app_fmt_script[1])
}

#' Convert a column read as text to the class of its template
#'
#' @param x character vector
#' @param class class in the column spec table
#' @param name name of the column, for messages
#'
#' @return vector of class `class`. Stops if values can't be converted
#'
appFmtClass <- function(x, class, name) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA")] <- NA
  out <- switch(class,
    character = x,
    numeric = suppressWarnings(as.numeric(x)),
    integer = suppressWarnings(as.integer(x)),
    logical = {
      l <- rep(NA, length(x))
      l[toupper(x) %in% c("TRUE", "T", "YES", "Y", "1")] <- TRUE
      l[toupper(x) %in% c("FALSE", "F", "NO", "N", "0")] <- FALSE
      l
    },
    POSIXct = as.POSIXct(x, tz = "UTC", 
      tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d")),
    stop("Don't know how to convert `", name, "` to ", class))
  bad <- !is.na(x) & is.na(out)
  if (any(bad)) {
    stop("`", name, "` must be ", class, ", but has values which are not: ",
      paste(utils::head(unique(x[bad]), 5), collapse = ", "), call. = FALSE)
  }
  out
}

#' Read a .csv file as text
#'
#' @param file path of the file
#' @param ... passed to `read.csv()`
#'
#' @return data frame of character columns. A byte order mark, which
#'     spreadsheet software adds, is removed from the first column name. 
#'     Stops if the file can't be read in full, where `read.csv()` gives a
#'     warning and returns the rows it could read
#'
appReadCsv <- function(file, ...) {
  x <- tryCatch(
    utils::read.csv(file, colClasses = "character", check.names = FALSE, ...),
    warning = function(w) {
      stop("Could not read ", basename(file), ": ", conditionMessage(w), call. = FALSE)
    })
  names(x)[1] <- sub("^\xef\xbb\xbf", "", names(x)[1], useBytes = TRUE)
  x
}

#' Read and tidy one uploaded table
#'
#' @param file path of the table, a .csv file
#' @param name name of the table in `app_tables`
#' @param cols column spec table of the table
#' @param param parameters, for `site_id` and `acquisition_id`
#' @param ptFormat,decDate,dateRes functions from ./func.R
#'
#' @return data frame with the columns of `cols`, in order, with their 
#'     classes. Columns which are not in the template are dropped, with a 
#'     message, and columns of the template which are missing are added, 
#'     empty. Stops if a column in `need` is missing
#'
appFmtTable <- function(file, name, cols, param, ptFormat, decDate, dateRes) {
  x <- appReadCsv(file, na.strings = c("", "NA"), strip.white = TRUE)
  # `strip.white` leaves the spaces around values which are quoted
  x[] <- lapply(x, function(i) {
    i <- trimws(i)
    i[i %in% c("", "NA")] <- NA
    i
  })
  tab <- app_tables[[name]]

  # Corner coordinates can be given as longitude and latitude
  lonlat <- name == "pt" && all(c("longitude", "latitude") %in% names(x))

  need <- setdiff(tab$need, names(x))
  if (name == "pt" && !lonlat) {
    need <- c(need, setdiff(
      c("rover_easting_utm_m", "rover_northing_utm_m", "crs_epsg"), names(x)))
  }
  if (length(need) > 0) {
    stop("Table '", name, "' (", basename(file), ") is missing columns: ", 
      paste(need, collapse = ", "), call. = FALSE)
  }
  extra <- setdiff(names(x), c(cols$column_name, if (lonlat) c("longitude", "latitude")))
  if (length(extra) > 0) {
    message("Table '", name, "': columns not in the template are not used: ",
      paste(extra, collapse = ", "))
    x <- x[, !names(x) %in% extra, drop = FALSE]
  }
  added <- setdiff(cols$column_name, names(x))
  if (length(added) > 0) {
    message("Table '", name, "': columns of the template not in the file are empty: ",
      paste(added, collapse = ", "))
  }

  # IDs of the site and acquisition come from the parameters if missing
  if ("site_id" %in% cols$column_name && !"site_id" %in% names(x)) {
    x$site_id <- rep(param$site_id, nrow(x))
  }
  if ("acquisition_id" %in% cols$column_name && !"acquisition_id" %in% names(x)) {
    x$acquisition_id <- rep(as.character(param$acquisition_id), nrow(x))
  }

  if (name %in% c("stem", "stem_dup")) {
    # One record per row
    if (!"record_id" %in% names(x)) {
      x$record_id <- as.character(seq_len(nrow(x)))
    }
    # Dates as decimal years, with their resolution
    if ("measurement_date" %in% names(x)) {
      d <- x$measurement_date
      if (name == "stem" && !"measurement_date_res" %in% names(x)) {
        x$measurement_date_res <- NA_character_
      }
      is_date <- !is.na(d) & !is.na(dateRes(d)) & grepl("-", d)
      # A year alone, e.g. "2024", is a date, not a decimal year, unless the
      # table gives the resolution of the date
      no_res <- if (name == "stem") is.na(x$measurement_date_res) else TRUE
      is_date <- is_date | (!is.na(d) & grepl("^\\d{4}$", d) & no_res)
      if (name == "stem") {
        x$measurement_date_res[is_date] <- dateRes(d[is_date])
        # Decimal years without a resolution are days
        x$measurement_date_res[!is.na(d) & !is_date & is.na(x$measurement_date_res)] <- 
          "YYYY-MM-DD"
      }
      x$measurement_date[is_date] <- as.character(decDate(d[is_date]))
    }
  }
  if (name == "stem" && !"tree_id" %in% names(x)) {
    # Without tree IDs, each stem is a tree
    x$tree_id <- x$stem_id
  }

  if (lonlat) {
    for (i in c("longitude", "latitude", "x_rel_m", "y_rel_m")) {
      x[[i]] <- appFmtClass(x[[i]], "numeric", i)
    }
    if ("corner" %in% names(x)) {
      x$corner <- appFmtClass(x$corner, "logical", "corner")
    }
    if (!"site_id" %in% names(x)) {
      x$site_id <- param$site_id
    }
    x <- ptFormat(x, cols)
  }

  for (i in setdiff(cols$column_name, names(x))) {
    x[[i]] <- rep(NA_character_, nrow(x))
  }
  if (name == "pt" && all(is.na(x$corner))) {
    x$corner <- "TRUE"
  }
  x <- x[, cols$column_name, drop = FALSE]
  for (i in seq_len(nrow(cols))) {
    if (!inherits(x[[i]], cols$class[i])) {
      x[[i]] <- appFmtClass(x[[i]], cols$class[i], paste0(name, "$", cols$column_name[i]))
    }
  }
  x
}

#' Name of the mapping of raw tables in the raw data directory
app_raw_map <- "fmt_map.yaml"

#' Format the raw tables of a raw data directory as GEO-TREES tables
#'
#' Raw tables which were formatted on the pages "Format raw data" of the
#' app are saved as they were uploaded, with their mapping, `fmt_map.yaml`,
#' see `rawFmt()` in ./raw.R. The GEO-TREES tables are made from them each
#' time the format step is run
#'
#' @param indir directory of raw data, `raw_dir`
#' @param dir directory to write the tables to, as .csv files
#' @param code_dir directory of the pipeline code, to read ./raw.R if its
#'     functions are not loaded
#'
#' @return named character vector of the paths of the tables written,
#'     named as `app_tables`. Tables in `skip` of the mapping are not
#'     written. Empty if `indir` has no mapping
#'
appFmtRaw <- function(indir, dir, code_dir = NULL) {
  f <- file.path(indir, app_raw_map)
  if (!file.exists(f)) {
    return(character(0))
  }
  if (!exists("rawFmt", mode = "function")) {
    source(file.path(code_dir, "app", "raw.R"), local = TRUE)
  }
  map <- rawMapRead(f)
  fmt <- rawFmt(rawReadAll(map, indir), map)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  out <- character(0)
  for (i in setdiff(intersect(names(app_tables), names(fmt)), unlist(map$skip))) {
    if (!is.null(fmt[[i]])) {
      out[[i]] <- file.path(dir, app_tables[[i]]$file)
      utils::write.csv(fmt[[i]], out[[i]], row.names = FALSE, na = "")
    }
  }
  out
}

#' Format the tables of an acquisition uploaded in the app
#'
#' Run by ./site_config/<SITE>/<ACQUISITION>/fmt.R, see `app_fmt_script`.
#' A table is read from its file in the GEO-TREES format in `indir`, e.g.
#' `stem.csv`. Without that file, it is made from the raw tables of `indir`
#' and their mapping, see `appFmtRaw()`
#'
#' @param indir directory of raw data, `raw_dir`
#' @param outdir output directory of the format step, fmt
#' @param param parameters, from ./00_param.R
#' @param env environment of the step, with the column spec tables, e.g.
#'     `stem_cols`, and the functions of ./func.R
#'
#' @return invisibly, a named list of the tables
#'
appFmt <- function(indir, outdir, param, env = parent.frame()) {
  raw <- appFmtRaw(indir, tempfile("raw_fmt_"),
    if (exists("code_dir", envir = env)) get("code_dir", envir = env))
  if (length(raw) > 0) {
    message("Tables formatted from raw tables, see ", file.path(indir, app_raw_map), ": ",
      paste(names(raw), collapse = ", "))
  }
  tabs <- lapply(setNames(names(app_tables), names(app_tables)), function(i) {
    f <- file.path(indir, app_tables[[i]]$file)
    if (!file.exists(f) && i %in% names(raw)) {
      f <- raw[[i]]
    }
    if (!file.exists(f)) {
      if (app_tables[[i]]$required) {
        stop("Table '", i, "' not found: ", f, call. = FALSE)
      }
      return(NULL)
    }
    appFmtTable(f, i, get(app_tables[[i]]$cols, envir = env), param,
      ptFormat = get("ptFormat", envir = env), 
      decDate = get("decDate", envir = env), 
      dateRes = get("dateRes", envir = env))
  })

  # Check columns and values, see ./func.R
  colCheck <- get("colCheck", envir = env)
  for (i in names(tabs)) {
    if (!is.null(tabs[[i]])) {
      tryCatch(colCheck(tabs[[i]], get(app_tables[[i]]$cols, envir = env)),
        error = function(e) {
          stop("Table '", i, "': ", conditionMessage(e), call. = FALSE)
        })
    }
  }
  get("valCheck", envir = env)(
    plot = tabs$plot, stem = tabs$stem, pt = tabs$pt, taxon = tabs$taxon,
    height = tabs$height, wd = tabs$wd, dup = tabs$stem_dup, 
    subplot = tabs$subplot,
    cols = lapply(c(plot = "plot", stem = "stem", pt = "pt", height = "height",
      dup = "stem_dup", subplot = "subplot"), 
      function(y) get(paste0(y, "_cols"), envir = env)))

  # Tables from a previous run which are no longer uploaded
  for (i in names(tabs)) {
    f <- file.path(outdir, app_tables[[i]]$out)
    if (is.null(tabs[[i]])) {
      unlink(f)
    } else {
      utils::write.csv(tabs[[i]], f, row.names = FALSE)
    }
  }
  message("Tables formatted: ", 
    paste(names(tabs)[!vapply(tabs, is.null, logical(1))], collapse = ", "))
  invisible(tabs)
}
