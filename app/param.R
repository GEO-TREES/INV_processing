# Functions to build, write and read param.yaml in the GEO-TREES Shiny app
# Used by ./app/app.R, and tested in ./tests/test_app.R

# These functions don't use shiny, so they can be tested without the app. The
# parameters are those read and checked by ./00_param.R, with the defaults of 
# ./templates/param.yaml

#' Default parameters
#'
#' @return named list, in the order parameters are written to param.yaml
#'
appParamDefault <- function() {
  list(
    site_id = "",
    acquisition_id = "",
    product_version = "v1",
    out_dir = "",
    raw_dir = "",
    quad_dim = c(50, 50),
    opt_s3 = FALSE,
    height_method = "regional",
    wd_method = "regional",
    taxon_method = "wfo",
    polygon_method = "procrustes",
    outside_max_dist_m = 0,
    corner_error = "none",
    corner_outlier_dist_m = 10,
    quad_grid_tol = 0.1,
    quad_origin = "centre",
    height_field = "best",
    agbd_diam_min_cm = 10,
    include_broken = TRUE,
    multi_stem_method = "stem",
    unmapped_method = "exclude",
    missing_diam_method = "exclude",
    taper_method = "none",
    agb_method = "regional",
    stem_allometry = FALSE,
    growth_form_exclude = character(0),
    crown_method = "none",
    diam_error = "chave2004",
    rocrate = list(
      author_name = "",
      author_email = "",
      affiliation = "",
      license = "TERMS.md"))
}

#' First processing step which uses each parameter
#'
#' When a parameter changes, this step and those after it are run again, see
#' `appStepFrom()`. Steps are in the order of `step_order` in ./run.R.
#' Parameters which are not listed, e.g. the directories, are used by the
#' first step
#'
app_param_step <- c(
  agbd_diam_min_cm = "05_record_fil",
  include_broken = "05_record_fil",
  growth_form_exclude = "05_record_fil",
  missing_diam_method = "05_record_fil",
  wd_method = "02_wd",
  taxon_method = "01_taxa",
  height_method = "03_height",
  height_field = "03_height",
  height_custom = "03_height",
  taper_method = "03_height",
  taper_species = "03_height",
  taper_custom = "03_height",
  multi_stem_method = "04_agb_stem",
  stem_allometry = "04_agb_stem",
  stem_allometry_custom = "04_agb_stem",
  agb_method = "04_agb_stem",
  agb_custom = "04_agb_stem",
  quad_dim = "06_quad",
  quad_origin = "06_quad",
  quad_grid_tol = "06_quad",
  polygon_method = "06_quad",
  corner_outlier_dist_m = "06_quad",
  outside_max_dist_m = "06_quad",
  corner_error = "06_quad",
  diam_error = "07_agb_mc",
  crown_method = "07_agb_mc",
  crown_custom = "07_agb_mc",
  unmapped_method = "07_agb_mc",
  product_version = "10_brm",
  rocrate = "10_brm")

#' Default directories of an acquisition
#'
#' @param site_id,acquisition_id IDs
#' @param product_version name of the version of the outputs, `product_version`
#'     in param.yaml. The default output directory and the directory of the 
#'     parameters file are named by it
#'
#' @return list with the default `raw_dir` and `out_dir`, the acquisition 
#'     directory `acq_dir`, and the path of the parameters file `p_file`
#'
appDirs <- function(site_id, acquisition_id, product_version = "v1") {
  if (is.null(product_version) || !nzchar(trimws(product_version))) {
    product_version <- "v1"
  }
  inv <- file.path("./dat/sites", site_id, "INV", acquisition_id)
  acq_dir <- file.path("./site_config", site_id, acquisition_id)
  list(
    raw_dir = file.path(inv, "L0", "v1"),
    out_dir = file.path(inv, product_version),
    acq_dir = acq_dir,
    p_file = file.path(acq_dir, product_version, "param.yaml"))
}

#' Name of the version of the outputs of a parameters file
#'
#' As in ./00_param.R: `product_version`, or the name of the output 
#' directory in a parameters file written before `product_version` was added
#'
#' @param p parameters
#'
#' @return string, "v1" if the file has neither
#'
appOutLabel <- function(p) {
  if (length(p$product_version) == 1 && nzchar(trimws(as.character(p$product_version)))) {
    return(trimws(as.character(p$product_version)))
  }
  if (length(p$out_dir) == 1 && nzchar(trimws(p$out_dir))) {
    return(gsub("[^A-Za-z0-9_-]+", "-", basename(trimws(p$out_dir))))
  }
  "v1"
}

#' Name of the download of the outputs of a run
#'
#' The levels of the directories of official GEO-TREES uploads, as in the
#' names of the L1, L2 and L3 files written by ../10_brm.R:
#' <SITE>_INV_<ACQUISITION>_<PRODUCT VERSION>_<SOFTWARE VERSION>. The download
#' holds every level, so the name has no level. The software version is that
#' of the code which made the outputs, read from the name of the L1 stem
#' table, or of the code now if there is no such file
#'
#' @param p parameters, with `site_id`, `acquisition_id` and `product_version` 
#'     or `out_dir`
#' @param ver_dir output directory, `out_dir`
#' @param software_version version of the code now, e.g. "v0.1"
#'
#' @return file name, e.g. "PanamaCanal_INV_2023_v1_v0-1.zip"
#'
appZipName <- function(p, ver_dir, software_version) {
  f <- list.files(file.path(ver_dir, "L1"), "_L1_stem\\.csv$")
  if (length(f) == 1) {
    return(paste0(sub("_L1_stem\\.csv$", "", f), ".zip"))
  }
  paste0(paste(p$site_id, "INV", p$acquisition_id, gsub("_", "-", appOutLabel(p)),
    gsub("\\.", "-", software_version), sep = "_"), ".zip")
}

#' Path of the cache of name matches of a run
#'
#' As in `wfoCacheLoad()` in ./run.R: `01_taxa/wfo_cache.csv` in the output
#' directory. Nothing is written with the raw data. Where the output
#' directory has no cache yet, a `wfo_cache.csv` supplied with the raw data
#' is used: in the raw data directory, else in the directory containing it,
#' else one directory further up
#'
#' @param indir raw data directory, `raw_dir`
#' @param ver_dir output directory, `out_dir`
#' @param seed logical, if TRUE a cache supplied with the raw data is copied
#'     to the output directory, to add matches to it. If FALSE its own path
#'     is returned, to read it
#'
appWfoPath <- function(indir, ver_dir, seed = FALSE) {
  f <- file.path(ver_dir, "01_taxa", "wfo_cache.csv")
  if (file.exists(f)) {
    return(f)
  }
  f_in <- file.path(c(indir, dirname(indir), dirname(dirname(indir))), "wfo_cache.csv")
  f_in <- f_in[file.exists(f_in)]
  if (length(f_in) == 0) {
    return(f)
  }
  if (!seed) {
    return(f_in[1])
  }
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  file.copy(f_in[1], f)
  f
}

#' Ask for a directory with the folder dialog of the computer
#'
#' The app runs in R on the computer of the user, so R can open the dialog.
#' `options(inv.dir_choose = function(caption, start) ...)` replaces the
#' dialog, for tests.
#'
#' @param caption title of the dialog
#' @param start directory the dialog starts in, used if it exists
#'
#' @return path of the directory, NULL if the dialog was cancelled. Stops if
#'     no dialog can be opened, e.g. on a server.
#'
appDirChoose <- function(caption = "Choose a folder", start = "") {
  mock <- getOption("inv.dir_choose")
  if (is.function(mock)) {
    return(mock(caption, start))
  }
  start <- if (nzchar(start) && dir.exists(start)) normalizePath(start) else getwd()
  sys <- Sys.info()[["sysname"]]
  out <- if (sys == "Darwin") {
    # Shown by the application in front, the browser, so it is not hidden
    # behind it. Cancel gives an error status and no output.
    q <- function(x) gsub("([\"\\\\])", "\\\\\\1", x, perl = TRUE)
    scr <- c("tell application (path to frontmost application as text)",
      paste0("set f to choose folder with prompt \"", q(caption),
        "\" default location (POSIX file \"", q(start), "\")"),
      "end tell", "POSIX path of f")
    res <- suppressWarnings(system2("osascript",
      as.vector(rbind("-e", shQuote(scr))), stdout = TRUE, stderr = FALSE))
    if (!length(res) && !nzchar(Sys.which("osascript"))) {
      stop("No folder dialog")
    }
    res
  } else if (sys == "Windows") {
    utils::choose.dir(default = start, caption = caption)
  } else if (nzchar(Sys.which("zenity")) && nzchar(Sys.getenv("DISPLAY"))) {
    suppressWarnings(system2("zenity", c("--file-selection", "--directory",
      paste0("--title=", shQuote(caption)), paste0("--filename=", shQuote(paste0(start, "/")))),
      stdout = TRUE, stderr = FALSE))
  } else if (nzchar(Sys.getenv("DISPLAY")) && capabilities("tcltk") &&
    requireNamespace("tcltk", quietly = TRUE)) {
    tcltk::tk_choose.dir(default = start, caption = caption)
  } else {
    stop("No folder dialog")
  }
  out <- out[!is.na(out) & nzchar(out)]
  if (!length(out)) {
    return(NULL)
  }
  sub("(?<=.)/+$", "", out[1], perl = TRUE)
}

#' Write a directory relative to the workspace, if it is inside it
#'
#' @param path path of a directory
#' @param root workspace
#'
#' @return `./<path>` for a directory inside `root`, otherwise the absolute
#'     path, with forward slashes
#'
appDirRel <- function(path, root = getwd()) {
  path <- sub("(?<=.)/+$", "", normalizePath(path, winslash = "/", mustWork = FALSE), perl = TRUE)
  root <- sub("/+$", "", normalizePath(root, winslash = "/", mustWork = FALSE))
  if (identical(path, root)) {
    return(".")
  }
  if (startsWith(path, paste0(root, "/"))) {
    return(paste0("./", substring(path, nchar(root) + 2)))
  }
  path
}

#' Check an ID can be used in file names and directories
#'
#' @param x value
#'
#' @return logical
#'
appIdOk <- function(x) {
  length(x) == 1 && !is.na(x) && grepl("^[A-Za-z0-9-]+$", x)
}

#' Check the name of a version of the outputs, `product_version`
#'
#' As in ./00_param.R: as an ID, and underscores
#'
#' @param x value
#'
#' @return logical
#'
appVersionOk <- function(x) {
  length(x) == 1 && !is.na(x) && grepl("^[A-Za-z0-9_-]+$", x)
}

#' Parse named numbers typed as text
#'
#' @param x string, e.g. "a = 57.1, b = 0.73", separated by commas, 
#'     semi-colons or new lines
#'
#' @return named list of numbers, e.g. list(a = 57.1, b = 0.73). Stops if
#'     a name or a number is not valid
#'
appParseNamed <- function(x) {
  x <- trimws(unlist(strsplit(paste(x, collapse = "\n"), "[,;\n]")))
  x <- x[nzchar(x)]
  if (length(x) == 0) {
    stop("No parameters given, e.g. a = 57.1, b = 0.73")
  }
  kv <- strsplit(x, "[=:]")
  bad <- vapply(kv, length, integer(1)) != 2
  if (any(bad)) {
    stop("Parameters must be given as name = value, not: ", 
      paste(x[bad], collapse = ", "))
  }
  nm <- trimws(vapply(kv, `[`, character(1), 1))
  val <- suppressWarnings(as.numeric(trimws(vapply(kv, `[`, character(1), 2))))
  if (anyNA(val)) {
    stop("Parameter values must be numbers: ", paste(x[is.na(val)], collapse = ", "))
  }
  if (any(!grepl("^[A-Za-z][A-Za-z0-9_.]*$", nm)) || anyDuplicated(nm)) {
    stop("Parameter names must be unique, and start with a letter: ", 
      paste(nm, collapse = ", "))
  }
  setNames(as.list(val), nm)
}

#' Format named numbers as text, the inverse of `appParseNamed()`
#'
#' @param x named list of numbers
#'
#' @return string, e.g. "a = 57.1, b = 0.73"
#'
appFormatNamed <- function(x) {
  if (length(x) == 0) {
    return("")
  }
  x <- unlist(x)
  paste(names(x), "=", format(x, digits = 15, trim = TRUE), collapse = ", ")
}

#' Parse a covariance matrix typed as text
#'
#' @param x string, one row of the matrix per line, values separated by 
#'     commas or spaces, rows and columns in the order of the parameters
#' @param par names of the parameters
#'
#' @return named list of named lists, as `vcov` in param.yaml. Stops if the
#'     text is not a symmetric matrix with one row per parameter
#'
appVcovParse <- function(x, par) {
  rows <- trimws(unlist(strsplit(paste(x, collapse = "\n"), "\n")))
  rows <- rows[nzchar(rows)]
  val <- lapply(strsplit(rows, "[,;[:space:]]+"), function(i) {
    suppressWarnings(as.numeric(i[nzchar(i)]))
  })
  n <- length(par)
  if (length(val) != n || any(vapply(val, length, integer(1)) != n)) {
    stop("The covariance matrix needs ", n, " rows of ", n, " numbers, in the ",
      "order of the parameters: ", paste(par, collapse = ", "))
  }
  m <- do.call(rbind, val)
  if (anyNA(m)) {
    stop("The covariance matrix must only hold numbers")
  }
  if (!isTRUE(all.equal(m, t(m))) || any(diag(m) < 0)) {
    stop("The covariance matrix must be symmetric, with variances >= 0 on its diagonal")
  }
  out <- lapply(seq_len(n), function(i) setNames(as.list(m[i, ]), par))
  setNames(out, par)
}

#' Format a covariance matrix to show it in a text input
#'
#' The inverse of `appVcovParse()`
#'
#' @param x `vcov` from param.yaml, a named list of named lists
#' @param par names of the parameters, which give the order of rows
#'
appVcovFormat <- function(x, par = names(x)) {
  if (length(x) == 0) {
    return("")
  }
  par <- union(intersect(par, names(x)), names(x))
  paste(vapply(par, function(i) {
    paste(vapply(par, function(j) {
      v <- x[[i]][[j]] %||% x[[j]][[i]] %||% 0
      format(v, digits = 15, trim = TRUE)
    }, character(1)), collapse = ", ")
  }, character(1)), collapse = "\n")
}

#' Parse names with a value typed as text, one per line or separated by ";"
#'
#' Used for `variables` of a fitted model, e.g. "agb_kg = AGB; dbh_cm = D", 
#' and for `taper_species`, e.g. "Ceiba pentandra = 0.0495".
#'
#' @param x string
#' @param numeric logical, are the values numbers?
#'
#' @return named list, NULL if `x` is empty. Stops if an item is not 
#'     name = value
#'
appPairsParse <- function(x, numeric = FALSE) {
  x <- trimws(unlist(strsplit(paste(x, collapse = "\n"), "[;\n]")))
  x <- x[nzchar(x)]
  if (length(x) == 0) {
    return(NULL)
  }
  pos <- regexpr("[=:]", x)
  nm <- trimws(substr(x, 1, pos - 1))
  val <- trimws(substr(x, pos + 1, nchar(x)))
  bad <- pos < 1 | !nzchar(nm) | !nzchar(val)
  if (any(bad)) {
    stop("must be given as name = value, not: ", paste(x[bad], collapse = "; "))
  }
  if (anyDuplicated(nm)) {
    stop("names must be unique: ", paste(unique(nm[duplicated(nm)]), collapse = ", "))
  }
  if (numeric) {
    num <- suppressWarnings(as.numeric(val))
    if (anyNA(num)) {
      stop("values must be numbers: ", paste(x[is.na(num)], collapse = "; "))
    }
    return(setNames(as.list(num), nm))
  }
  setNames(as.list(val), nm)
}

#' Format names with a value to show them in a text input
#'
#' The inverse of `appPairsParse()`
#'
#' @param x named list or vector
#' @param sep separator of the items
#'
appPairsFormat <- function(x, sep = "\n") {
  if (length(x) == 0) {
    return("")
  }
  x <- unlist(x)
  val <- if (is.numeric(x)) {
    vapply(x, format, character(1), digits = 15, trim = TRUE)
  } else {
    x
  }
  paste(names(x), "=", val, collapse = sep)
}

#' Variables each custom model can use in its formula, with what they are
#'
app_eq_vars <- list(
  height_custom = c(D = "diameter (cm)"),
  taper_custom = c(D = "measured diameter (cm)", HOM = "height of measurement (m)", 
    WD = "wood density (g cm-3)", SP = "species term"),
  agb_custom = c(D = "diameter (cm)", H = "height (m)", WD = "wood density (g cm-3)"),
  crown_custom = c(D = "diameter (cm)"))

#' Names of the processing steps for the user, by the name of their script
app_step_labels <- c("fmt" = "Check the data", "05_record_fil" = "Stem selection",
  "01_taxa" = "Taxonomy", "02_wd" = "Wood density", "03_height" = "Height",
  "04_agb_stem" = "Stem biomass", "06_quad" = "Plots and quadrats",
  "07_agb_mc" = "Uncertainty", "08_stem_summ" = "Stem summaries",
  "09_quad_summ" = "Quadrat summaries", "10_brm" = "Data products",
  "11_report" = "Report")

#' Names for the user of the steps from one step to another, in the order run
appStepNames <- function(from, to, order = app_step_order, labels = app_step_labels) {
  steps <- order[match(from, order):match(to, order)]
  unname(ifelse(steps %in% names(labels), labels[steps], steps))
}

#' Is a value an email address?
appEmailOk <- function(x) {
  length(x) == 1 && !is.na(x) && grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:].]+$", trimws(x))
}

#' Names of the inputs as the user sees them, by the name of their parameter.
#' Used to word messages for the user, see `appUserMsg()`
app_labels <- c(
  site_id = "Site ID", acquisition_id = "Acquisition ID",
  product_version = "Output version",
  author_name = "Author name", author_email = "Author email",
  affiliation = "Author affiliation",
  agbd_diam_min_cm = "Minimum diameter for AGB density",
  height_custom = "Published height-diameter model",
  taper_custom = "Taper model", agb_custom = "Allometry of the site",
  stem_allometry_custom = "Allometry of stems",
  stem_allometry = "Stems use the allometry named in the stem table",
  crown_custom = "Crown area model",
  taper_species = "Species terms of the taper model",
  quad_dim = "Quadrat width and length", quad_origin = "Offset of the quadrat grid",
  quad_grid_tol = "Largest share of a plot left outside the quadrat grid",
  corner_outlier_dist_m = "Distance at which a GNSS point is an outlier",
  outside_max_dist_m = "Distance within which stems outside the grid are kept",
  corner_error = "Error of GNSS coordinates",
  diam_error = "Diameter measurement error")

#' Word a message about parameters for the user
#'
#' @param msg message which names parameters between backticks, e.g. from
#'     `appParamBuild()`
#' @param labels named character vector, names of the inputs by parameter
#'
#' @return the message, with the names of inputs in place of the parameters
#'     which have one
#'
appUserMsg <- function(msg, labels = app_labels) {
  for (i in names(labels)) {
    msg <- gsub(paste0("`", i, "`"), labels[[i]], msg, fixed = TRUE)
  }
  msg
}

#' Functions and operators a formula can use
#'
app_eq_funs <- c("+", "-", "*", "/", "^", "(", "exp", "log", "log10", "log2", 
  "sqrt", "abs", "pmin", "pmax")

#' Check the formula of a custom model against its parameters
#'
#' @param formula string, e.g. "a * D^b / (k + D^b)"
#' @param parameters named list of numbers, from `appParseNamed()`
#' @param vars names of the variables the formula can use, e.g. "D"
#'
#' @return character vector of problems, in the order they should be fixed.
#'     Empty if the formula is valid
#'
appEqCheck <- function(formula, parameters, vars = "D") {
  formula <- trimws(formula %||% "")
  if (!nzchar(formula)) {
    return("Give a formula")
  }
  if (grepl("[=~]", formula)) {
    return(paste0("Give only the right-hand side of the equation, without ", 
      "\"=\" or \"~\", e.g. \"a * D^b\""))
  }
  # Characters which are never part of a formula, e.g. "&", or "#", which 
  # would hide the rest of the formula as a comment
  bad <- unique(regmatches(formula, gregexpr("[^A-Za-z0-9_. ,+*/^()-]", formula))[[1]])
  if (length(bad) > 0) {
    return(paste0("The formula has characters which are not allowed: ", 
      paste(bad, collapse = " "), 
      ". Use numbers, names, + - * / ^, brackets, and exp(), log() or sqrt()"))
  }
  expr <- tryCatch(parse(text = formula, keep.source = FALSE), error = function(e) NULL)
  if (is.null(expr) || length(expr) != 1) {
    return(paste0("The formula can't be read: check its brackets and operators. ",
      "Use numbers, names, + - * / ^, brackets, and exp(), log() or sqrt()"))
  }
  expr <- expr[[1]]
  out <- character(0)
  funs <- setdiff(all.names(expr, unique = TRUE), all.vars(expr))
  bad_fun <- setdiff(funs, app_eq_funs)
  if (length(bad_fun) > 0) {
    out <- c(out, paste0("The formula uses ", paste(bad_fun, collapse = ", "), 
      ", which can't be used. Use + - * / ^, brackets, and exp(), log(), ",
      "log10(), sqrt(), abs(), pmin() or pmax()"))
  }
  used <- all.vars(expr)
  par_name <- names(parameters)
  clash <- intersect(par_name, vars)
  if (length(clash) > 0) {
    out <- c(out, paste0("Parameters can't be called ", paste(clash, collapse = ", "), 
      ", which ", if (length(clash) > 1) "are variables" else "is a variable", 
      " of the formula"))
  }
  unknown <- setdiff(used, c(vars, par_name))
  if (length(unknown) > 0) {
    # Names differ in case from a variable or a parameter?
    hint <- vapply(unknown, function(i) {
      m <- c(vars, par_name)[tolower(c(vars, par_name)) == tolower(i)]
      if (length(m) > 0) paste0(i, " (did you mean ", m[1], "?)") else i
    }, character(1))
    out <- c(out, paste0("The formula uses ", paste(hint, collapse = ", "), 
      ", which ", if (length(unknown) > 1) "are" else "is", " not in the parameters, and ",
      "not a variable (", paste(vars, collapse = ", "), "). Names are case-sensitive"))
  }
  unused <- setdiff(par_name, used)
  if (length(unused) > 0) {
    out <- c(out, paste0("The parameters give ", paste(unused, collapse = ", "), 
      ", which the formula does not use"))
  }
  if (!any(vars %in% used)) {
    out <- c(out, paste0("The formula does not use ", 
      if (length(vars) > 1) "any of " else "", paste(vars, collapse = ", "), 
      ", so it gives the same value for every stem"))
  }
  out
}

#' Build a custom model from the values of its inputs
#'
#' @param v list of input values: `formula`, `parameters` (text), `sigma`,
#'     `link`, `units`, `reference`
#' @param name name of the parameter, for messages
#' @param fields items of the model, e.g. taper models have no `sigma`
#' @param vars names of the variables the formula can use
#'
#' @return list in the format of param.yaml. Stops with the first problem 
#'     of the formula or the parameters, see `appEqCheck()`
#'
appEqBuild <- function(v, name, 
  fields = c("formula", "parameters", "sigma", "link", "reference"),
  vars = names(app_eq_vars[[name]]), adv = character(0)) {
  out <- list()
  txt <- function(i) trimws(v[[i]] %||% "")
  ref <- function(out) {
    if (nzchar(txt("reference"))) {
      out$reference <- txt("reference")
    }
    out
  }
  # A model fitted with brms takes the place of the equation
  if ("model" %in% adv && identical(v$how, "model") && !nzchar(txt("model"))) {
    stop("`", name, "` needs the file of a model fitted with brms", call. = FALSE)
  }
  if ("model" %in% adv && nzchar(txt("model"))) {
    out$model <- txt("model")
    out$variables <- tryCatch(appPairsParse(v$variables), error = function(e) {
      stop("`", name, "`: the variables of the model ", conditionMessage(e), call. = FALSE)
    })
    if ("units" %in% fields) {
      out$units <- v$units
    }
    return(ref(out))
  }
  if (!nzchar(txt("formula"))) {
    stop("`", name, "` needs a formula", call. = FALSE)
  }
  out$formula <- txt("formula")
  draws <- "draws" %in% adv && nzchar(txt("draws"))
  if (draws) {
    # A file of draws takes the place of the parameters, which are its columns
    if (inherits(try(str2lang(out$formula), silent = TRUE), "try-error")) {
      stop("`", name, "`: the formula can't be read", call. = FALSE)
    }
    out$draws <- txt("draws")
  } else {
    out$parameters <- tryCatch(appParseNamed(v$parameters), error = function(e) {
      stop("`", name, "`: ", conditionMessage(e), call. = FALSE)
    })
    problems <- appEqCheck(out$formula, out$parameters, vars)
    if (length(problems) > 0) {
      stop("`", name, "`: ", problems[1], call. = FALSE)
    }
    if ("vcov" %in% adv && nzchar(txt("vcov"))) {
      out$vcov <- tryCatch(appVcovParse(v$vcov, names(out$parameters)), error = function(e) {
        stop("`", name, "`: ", conditionMessage(e), call. = FALSE)
      })
    }
  }
  if ("sigma" %in% fields) {
    no_sigma <- is.null(v$sigma) || is.na(v$sigma)
    if ((no_sigma && !draws) || (!no_sigma && v$sigma < 0)) {
      stop("`", name, "` needs sigma, the residual standard deviation, >= 0", 
        call. = FALSE)
    }
    if (!no_sigma) {
      out$sigma <- v$sigma
    }
  }
  if ("link" %in% fields) {
    out$link <- v$link
  }
  if ("units" %in% fields) {
    out$units <- v$units
  }
  ref(out)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

#' Build the parameters from the choices made in the app
#'
#' @param v named list of the values of the inputs of the app
#' @param base parameters from a parameters file which was loaded, or NULL.
#'     Parameters which are not inputs of the app are kept from `base`,
#'     e.g. `s3_dir`
#'
#' @return named list of parameters. Stops with a message if a choice is 
#'     not valid
#'
appParamBuild <- function(v, base = NULL) {
  p <- appParamDefault()
  for (i in names(base)) {
    p[[i]] <- base[[i]]
  }

  num <- function(x, name, min = -Inf, min_open = FALSE, max = Inf, max_open = FALSE) {
    ok <- length(x) == 1 && is.numeric(x) && !is.na(x) && 
      (if (min_open) x > min else x >= min) && (if (max_open) x < max else x <= max)
    if (!ok) {
      stop("`", name, "` must be a number", 
        if (is.finite(min)) paste0(if (min_open) " > " else " >= ", min),
        if (is.finite(max)) paste0(" and", if (max_open) " < " else " <= ", max))
    }
    x
  }

  # Site
  for (i in c("site_id", "acquisition_id")) {
    if (!appIdOk(v[[i]])) {
      stop("`", i, "` must only contain letters, numbers and hyphens, e.g. ",
        switch(i, site_id = "\"PanamaCanal\"", "\"2023\""))
    }
    p[[i]] <- v[[i]]
  }
  p$product_version <- trimws(v$product_version %||% "")
  if (!appVersionOk(p$product_version)) {
    stop("`product_version` must only contain letters, numbers, hyphens and underscores, e.g. \"v1\"")
  }
  d <- appDirs(p$site_id, p$acquisition_id, p$product_version)
  p$raw_dir <- if (nzchar(trimws(v$raw_dir %||% ""))) trimws(v$raw_dir) else d$raw_dir
  p$out_dir <- if (nzchar(trimws(v$out_dir %||% ""))) trimws(v$out_dir) else d$out_dir

  ro <- as.list(p$rocrate)
  # `license` is not an input of the app: it is kept from a parameters file,
  # or the default
  if (nzchar(trimws(v$author_email %||% "")) && !appEmailOk(v$author_email)) {
    stop("`author_email` must be an email address, e.g. name@institute.org")
  }
  for (i in c("author_name", "author_email", "affiliation", "license")) {
    val <- trimws(v[[i]] %||% if (i == "license") ro$license %||% "TERMS.md" else "")
    if (!nzchar(val)) {
      stop("`", i, "` is needed for the meta-data of the outputs")
    }
    ro[[i]] <- val
  }
  # The ORCiD of the author is not collected
  ro$author_orcid <- NULL
  p$rocrate <- ro

  # Stem selection
  p$agbd_diam_min_cm <- num(v$agbd_diam_min_cm, "agbd_diam_min_cm", 0)
  p$include_broken <- isTRUE(v$include_broken)
  p$growth_form_exclude <- as.character(unlist(v$growth_form_exclude))
  p$missing_diam_method <- v$missing_diam_method

  # Taxonomy and wood density
  p$taxon_method <- v$taxon_method %||% p$taxon_method %||% "wfo"
  p$wd_method <- v$wd_method

  # Height and taper
  p$height_method <- v$height_method
  p$height_field <- v$height_field
  if (p$height_method == "custom") {
    p$height_custom <- appEqBuild(v$height_custom, "height_custom", 
      adv = c("vcov", "draws", "model"))
  } else {
    p$height_custom <- NULL
  }
  p$taper_method <- v$taper_method
  if (p$taper_method == "custom") {
    p$taper_custom <- appEqBuild(v$taper_custom, "taper_custom", 
      fields = c("formula", "parameters", "reference"), adv = "model")
  } else {
    p$taper_custom <- NULL
  }
  # Species terms of the taper model
  p$taper_species <- if (p$taper_method %in% c("cushman2014", "custom")) {
    tryCatch(appPairsParse(v$taper_species, numeric = TRUE), error = function(e) {
      stop("`taper_species` ", conditionMessage(e), call. = FALSE)
    })
  }

  # AGB allometry
  p$agb_method <- v$agb_method
  if (p$agb_method == "custom") {
    p$agb_custom <- appEqBuild(v$agb_custom, "agb_custom", 
      fields = c("formula", "parameters", "sigma", "link", "units", "reference"),
      adv = c("vcov", "draws", "model"))
  } else {
    p$agb_custom <- NULL
  }
  p$stem_allometry <- isTRUE(v$stem_allometry)
  if (p$stem_allometry) {
    # Allometries of stems: those defined in the app, with those of the 
    # parameters file which the app doesn't edit
    sac <- as.list(base$stem_allometry_custom)
    for (i in names(v$stem_allometry_custom)) {
      sac[[i]] <- appEqBuild(v$stem_allometry_custom[[i]], 
        paste0("stem_allometry_custom: ", i), 
        fields = c("formula", "parameters", "sigma", "link", "units", "reference"),
        vars = names(app_eq_vars$agb_custom), adv = c("vcov", "draws", "model"))
    }
    # Every allometry named in the stem table must exist
    need <- appAllomMissing(v$stem_allometry_names, v$stem_allometry_builtin, names(sac))
    if (length(need) > 0) {
      stop("`stem_allometry` is on, but the stem table names allometries ",
        "which are not defined: ", paste(need, collapse = ", "), 
        ". Define them on the Biomass allometry page", call. = FALSE)
    }
    p$stem_allometry_custom <- if (length(sac) > 0) sac else NULL
  }
  # Allometries which use height need a height-diameter model, as in
  # `agbAllometryParam()` in ./func.R
  uses_h <- function(x) {
    (!is.null(x$formula) && "H" %in% all.vars(str2lang(x$formula))) ||
      "H" %in% unlist(lapply(x$variables, function(i) {
        tryCatch(all.vars(str2lang(i)), error = function(e) character(0))
      }))
  }
  use_h <- c(
    if (p$agb_method == "custom" && uses_h(p$agb_custom)) "the allometry of the site",
    if (p$stem_allometry) names(p$stem_allometry_custom)[
      vapply(p$stem_allometry_custom, uses_h, logical(1))])
  if (length(use_h) > 0 && p$height_method == "regional") {
    stop("Allometries which use height (H) need a height-diameter model: ", 
      paste(use_h, collapse = ", "), ". Choose a model on the Height page, ",
      "or give allometries without H", call. = FALSE)
  }
  p$multi_stem_method <- v$multi_stem_method

  # Plots and quadrats
  p$quad_dim <- c(
    num(v$quad_dim_x, "quad_dim", 0, min_open = TRUE), 
    num(v$quad_dim_y, "quad_dim", 0, min_open = TRUE))
  p$quad_origin <- if (identical(v$quad_origin, "offset")) {
    c(num(v$quad_origin_x, "quad_origin", 0), num(v$quad_origin_y, "quad_origin", 0))
  } else {
    v$quad_origin
  }
  # Given as a percentage in the app, see `inputValues()` in ./app.R
  if (is.numeric(v$quad_grid_tol) && length(v$quad_grid_tol) == 1 && 
    !is.na(v$quad_grid_tol) && (v$quad_grid_tol < 0 || v$quad_grid_tol > 1)) {
    stop("`quad_grid_tol` must be between 0 and 100%")
  }
  p$quad_grid_tol <- num(v$quad_grid_tol, "quad_grid_tol", 0, max = 1)
  p$polygon_method <- v$polygon_method
  p$corner_outlier_dist_m <- num(v$corner_outlier_dist_m, "corner_outlier_dist_m", 
    0, min_open = TRUE)
  p$outside_max_dist_m <- num(v$outside_max_dist_m, "outside_max_dist_m", 0)
  p$corner_error <- if (identical(v$corner_error, "sd")) {
    num(v$corner_error_sd, "corner_error", 0)
  } else {
    v$corner_error
  }

  # Uncertainty
  p$diam_error <- if (identical(v$diam_error, "sd")) {
    num(v$diam_error_sd, "diam_error", 0, min_open = TRUE)
  } else {
    v$diam_error
  }
  p$unmapped_method <- v$unmapped_method
  p$crown_method <- v$crown_method
  if (p$crown_method == "custom") {
    p$crown_custom <- appEqBuild(v$crown_custom, "crown_custom", adv = "model")
  } else {
    p$crown_custom <- NULL
  }

  p
}

#' Values of the inputs of the app, from parameters
#'
#' The inverse of `appParamBuild()`, used to fill the app from a parameters
#' file which was loaded
#'
#' @param p named list of parameters, from param.yaml
#'
#' @return named list of input values, as `v` in `appParamBuild()`
#'
appParamValues <- function(p) {
  p$product_version <- appOutLabel(p)
  d <- appParamDefault()
  for (i in names(p)) {
    d[[i]] <- p[[i]]
  }
  p <- d
  dirs <- appDirs(p$site_id, p$acquisition_id, p$product_version)
  eq <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }
    list(formula = x$formula %||% "", parameters = appFormatNamed(x$parameters),
      sigma = x$sigma %||% NA, link = x$link %||% "log", units = x$units %||% "kg", 
      reference = x$reference %||% "", 
      vcov = appVcovFormat(x$vcov, names(x$parameters)), draws = x$draws %||% "", 
      model = x$model %||% "", variables = appPairsFormat(x$variables, "; "),
      how = if (nzchar(x$model %||% "")) "model" else "text")
  }
  sd_choice <- function(x) if (is.numeric(x)) "sd" else x
  list(
    site_id = p$site_id, 
    acquisition_id = as.character(p$acquisition_id),
    product_version = p$product_version,
    # Directories are left empty if they are the defaults
    raw_dir = if (identical(p$raw_dir, dirs$raw_dir)) "" else p$raw_dir,
    out_dir = if (identical(p$out_dir, dirs$out_dir)) "" else p$out_dir,
    author_name = p$rocrate$author_name %||% "",
    author_email = p$rocrate$author_email %||% "",
    affiliation = p$rocrate$affiliation %||% "",
    license = p$rocrate$license %||% "TERMS.md",
    agbd_diam_min_cm = p$agbd_diam_min_cm,
    include_broken = isTRUE(p$include_broken),
    growth_form_exclude = as.character(unlist(p$growth_form_exclude)),
    missing_diam_method = p$missing_diam_method,
    wd_method = p$wd_method,
    taxon_method = p$taxon_method %||% "wfo",
    height_method = p$height_method,
    height_field = p$height_field,
    height_custom = eq(p$height_custom),
    taper_method = p$taper_method,
    taper_custom = eq(p$taper_custom),
    taper_species = appPairsFormat(p$taper_species),
    agb_method = p$agb_method,
    agb_custom = eq(p$agb_custom),
    stem_allometry = isTRUE(p$stem_allometry),
    multi_stem_method = p$multi_stem_method,
    quad_dim_x = p$quad_dim[[1]], 
    quad_dim_y = p$quad_dim[[2]],
    quad_origin = if (is.numeric(unlist(p$quad_origin))) "offset" else p$quad_origin,
    quad_origin_x = if (is.numeric(unlist(p$quad_origin))) p$quad_origin[[1]] else 0,
    quad_origin_y = if (is.numeric(unlist(p$quad_origin))) p$quad_origin[[2]] else 0,
    quad_grid_tol = p$quad_grid_tol,
    polygon_method = p$polygon_method,
    corner_outlier_dist_m = p$corner_outlier_dist_m,
    outside_max_dist_m = p$outside_max_dist_m,
    corner_error = sd_choice(p$corner_error),
    corner_error_sd = if (is.numeric(p$corner_error)) p$corner_error else 1,
    diam_error = sd_choice(p$diam_error),
    diam_error_sd = if (is.numeric(p$diam_error)) p$diam_error else 0.5,
    unmapped_method = p$unmapped_method,
    crown_method = p$crown_method,
    crown_custom = eq(p$crown_custom))
}

#' Inputs of the app which a parameters file fills
#'
#' Used to mark the inputs filled from a parameters file which was loaded, see
#' `loadParam()` in ./app.R. Only parameters which the file gives are marked,
#' also where the file gives the default. The allometries of individual
#' stems, `stem_allometry_custom`, are not marked
#'
#' @param p named list of parameters, the valid entries of the file
#' @param v values of the inputs, from `appParamValues(p)`
#'
#' @return named list, one item per input which the file fills, named by the
#'     ID of the input, with the value the input is given
#'
appFromFile <- function(p, v = appParamValues(p)) {
  id <- character(0)
  for (i in names(p)) {
    id <- c(id, if (i == "rocrate") {
      intersect(names(p$rocrate), c("author_name", "author_email", "affiliation"))
    } else if (i == "quad_dim") {
      c("quad_dim_x", "quad_dim_y")
    } else if (i == "quad_origin") {
      c("quad_origin", if (is.numeric(unlist(p[[i]]))) c("quad_origin_x", "quad_origin_y"))
    } else if (i %in% c("corner_error", "diam_error")) {
      c(i, if (is.numeric(p[[i]])) paste0(i, "_sd"))
    } else if (i %in% c("height_custom", "taper_custom", "agb_custom", "crown_custom")) {
      # An equation which is typed. The files of a fitted model are uploads
      if (nzchar(p[[i]]$model %||% "")) character(0) else paste0(i, "_", 
        intersect(names(p[[i]]), c("formula", "parameters", "sigma", "link", "units", 
          "reference", "vcov")))
    } else {
      i
    })
  }
  out <- list()
  for (i in id) {
    eq <- regmatches(i, regexec("^(height|taper|agb|crown)_custom_(.+)$", i))[[1]]
    val <- if (length(eq) == 3) {
      v[[paste0(eq[2], "_custom")]][[eq[3]]]
    } else if (i %in% c("raw_dir", "out_dir")) {
      # A default directory is left empty by `appParamValues()`, and the app
      # then fills in the default, which is the path of the file
      p[[i]]
    } else if (i %in% names(v)) {
      v[[i]]
    } else {
      next
    }
    # A percentage on the page, a proportion in param.yaml
    if (i == "quad_grid_tol" && is.numeric(val)) {
      val <- val * 100
    }
    out[i] <- list(val)
  }
  out
}

#' Page of the app on which an input is
#'
#' @param id IDs of inputs, see `appFromFile()`
#'
#' @return names of pages, see `app_page_params`, or "data"
#'
appInputPage <- function(id) {
  par <- sub("^((height|taper|agb|crown)_custom)_.+$", "\\1", id)
  par[par %in% c("author_name", "author_email", "affiliation")] <- "rocrate"
  par <- sub("^(quad_dim|quad_origin)_[xy]$", "\\1", par)
  par <- sub("^(corner_error|diam_error)_sd$", "\\1", par)
  page <- rep(NA_character_, length(id))
  for (i in names(app_page_params)) {
    page[par %in% app_page_params[[i]]] <- i
  }
  # The directories are on the Data page
  page[id %in% c("raw_dir", "out_dir")] <- "data"
  page
}

#' Is a directory the raw data directory named in a parameters file?
#'
#' Used to mark the tables found through a parameters file which was loaded,
#' see `fileTables()` in ./app.R
#'
#' @param dir directory of raw data tables, as given in the app
#' @param p named list of parameters, the valid entries of the file. Where
#'     the file gives no raw data directory, the default directory is used
#'
#' @return TRUE or FALSE
#'
appIsBaseRawDir <- function(dir, p) {
  if (is.null(p) || length(dir) != 1) {
    return(FALSE)
  }
  named <- p$raw_dir %||% ""
  if (!nzchar(trimws(named))) {
    named <- tryCatch(appDirs(p$site_id, p$acquisition_id, p$product_version)$raw_dir,
      error = function(e) "")
  }
  norm <- function(x) sub("/+$", "", sub("^\\./", "", trimws(x)))
  nzchar(norm(named)) && identical(norm(dir), norm(named))
}

#' Is the value of an input the value it was given?
#'
#' @param a,b values of an input. An empty value is NULL, NA or ""
#'
#' @return TRUE or FALSE
#'
appSameValue <- function(a, b) {
  empty <- function(x) length(x) == 0 || all(is.na(x)) || all(!nzchar(as.character(x)))
  if (empty(a) || empty(b)) {
    return(empty(a) && empty(b))
  }
  if (length(a) != length(b)) {
    return(FALSE)
  }
  if (is.numeric(a) && is.numeric(b)) {
    return(isTRUE(all.equal(as.numeric(a), as.numeric(b))))
  }
  if (is.logical(a) && is.logical(b)) {
    return(identical(as.logical(a), as.logical(b)))
  }
  setequal(trimws(as.character(a)), trimws(as.character(b))) 
}

#' Format parameters as YAML
#'
#' In the style of ./templates/param.yaml: strings in quotes, true and false,
#' and short vectors on one line, e.g. [50, 50]. 
#'
#' @param p named list of parameters
#' @param header optional comment lines at the top of the file, without "#"
#'
#' @return character vector of lines. `yaml::read_yaml()` of these lines 
#'     gives `p`, see `appParamSame()`
#'
appParamYaml <- function(p, header = NULL) {
  scalar <- function(x) {
    if (is.logical(x)) {
      if (isTRUE(x)) "true" else "false"
    } else if (is.numeric(x)) {
      format(x, digits = 15, trim = TRUE, scientific = FALSE)
    } else {
      encodeString(enc2utf8(as.character(x)), quote = "\"")
    }
  }
  key <- function(x) {
    if (grepl("^[A-Za-z_][A-Za-z0-9_]*$", x)) x else encodeString(x, quote = "\"")
  }
  emit <- function(x, indent = 0) {
    pad <- strrep(" ", indent)
    unlist(lapply(names(x), function(i) {
      val <- x[[i]]
      if (is.null(val)) {
        return(NULL)
      }
      if (is.list(val) && !is.null(names(val)) && length(val) > 0) {
        c(paste0(pad, key(i), ":"), emit(val, indent + 2))
      } else if (length(val) != 1 || i %in% c("quad_dim", "growth_form_exclude")) {
        paste0(pad, key(i), ": [", 
          paste(vapply(unlist(val), scalar, character(1)), collapse = ", "), "]")
      } else {
        paste0(pad, key(i), ": ", scalar(val[[1]]))
      }
    }))
  }
  c(if (length(header) > 0) paste("#", header), emit(p))
}

#' Are two sets of parameters the same?
#'
#' Compares values, not types, e.g. 50 and 50L, or a vector and a list of 
#' the same values, are the same, as they are the same in a parameters file
#'
#' @param a,b named lists of parameters
#'
#' @return logical
#'
appParamSame <- function(a, b) {
  norm <- function(x) {
    if (is.list(x) && !is.null(names(x))) {
      x <- x[!vapply(x, is.null, logical(1))]
      lapply(x[order(names(x))], norm)
    } else if (length(x) == 0) {
      NULL
    } else {
      x <- unlist(x, use.names = FALSE)
      if (is.numeric(x)) as.numeric(x) else x
    }
  }
  isTRUE(all.equal(norm(a), norm(b)))
}

#' Write parameters to a parameters file
#'
#' @param p named list of parameters
#' @param file path of the parameters file, 
#'     ./site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml
#' @param header optional comment lines at the top of the file
#'
#' @return `file`, invisibly. Stops if the file which was written does not
#'     give the same parameters when it is read
#'
appParamWrite <- function(p, file, header = NULL) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  lines <- appParamYaml(p, header)
  back <- yaml::yaml.load(paste(lines, collapse = "\n"))
  if (!appParamSame(p, back)) {
    stop("Parameters could not be written to ", file, 
      " without changing their values")
  }
  writeLines(lines, file, useBytes = TRUE)
  invisible(file)
}

#' First step to run again after the parameters change
#'
#' @param p parameters of this run
#' @param p_done parameters of the last run, or NULL
#' @param step_done name of the last step which finished in the last run, or 
#'     NULL
#' @param step_order names of the steps, in the order they are run
#'
#' @return name of the first step to run: the step after `step_done`, or an
#'     earlier step if a parameter it uses has changed
#'
appStepFrom <- function(p, p_done, step_done, step_order) {
  if (is.null(p_done) || is.null(step_done)) {
    return(step_order[1])
  }
  from <- min(match(step_done, step_order) + 1, length(step_order))
  for (i in union(names(p), names(p_done))) {
    if (!appParamSame(list(x = p[[i]]), list(x = p_done[[i]]))) {
      s <- if (i %in% names(app_param_step)) app_param_step[[i]] else step_order[1]
      from <- min(from, match(s, step_order))
    }
  }
  step_order[from]
}

#' Compare the columns of an uploaded table with its template
#'
#' @param x data frame, read from an uploaded file
#' @param cols column spec table, e.g. ./templates/stem_cols.csv
#' @param optional columns which the format script can fill in, see 
#'     ./app/fmt.R
#'
#' @return list with the columns which are `missing`, `extra`, and columns
#'     which are missing but can be filled in, `filled`
#'
appColReport <- function(x, cols, optional = character(0)) {
  missing <- setdiff(cols$column_name, names(x))
  list(
    missing = setdiff(missing, optional),
    filled = intersect(missing, optional),
    extra = setdiff(names(x), cols$column_name))
}

#' Processing steps, in the order they are run, as `step_order` in ./run.R
#'
app_step_order <- c("fmt", "05_record_fil", "01_taxa", "02_wd", "03_height",
  "04_agb_stem", "06_quad", "07_agb_mc", "08_stem_summ", "09_quad_summ", 
  "10_brm", "11_report")

#' Last step which finished in a run, from its log
#'
#' `runSite()` gives the name of the script of each step as it starts
#'
#' @param log lines of the log of a run
#' @param ok logical, did the run finish without an error?
#' @param step_order names of the steps
#'
#' @return name of the last step which finished, or NULL if none did
#'
appStepDone <- function(log, ok, step_order = app_step_order) {
  started <- sub("\\.R$", "", log[grepl("^([0-9]{2}_)?[a-z_]+\\.R$", log)])
  started <- started[started %in% step_order]
  if (length(started) == 0) {
    return(NULL)
  }
  last <- match(started[length(started)], step_order)
  if (!ok) {
    last <- last - 1
  }
  if (last < 1) NULL else step_order[last]
}

#' Progress of a run, from its log
#'
#' `runSite()` gives the name of the script of each step as it starts. Within
#' a step, ../01_taxa.R gives the chunk of names it is matching, and
#' ../07_agb_mc.R the chunk of trees it is simulating.
#'
#' @param log lines of the log of a run
#' @param from,to first and last step of the run
#' @param step_order names of the steps
#'
#' @return list with `i`, the number of the step which is running, 0 before
#'     the first, `n`, the number of steps, `label`, the name of the step for
#'     the user, `detail`, where the step has got to, or NULL, and `frac`,
#'     the share of the run which is done, counting each step the same
#'
appRunProgress <- function(log, from, to, step_order = app_step_order) {
  steps <- step_order[seq(match(from, step_order), match(to, step_order))]
  i_start <- grep("^([0-9]{2}_)?[a-z_]+\\.R$", log)
  i_start <- i_start[sub("\\.R$", "", log[i_start]) %in% steps]
  out <- list(i = 0L, n = length(steps), label = NULL, detail = NULL, frac = 0)
  if (length(i_start) == 0) {
    return(out)
  }
  last <- i_start[length(i_start)]
  cur <- sub("\\.R$", "", log[last])
  out$i <- match(cur, steps)
  out$label <- appStepNames(cur, cur, step_order)
  part <- 0
  after <- log[seq(last, length(log))]
  m <- regmatches(after, regexec("^(Matching taxonomic names: )?([0-9]+) / ([0-9]+)( - |$)", after))
  m <- m[lengths(m) > 0]
  if (length(m) > 0) {
    m <- m[[length(m)]]
    a <- as.numeric(m[3])
    b <- as.numeric(m[4])
    if (b > 0 && a <= b) {
      # The line is given as the chunk starts
      part <- (a - 0.5) / b
      out$detail <- paste0("part ", a, " of ", b)
    }
  }
  out$frac <- (out$i - 1 + part) / out$n
  out
}

#' Messages worth reading in the log of a run
#'
#' @param log lines of the log of a run
#'
#' @return list with `error`, the error message if the run failed, or NULL, 
#'     and `warnings`, a character vector
#'
appLogSummary <- function(log) {
  i_err <- grep("^Error", log)
  error <- NULL
  if (length(i_err) > 0) {
    # runFn() gives "Error while running '<script>': <message>"
    # The background R process writes the message a second time, as
    # "Error : <message>", which is not shown twice
    i <- i_err[1]
    j <- i
    while (j < length(log) && !grepl("^(Error in|Error :|Calls:|Execution halted|In addition:)", log[j + 1])) {
      j <- j + 1
    }
    error <- paste(sub("^Error while running '[^']*': ", "", log[i:j]), collapse = "\n")
  }
  i_warn <- grep("^Warning", log)
  warnings <- vapply(i_warn, function(i) {
    x <- log[i]
    # The message of a warning is often on the next line
    if (grepl(":\\s*$", x) && i < length(log)) {
      x <- paste(x, trimws(log[i + 1]))
    }
    x <- sub("^Warning( message)?(s)?:?\\s*", "", x)
    sub("^in [^:]*:\\s*", "", x, ignore.case = TRUE)
  }, character(1))
  warnings <- unique(warnings[nzchar(warnings) & !grepl("WFO API unreachable", warnings)])
  list(error = error, warnings = warnings)
}

#' Parameters set on each page of the app
#'
app_page_params <- list(
  site = c("site_id", "acquisition_id", "product_version", "raw_dir", "out_dir", 
    "rocrate"),
  stems = c("agbd_diam_min_cm", "include_broken", "growth_form_exclude", 
    "missing_diam_method"),
  taxa = c("taxon_method"),
  wd = c("wd_method"),
  height = c("height_method", "height_field", "height_custom", "taper_method", 
    "taper_species", "taper_custom"),
  agb = c("agb_method", "agb_custom", "stem_allometry", "stem_allometry_custom", 
    "multi_stem_method"),
  quad = c("quad_dim", "quad_origin", "quad_grid_tol", "polygon_method", 
    "corner_outlier_dist_m", "outside_max_dist_m", "corner_error"),
  mc = c("diam_error", "unmapped_method", "crown_method", "crown_custom"))

#' Values each choice parameter can take, as in ./00_param.R
#'
app_param_choices <- list(
  height_method = c("regional", "field", "custom"),
  wd_method = c("regional", "field", "local"),
  taxon_method = c("wfo", "table"),
  polygon_method = c("exact", "affine", "procrustes"),
  height_field = c("best", "log1", "log2", "weibull", "michaelis"),
  multi_stem_method = c("equivalent", "stem"),
  unmapped_method = c("random", "exclude"),
  missing_diam_method = c("impute", "exclude"),
  taper_method = c("none", "cushman2014", "cushman2021", "custom"),
  agb_method = c("regional", "custom"),
  crown_method = c("none", "custom"))

#' Check a parameters file before it fills the app
#'
#' Every entry of the file is checked. An entry which is not a parameter of
#' the pipeline, or whose value is not valid, is ignored: it is left out of
#' the parameters which fill the app, and takes its default. ./00_param.R
#' checks the parameters in full when they are run.
#'
#' @param p parameters, from `yaml::read_yaml()`
#'
#' @return list with `error`, a message if the file can't be loaded, or 
#'     NULL, `p`, the parameters without the entries which are ignored, 
#'     `ignored`, why each of these is ignored, named by the entry, and 
#'     `added`, names of optional parameters which are not in the file, and 
#'     take their default
#'
appParamFileCheck <- function(p) {
  out <- list(error = NULL, p = NULL, ignored = character(0), added = character(0))
  if (!is.list(p) || is.null(names(p)) || any(!nzchar(names(p)))) {
    out$error <- "The file is not a list of parameters, as ./templates/param.yaml"
    return(out)
  }
  if (!any(c("site_id", "acquisition_id") %in% names(p))) {
    out$error <- "The file has no `site_id` or `acquisition_id`, so it is not a parameters file"
    return(out)
  }
  # Each check returns NULL, or why the value is not valid
  str1 <- function(x) {
    if (!(length(x) == 1 && !is.list(x) && !is.na(x) && nzchar(trimws(as.character(x))))) {
      "must be one value"
    }
  }
  id1 <- function(x) {
    if (!(length(x) == 1 && !is.list(x) && appIdOk(as.character(x)))) {
      "must only contain letters, numbers and hyphens"
    }
  }
  ver1 <- function(x) {
    if (!(length(x) == 1 && !is.list(x) && appVersionOk(as.character(x)))) {
      "must only contain letters, numbers, hyphens and underscores"
    }
  }
  lgl1 <- function(x) {
    if (!(isTRUE(x) || isFALSE(x))) "must be true or false"
  }
  num1 <- function(min = -Inf, min_open = FALSE, max = Inf, also = character(0)) {
    function(x) {
      ok <- length(x) == 1 && !is.list(x) && !is.na(x) && (
        (is.character(x) && x %in% also) ||
        (is.numeric(x) && (if (min_open) x > min else x >= min) && x <= max))
      if (!ok) {
        paste0("must be ", if (length(also) > 0) paste0(paste0("\"", also, "\"", 
          collapse = ", "), ", or "), "a number ", if (min_open) "> " else ">= ", min,
          if (is.finite(max)) paste0(" and <= ", max))
      }
    }
  }
  num2 <- function(min_open = FALSE, also = character(0)) {
    function(x) {
      xu <- unlist(x)
      ok <- (length(xu) == 1 && is.character(xu) && xu %in% also) ||
        (length(xu) == 2 && is.numeric(xu) && !anyNA(xu) && 
          all(if (min_open) xu > 0 else xu >= 0))
      if (!ok) {
        paste0("must be ", if (length(also) > 0) paste0(paste0("\"", also, "\"", 
          collapse = ", "), ", or "), "two numbers ", if (min_open) "> 0" else ">= 0", 
          ", e.g. [50, 50]")
      }
    }
  }
  choice <- function(i) {
    function(x) {
      if (!(length(x) == 1 && !is.list(x) && x %in% app_param_choices[[i]])) {
        paste0("must be one of: ", paste(app_param_choices[[i]], collapse = ", "))
      }
    }
  }
  model <- function(x) {
    if (!is.list(x) || is.null(names(x))) {
      "must be a model, with `formula` and `parameters`, see ./templates/param.yaml"
    } else if (is.null(x$model) && !(is.character(x$formula) && length(x$formula) == 1)) {
      "needs a `formula`, or a `model` file"
    } else if (!is.null(x$formula) && inherits(try(str2lang(x$formula), silent = TRUE), "try-error")) {
      "has a `formula` which can't be read"
    }
  }
  check <- c(
    list(site_id = id1, acquisition_id = id1, product_version = ver1,
      raw_dir = str1, out_dir = str1, s3_dir = str1, 
      opt_s3 = lgl1, include_broken = lgl1, stem_allometry = lgl1,
      quad_dim = num2(min_open = TRUE), 
      quad_origin = num2(also = c("centre", "corner")),
      quad_grid_tol = num1(0, max = 1), 
      outside_max_dist_m = num1(0),
      corner_outlier_dist_m = num1(0, min_open = TRUE), 
      agbd_diam_min_cm = num1(0),
      corner_error = num1(0, also = c("none", "residual", "rms")),
      diam_error = num1(0, min_open = TRUE, also = c("chave2004", "field", "none")),
      growth_form_exclude = function(x) {
        if (length(x) > 0 && !is.character(unlist(x))) {
          "must be values of `growth_form`, e.g. [\"strangler\"]"
        }
      },
      taper_species = function(x) {
        if (!is.list(x) || is.null(names(x)) || 
          !all(vapply(x, function(i) is.numeric(i) && length(i) == 1, logical(1)))) {
          "must be taxon names with numeric species terms"
        }
      },
      rocrate = function(x) {
        if (!is.list(x) || is.null(names(x))) "must be a list, see ./templates/param.yaml"
      },
      stem_allometry_custom = function(x) {
        if (!is.list(x) || is.null(names(x)) || any(!nzchar(names(x)))) {
          "must be allometries, each with a name"
        }
      },
      height_custom = model, taper_custom = model, agb_custom = model, 
      crown_custom = model),
    lapply(setNames(names(app_param_choices), names(app_param_choices)), choice))

  ignored <- character(0)
  for (i in names(p)) {
    why <- if (i == "software_version") {
      "is set by the software, see ./version.yaml"
    } else if (is.null(check[[i]])) {
      "is not a parameter of the pipeline"
    } else if (is.null(p[[i]])) {
      "has no value"
    } else {
      check[[i]](p[[i]])
    }
    if (!is.null(why)) {
      ignored[[i]] <- why
      p[[i]] <- NULL
    }
  }
  # Entries within entries
  ro_known <- c("author_name", "author_email", "affiliation", "license")
  for (i in names(p$rocrate)) {
    x <- p$rocrate[[i]]
    why <- if (!i %in% ro_known) {
      "is not a parameter of the pipeline"
    } else if (!is.null(str1(x))) {
      str1(x)
    } else if (i == "author_email" && !appEmailOk(x)) {
      "must be an email address"
    }
    if (!is.null(why)) {
      ignored[[paste0("rocrate: ", i)]] <- why
      p$rocrate[[i]] <- NULL
    }
  }
  for (i in names(p$stem_allometry_custom)) {
    why <- model(p$stem_allometry_custom[[i]])
    if (!is.null(why)) {
      ignored[[paste0("stem_allometry_custom: ", i)]] <- why
      p$stem_allometry_custom[[i]] <- NULL
    }
  }
  if (length(p$stem_allometry_custom) == 0) {
    p$stem_allometry_custom <- NULL
  }
  # A method which needs a model that is ignored, or not given, can't be used
  for (i in c("height", "taper", "agb", "crown")) {
    m <- paste0(i, "_method")
    if (identical(p[[m]], "custom") && is.null(p[[paste0(i, "_custom")]])) {
      ignored[[m]] <- paste0("is \"custom\", but `", i, "_custom` is not given or not valid")
      p[[m]] <- NULL
    }
  }
  out$p <- p
  out$ignored <- ignored
  out$added <- setdiff(names(appParamDefault()), c(names(p), names(ignored)))
  out
}

#' Pages of the app whose choices are those of the parameters file loaded
#'
#' @param p parameters from the choices in the app, or NULL if they are not
#'     valid
#' @param base parameters of the file which was loaded, or NULL
#'
#' @return named logical vector, one item per page in `app_page_params`. 
#'     TRUE if every parameter of the page has the value it has in the file,
#'     or its default if the file does not give it
#'
appPageFromFile <- function(p, base) {
  out <- setNames(rep(FALSE, length(app_page_params)), names(app_page_params))
  if (is.null(p) || is.null(base)) {
    return(out)
  }
  full <- appParamDefault()
  for (i in names(base)) {
    full[[i]] <- base[[i]]
  }
  # A file written before `product_version` was added is named by its 
  # output directory
  full$product_version <- appOutLabel(base)
  # Directories which are not in the file are those of its IDs
  d <- appDirs(full$site_id, as.character(full$acquisition_id), full$product_version)
  for (i in c("raw_dir", "out_dir")) {
    if (!nzchar(full[[i]] %||% "")) {
      full[[i]] <- d[[i]]
    }
  }
  for (i in names(app_page_params)) {
    out[[i]] <- all(vapply(app_page_params[[i]], function(j) {
      appParamSame(list(x = p[[j]]), list(x = full[[j]]))
    }, logical(1)))
  }
  out
}

#' Allometries named in the stem table which are not defined
#'
#' @param in_table values of `agb_allometry` in the stem table
#' @param builtin names of the allometries in `agb_allometries` in ./func.R
#' @param custom names of the allometries in `stem_allometry_custom`
#'
#' @return character vector of names. Stems without a value, and stems with 
#'     "chave2014", use Chave et al. (2014)
#'
appAllomMissing <- function(in_table, builtin = character(0), custom = character(0)) {
  in_table <- unique(as.character(unlist(in_table)))
  in_table <- in_table[!is.na(in_table) & nzchar(in_table)]
  setdiff(in_table, c("chave2014", builtin, custom))
}

#' Outputs of earlier runs in the output directory
#'
#' Only files in the directories written by the pipeline are counted, as in
#' `cleanOutputs()` in ./run.R, as the output directory can hold other files
#'
#' @param ver_dir directory of all outputs of a product version, `out_dir`
#'
#' @return number of files, without the WFO cache, which a run keeps
#'
appOutputsExisting <- function(ver_dir) {
  d <- file.path(ver_dir, c(app_step_order, "L1", "L2", "L3", "report"))
  f <- list.files(d[dir.exists(d)], recursive = TRUE, all.files = TRUE)
  sum(!basename(f) %in% c("wfo_cache.csv", "wfo_cache_previous.csv", "wfo_cache.rds"))
}

#' Does a parameters file on disk differ from the one which would be saved?
#'
#' Comments, e.g. the header with the date, and empty lines are not compared.
#'
#' @param p_file path of the parameters file on disk
#' @param new path of the file which would replace it
#'
#' @return TRUE if `p_file` exists with other content
#'
appParamDiffers <- function(p_file, new) {
  if (!file.exists(p_file)) {
    return(FALSE)
  }
  rd <- function(f) {
    x <- trimws(readLines(f, warn = FALSE), "right")
    x[nzchar(x) & !grepl("^\\s*#", x)]
  }
  !identical(rd(p_file), rd(new))
}

#' Codes of stems in the stem table, and how ../05_record_fil.R uses them
#'
#' A stem has one or more codes, written together, e.g. "AS" or "ASB", see
#' ../templates/stem_codes.csv
#'
app_stem_codes <- data.frame(
  code = c("A", "D", "S", "F", "M", "T", "B", "U", "I", "H"),
  meaning = c("Alive", "Dead", "Standing", "Fallen, or not supporting its own weight", 
    "Missing: not found in this census", "Broken below the point of measurement", 
    "Broken above the point of measurement", 
    "Large buttress, the point of measurement was moved up", 
    "Irregular where measured", "Hollow"),
  use = c("Required to include stem in AGB density", 
    "Excluded from AGB density", 
    "Required to include stem in AGB density", 
    "Excluded from AGB density", 
    "Excluded from stem AGB", 
    "Excluded from stem AGB", 
    "Included in AGB density by default",
    "Not implemented yet", 
    "Not implemented yet", 
    "Not implemented yet"),
  stringsAsFactors = FALSE)

#' What happens to the stems of each value of `code` in a stem table
#'
#' The rules of `recordFilter()` and `agbdFilter()` in ../func.R, from the
#' code alone: the diameter, minimum diameter and growth form of a stem also 
#' decide whether it is used. Codes are case sensitive.
#'
#' @param code the `code` column of the stem table
#' @param include_broken logical, `include_broken`
#'
#' @return data frame with a row for each value of `code`, most stems first:
#'     `code`, `n_stem`, `use`, what is done with these stems, `included`, 
#'     whether they can count in AGB density, and `unknown`, letters which 
#'     are not codes, separated by ", "
#'
appStemCodes <- function(code, include_broken = TRUE) {
  code <- trimws(as.character(code))
  code[is.na(code)] <- ""
  n <- table(code)
  val <- names(n)
  has <- function(i) grepl(i, val, fixed = TRUE)
  use <- ifelse(val == "", "Excluded: no code",
    ifelse(has("M"), "Excluded: missing",
    ifelse(has("T"), "Excluded: broken below the point of measurement",
    ifelse(!has("A"), "AGB estimated if it has a diameter, not in AGB density: not alive (no A)",
    ifelse(!has("S"), "AGB estimated if it has a diameter, not in AGB density: not standing (no S)",
    ifelse(has("B") & !include_broken, 
      "AGB estimated, not in AGB density: broken above the point of measurement",
      "In AGB density"))))))
  unknown <- vapply(strsplit(gsub("[^A-Za-z]", "", val), ""), function(i) {
    paste(setdiff(unique(i), app_stem_codes$code), collapse = ", ")
  }, character(1))
  out <- data.frame(code = val, n_stem = as.integer(n), use = use, 
    included = use == "In AGB density", unknown = unknown, stringsAsFactors = FALSE)
  out <- out[order(-out$n_stem, out$code), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Check a file uploaded for a custom model
#'
#' @param path path of the file
#' @param type "draws", a .csv file with a column for each parameter, or 
#'     "model", a model fitted with brms and saved with `saveRDS()`
#'
#' @return NULL if the file can be used, otherwise the problem
#'
appEqFileCheck <- function(path, type = c("draws", "model")) {
  type <- match.arg(type)
  if (type == "draws") {
    x <- tryCatch(utils::read.csv(path, check.names = FALSE), error = function(e) NULL)
    if (is.null(x) || nrow(x) == 0 || ncol(x) == 0) {
      return("can't be read as a .csv file with a column for each parameter")
    }
    bad <- names(x)[!vapply(x, is.numeric, logical(1))]
    if (length(bad) > 0) {
      return(paste("columns which are not numbers:", paste(bad, collapse = ", ")))
    }
  } else {
    x <- tryCatch(readRDS(path), error = function(e) NULL)
    if (is.null(x)) {
      return("can't be read with readRDS()")
    }
    if (!inherits(x, "brmsfit")) {
      return("is not a model fitted with brms")
    }
  }
  NULL
}
