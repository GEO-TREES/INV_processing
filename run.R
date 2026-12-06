# Functions to run the data processing for one or more sites
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-11-27

# In an R session, at the repository root. Sourcing this script only defines
# the functions:
#   source("./run.R")
#   runSite("./site_config/Paracou/2019/v1/param.yaml", clean = TRUE)
#   runSiteAll(sites = c("Bicuar", "Amacayacu"))
#
# From the command line, see the end of this script. `--clean` deletes the 
# outputs of previous runs first:
#   Rscript run.R ./site_config/Paracou/2019/v1/param.yaml --clean
#   Rscript run.R --sites=Bicuar,Amacayacu --clean
#   Rscript run.R --all --clean
#
# Site configurations (./site_config/) and data (./dat/) are in the 
# workspace, by default the working directory. A workspace can be any 
# folder, outside the repository, e.g. from any directory:
#   Rscript /path/to/INV_processing/run.R --workspace=~/geo-trees \
#     site_config/Paracou/2019/v1/param.yaml --clean
# Paths in param.yaml which start with ./ are relative to the workspace.

# Load packages
library(dplyr)
library(tidyr)
library(readxl)
library(sf)
library(terra)
library(BIOMASS)
library(yaml)
library(rocrateR)
library(ggplot2)

#' Directory of the pipeline code, the directory of this script
#'
#' Found when this script is sourced, or run with Rscript, from any working
#' directory. The code is read from here, and the workspace, with
#' ./site_config/ and ./dat/, can be elsewhere, see `runSite()`
#'
inv_code_dir <- local({
  f <- NULL
  # source() keeps the path of the file in its frame
  for (i in rev(sys.frames())) {
    if (!is.null(i$ofile)) {
      f <- i$ofile
      break
    }
  }
  # Rscript run.R
  if (is.null(f)) {
    arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    # Rscript writes spaces in the path as ~+~
    if (length(arg) > 0) f <- gsub("~+~", " ", sub("^--file=", "", arg[1]), fixed = TRUE)
  }
  normalizePath(if (is.null(f)) "." else dirname(f))
})

#' Processing steps, in the order they are run
#'
#' The name of each step is the name of its script, and of its directory of
#' outputs. The format step, fmt, is not numbered: its script, fmt.R, is in
#' the acquisition directory, ./site_config/<SITE>/<ACQUISITION>/.
#' ./05_record_fil.R is run straight after it, before ./01_taxa.R, because 
#' the steps which estimate wood density, height and AGB use its selection 
#' of stems.
#'
step_order <- c(
  "fmt",
  "05_record_fil",
  "01_taxa",
  "02_wd",
  "03_height",
  "04_agb_stem",
  "06_quad",
  "07_agb_mc",
  "08_stem_summ",
  "09_quad_summ",
  "10_brm",
  "11_report"
)

#' Files written by the processing steps which other steps read
#'
#' @param e environment of the run, created by `runSite()`, with the column
#'     classes of the data tables and the output directories
#'
#' @return named list, one item per object read by a step. Each is a list
#'     with the `file` and, for .csv files, the column classes `class`. Files
#'     with `optional` TRUE are NULL in the step if they do not exist, e.g.
#'     wood density measurements, which not all sites have
#'
stepFiles <- function(e) {
  f <- function(dir, file, class = NA, optional = FALSE) {
    list(file = file.path(e$ver_dir, dir, file), class = class, optional = optional)
  }
  plot_id_class <- c(plot_id = "character")
  quad_id_class <- c(plot_id = "character", quadrat_id = "character")

  list(
    # Formatted data
    stem = f("fmt", "stem.csv", e$stem_col_class),
    plot = f("fmt", "plot.csv", e$plot_col_class),
    plot_pt = f("fmt", "plot_pt.csv", e$pt_col_class),
    height = f("fmt", "height.csv", e$height_col_class, optional = TRUE),
    wd = f("fmt", "wd.csv", e$wd_col_class, optional = TRUE),
    taxon = f("fmt", "taxon.csv", e$taxon_col_class, optional = TRUE),
    subplot = f("fmt", "subplot.csv", e$subplot_col_class, optional = TRUE),
    stem_dup = f("fmt", "stem_dup.csv", e$stem_dup_col_class),

    # Stem selection
    record_fil = f("05_record_fil", "record_fil.txt"),
    record_agbd = f("05_record_fil", "record_agbd.txt"),
    record_status = f("05_record_fil", "record_status.csv"),

    # Taxonomy, wood density, height, AGB
    taxa = f("01_taxa", "stem_taxa.csv"),
    taxa_outcome = f("01_taxa", "taxa_outcome.csv"),
    stem_wd = f("02_wd", "stem_wd.csv"),
    stem_height = f("03_height", "stem_height.csv"),
    plot_cent = f("03_height", "plot_cent.csv", plot_id_class),
    height_mod = f("03_height", "height_mod.rds"),
    height_mod_comp = f("03_height", "height_mod_comp.csv", optional = TRUE),
    stem_agb = f("04_agb_stem", "stem_agb.csv"),

    # Plots and quadrats
    quad_pt = f("06_quad", "quad_pt.gpkg"),
    quad_poly = f("06_quad", "quad_poly.gpkg"),
    plot_poly = f("06_quad", "plot_poly.gpkg"),
    stem_pt = f("06_quad", "stem_pt.gpkg"),
    poly_check = f("06_quad", "plot_poly_check.csv", plot_id_class),
    subplot_check = f("06_quad", "subplot_check.csv", 
      c(plot_id = "character", subplot_id = "character"), optional = TRUE),

    # AGB error propagation
    stem_agb_mc = f("07_agb_mc", "stem_agb_mc.csv"),
    quad_agb = f("07_agb_mc", "quad_agb.csv", quad_id_class),
    quad_agb_simu = f("07_agb_mc", "quad_agb_mc.csv", quad_id_class),
    plot_agb = f("07_agb_mc", "plot_agb.csv", plot_id_class),
    diam_error_fit = f("07_agb_mc", "diam_error.csv", optional = TRUE),

    # Summaries
    stem_summ = f("08_stem_summ", "stem_summ.gpkg"),
    quad_summ = f("09_quad_summ", "quad_summ.gpkg"),

    # Files to check results
    diam_dup = f("report", "diam_dup.csv", optional = TRUE),
    stem_outside = f("report", "stem_outside.csv", plot_id_class, optional = TRUE),
    tree_unmapped = f("report", "tree_unmapped.csv", plot_id_class, optional = TRUE)
  )
}

#' Objects read by each processing step
#'
#' @param param list of parameters, from ./00_param.R
#'
#' @return named list, one item per step in `step_order`, with the names of 
#'     the objects in `stepFiles()` which the step reads. Some objects are 
#'     only read with some methods, e.g. the coordinates of plot centres, 
#'     used by the regional height model
#'
stepInputs <- function(param) {
  h_regional <- if (param$height_method == "regional") "plot_cent"
  h_model <- if (param$height_method %in% c("field", "custom")) "height_mod"

  list(
    "fmt" = character(0),
    "05_record_fil" = c("stem", "plot"),
    "01_taxa" = c("stem", "wd", "height", "taxon"),
    "02_wd" = c("stem", "taxa", "wd", "plot", "record_agbd"),
    "03_height" = c("stem", "plot", "plot_pt", "height", "stem_wd", "record_agbd"),
    "04_agb_stem" = c("stem", "stem_wd", "stem_height", "plot", "record_agbd", 
      h_regional, h_model),
    "06_quad" = c("stem", "plot_pt", "record_agbd", "subplot"),
    "07_agb_mc" = c("stem", "stem_wd", "stem_height", "stem_agb", "record_fil", 
      "record_agbd", "quad_pt", "stem_pt", "plot", "plot_pt", "subplot", 
      h_regional, h_model, if (identical(param$diam_error, "field")) "stem_dup"),
    "08_stem_summ" = c("stem", "taxa", "stem_wd", "stem_height", "stem_agb", 
      "record_fil", "record_agbd", "stem_pt", "stem_agb_mc"),
    "09_quad_summ" = c("quad_poly", "quad_agb", "stem_summ"),
    "10_brm" = c("plot", "plot_pt", "plot_poly", "stem_summ", "quad_summ"),
    "11_report" = c("plot", "plot_pt", "plot_poly", "stem_summ", "quad_summ", 
      "quad_agb_simu", "plot_agb", "poly_check", "record_status", 
      "taxa_outcome", "height_mod_comp", "diam_error_fit", "diam_dup", 
      "stem_outside", "tree_unmapped", "subplot_check", "height", "wd", "taxon")
  )
}

#' Read a file written by a processing step
#'
#' @param x item of `stepFiles()`
#' @param name name of the object, used in error messages
#'
#' @return data frame from a .csv file, sf object from a .gpkg file, 
#'     character vector from a .txt file, or the object in an .rds file. NULL
#'     if the file is optional and does not exist
#'
stepRead <- function(x, name) {
  if (!file.exists(x$file)) {
    if (x$optional) {
      return(NULL)
    }
    stop("File of `", name, "` not found: ", x$file, 
      ". Run the step which writes it first", call. = FALSE)
  }
  switch(tolower(tools::file_ext(x$file)),
    csv = read.csv(x$file, colClasses = x$class),
    gpkg = st_read(x$file, quiet = TRUE),
    txt = readLines(x$file),
    rds = readRDS(x$file),
    stop("Don't know how to read ", x$file))
}

#' Directories written by a run in the output directory
#'
#' Outputs are written to `out_dir` itself, so only these directories are
#' the pipeline's: other files in `out_dir` are not counted as outputs, and 
#' are not deleted by `cleanOutputs()`.
#'
#' @param ver_dir directory of all outputs of a product version, `out_dir`
#'
#' @return paths of the directories of the steps, of the L1, L2 and L3 
#'     datasets, and of the report, which exist
#'
outputDirs <- function(ver_dir) {
  d <- file.path(ver_dir, c(step_order, "L1", "L2", "L3", "report"))
  d[dir.exists(d)]
}

#' Delete the outputs of previous runs of a product version
#'
#' The WFO cache, which stores choices made during interactive taxonomic name 
#' matching, is kept. Only the directories written by the pipeline are 
#' emptied, see `outputDirs()`.
#'
#' @param ver_dir directory of all outputs of a product version, `out_dir`
#'
cleanOutputs <- function(ver_dir) {
  message("Deleting previous outputs...")
  dirs_out <- outputDirs(ver_dir)
  files_rem <- list.files(dirs_out, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  files_rem <- files_rem[!basename(files_rem) %in% c("wfo_cache.csv", "wfo_cache_previous.csv", 
    "wfo_cache.rds")]
  invisible(file.remove(files_rem))

  # Delete empty sub-directories, deepest first
  dirs_rem <- unlist(lapply(dirs_out, list.dirs, recursive = TRUE))
  for (i in dirs_rem[order(nchar(dirs_rem), decreasing = TRUE)]) {
    if (length(list.files(i, all.files = TRUE, no.. = TRUE)) == 0) {
      unlink(i, recursive = TRUE)
    }
  }
}

#' Load the WFO cache of taxonomic name matches of a run
#'
#' The cache is an output: it is kept in the output directory, in
#' `01_taxa/wfo_cache.csv`, and is not deleted by `cleanOutputs()`. It is a 
#' .csv file, see `wfoCacheWrite()` in ./func.R, so that name matching choices 
#' can be reviewed without R. 
#'
#' Nothing is written with the raw data. An output directory which has no 
#' cache yet starts from a `wfo_cache.csv` supplied with the raw data, if 
#' there is one: in `raw_dir`, else in the directory containing it, where the 
#' cache was kept before, else one directory further up. So the matches of 
#' another product version, or those which come with example data, can be 
#' reused. Otherwise a cache saved as .rds by a previous version of the 
#' pipeline is converted, and the .rds file is not deleted.
#'
#' With `options(inv.wfo_fresh = TRUE)` the saved cache is not used: every 
#' name is matched again. The saved cache is first copied to 
#' `wfo_cache_previous.csv`, as it is replaced by the matches of this run.
#'
#' @param e environment of the run, created by `runSite()`
#'
wfoCacheLoad <- function(e) {
  wfo_path <- file.path(e$ver_dir, "01_taxa", "wfo_cache.csv")
  dir.create(dirname(wfo_path), recursive = TRUE, showWarnings = FALSE)
  if (isTRUE(getOption("inv.wfo_fresh"))) {
    if (file.exists(wfo_path)) {
      wfo_prev <- file.path(dirname(wfo_path), "wfo_cache_previous.csv")
      file.copy(wfo_path, wfo_prev, overwrite = TRUE)
      message("Names matched before are not used. They are kept in ", wfo_prev)
    }
    e$wfoCacheWrite(wfo_path, cache = list())
  } else if (!file.exists(wfo_path)) {
    raw_dir <- e$param$raw_dir
    wfo_in <- file.path(c(raw_dir, dirname(raw_dir), dirname(dirname(raw_dir))), 
      "wfo_cache.csv")
    wfo_in <- wfo_in[file.exists(wfo_in)]
    wfo_old <- c(
      file.path(dirname(raw_dir), "wfo_cache.rds"),
      file.path(e$acq_dir, "wfo_cache.rds"), 
      file.path(e$ver_dir, "01_taxa", "wfo_cache.rds"))
    wfo_old <- wfo_old[file.exists(wfo_old)]
    if (length(wfo_in) > 0) {
      message("Starting from the names matched before in ", wfo_in[1])
      file.copy(wfo_in[1], wfo_path)
    } else if (length(wfo_old) > 0) {
      message("Converting ", wfo_old[1], " to ", wfo_path)
      e$wfoCacheWrite(wfo_path, cache = readRDS(wfo_old[1]))
    }
  }
  e$wfoCacheRead(wfo_path)
  wfo_path
}

#' Run the data processing for one product version of an acquisition
#'
#' Reads and checks the parameters, then runs the processing steps in 
#' `step_order`. Each step is a script, run in its own environment, with the 
#' parameters `param`, the functions in ./func.R, its output directory 
#' `outdir`, and the files it reads from other steps, see `stepInputs()`. 
#' Nothing is written to the global environment, and the function does not 
#' prompt, so it can be used in scripts and scheduled jobs.
#'
#' @param p_file path to the parameters file, 
#'     ./site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml. A relative 
#'     path is relative to `workspace`
#' @param clean logical, if TRUE the outputs of previous runs of this software 
#'     version are deleted first, except the WFO cache
#' @param batch logical, if TRUE ambiguous taxonomic names are not prompted 
#'     for, see ./01_taxa.R. Sessions which are not interactive never prompt
#' @param from,to optional names of the first and last steps to run, see 
#'     `step_order`, e.g. `from = "07_agb_mc"` to repeat AGB error propagation 
#'     and the steps after it, using the outputs of earlier steps from a 
#'     previous run
#' @param workspace directory with ./site_config/ and ./dat/, by default the
#'     working directory. The run is done in this directory, so relative 
#'     paths in the parameters file are relative to it. The code is read 
#'     from `inv_code_dir`, the directory of this script
#'
#' @return invisibly, a list with the parameters `param`, the directory of 
#'     outputs `ver_dir`, the directories of the L1, L2 and L3 datasets 
#'     `L_dir`, and the run time of each step in seconds `step_time`
#'
runSite <- function(p_file, clean = FALSE, batch = !interactive(), 
  from = NULL, to = NULL, workspace = getwd()) {

  code_dir <- inv_code_dir
  if (!file.exists(file.path(code_dir, "func.R")) || 
    !file.exists(file.path(code_dir, "00_param.R"))) {
    stop("Code of the pipeline not found in ", code_dir, 
      ". Source ./run.R from the INV_processing repository")
  }
  if (length(workspace) != 1 || !dir.exists(workspace)) {
    stop("Workspace not found: ", workspace)
  }
  workspace <- normalizePath(workspace)
  wd_old <- setwd(workspace)
  on.exit(setwd(wd_old), add = TRUE)
  if (length(p_file) != 1 || !file.exists(p_file)) {
    stop("Parameters file not found: ", p_file, 
      if (!grepl("^(/|~|[A-Za-z]:)", p_file)) paste0(" in the workspace ", workspace))
  }

  # Steps to run
  from <- if (is.null(from)) step_order[1] else match.arg(from, step_order)
  to <- if (is.null(to)) step_order[length(step_order)] else match.arg(to, step_order)
  step_run <- step_order[seq_along(step_order) >= match(from, step_order) &
    seq_along(step_order) <= match(to, step_order)]
  if (length(step_run) == 0) {
    stop("`from` (", from, ") is after `to` (", to, "), steps are run in this order: ",
      paste(step_order, collapse = ", "))
  }
  if (clean && from != step_order[1]) {
    stop("`clean` deletes the outputs of all steps, so `from` cannot be set")
  }

  # Don't prompt for ambiguous taxonomic names in batch runs
  opt_old <- options(inv.batch = isTRUE(batch))
  on.exit(options(opt_old), add = TRUE)

  # Fewer simulations in AGB error propagation, only to run tests faster, see
  # ./tests/sim/
  if (!is.null(getOption("inv.nsim"))) {
    message("Option `inv.nsim` is set: ", getOption("inv.nsim"),
      " simulations in AGB error propagation, for tests only")
  }

  # Environment of the run, with functions, parameters, column classes of
  # data tables and output directories
  e <- new.env(parent = globalenv())
  e$code_dir <- code_dir
  e$workspace <- workspace
  source(file.path(code_dir, "func.R"), local = e)
  e$p_file <- p_file
  if (workspace != normalizePath(code_dir)) {
    message("Workspace: ", workspace)
  }
  message("Parameters: ", p_file)
  source(file.path(code_dir, "00_param.R"), local = e)

  if (clean) {
    cleanOutputs(e$ver_dir)
  }

  # Create output directories
  for (i in c(step_order, e$L_list, "report")) {
    dir.create(file.path(e$ver_dir, i), showWarnings = FALSE, recursive = TRUE)
  }

  # If S3, copy raw data from S3 bucket to local directory
  if (e$param$opt_s3 && "fmt" %in% step_run) {
    # Define S3 bucket where MAAP user directories are located
    s3_client <- paws::s3(config = list(region = "us-west-2"))
    bucket <- "maap-ops-workspace"

    # Download all files for this version of the raw data
    e$s3Download(s3_client, bucket, 
      prefix = e$param$s3_dir,
      dest = e$param$raw_dir)
  }

  # Create BIOMASS cache
  e$BIOMASS_cache <- "./dat/BIOMASS/cache"
  BIOMASS::createCache(e$BIOMASS_cache)
  for (i in c("CWD.bil", "bio4.bil", "bio15.bil", "E.bil")) {
    BIOMASS::cacheManager(i)
  }

  # Raw data, e.g. ./dat/sites/<SITE>/INV/<ACQUISITION>/L0/v1. Corrected raw
  # data go in a new directory, so that outputs can be reproduced
  e$indir <- e$param$raw_dir
  if ("fmt" %in% step_run && !dir.exists(e$indir)) {
    stop("Raw data directory not found: ", e$indir)
  }

  # Files read by steps. Each is read once, when first used by a step
  files <- stepFiles(e)
  inputs <- stepInputs(e$param)
  read_cache <- list()

  step_time <- setNames(rep(NA_real_, length(step_run)), step_run)
  for (s in step_run) {
    # Each step has its own environment, so that objects created by one step 
    # are not used by another without being written to file
    es <- new.env(parent = e)
    es$outdir <- if (s == "11_report") e$report_dir else file.path(e$ver_dir, s)

    for (i in inputs[[s]]) {
      if (!i %in% names(read_cache)) {
        # list(NULL) keeps optional files which do not exist in the cache
        read_cache[i] <- list(stepRead(files[[i]], i))
      }
      assign(i, read_cache[[i]], envir = es)
    }

    # AGB uses diameters corrected for taper, see `taper_method`
    if (s %in% c("04_agb_stem", "07_agb_mc")) {
      es$stem <- e$taperDiam(es$stem, es$stem_height)
    }
    if (s == "01_taxa") {
      es$wfo_path <- wfoCacheLoad(e)
    }

    script <- if (s == "fmt") {
      file.path(e$acq_dir, "fmt.R") 
    } else {
      file.path(code_dir, paste0(s, ".R"))
    }
    t0 <- Sys.time()
    e$runFn(script, es)
    step_time[s] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  }

  # List files written for site reports, and to check the results of each step
  message("Files for site reports and to check results, in ", e$report_dir, ":\n  ",
    paste(list.files(e$report_dir), collapse = "\n  "))
  message("Finished ", p_file, " in ", round(sum(step_time) / 60, 1), " minutes")

  invisible(list(
    param = e$param,
    ver_dir = e$ver_dir,
    L_dir = e$L_dir_list,
    step_time = step_time))
}

#' Run the data processing for several product versions, acquisitions or sites
#'
#' Runs `runSite()` for each parameters file. An error in one does not stop 
#' the others. 
#'
#' @param p_files paths to parameters files. By default, all files named
#'     param.yaml in ./site_config/
#' @param sites optional names of sites, to run only the parameters files in
#'     ./site_config/<SITE>/. The <SITE> directory is matched exactly, so e.g. 
#'     "Paracou" does not match "Paracou2"
#' @param clean,batch,workspace passed to `runSite()`. By default previous 
#'     outputs are deleted, ambiguous taxonomic names are not prompted for, 
#'     and the workspace is the working directory
#'
#' @return data frame with one row per parameters file: `p_file`, `status`
#'     ("ok" or "error"), the error `message` if any, and the run time `mins`
#'
runSiteAll <- function(p_files = NULL, sites = NULL, clean = TRUE, batch = TRUE,
  workspace = getwd()) {
  if (!dir.exists(workspace)) {
    stop("Workspace not found: ", workspace)
  }
  wd_old <- setwd(workspace)
  on.exit(setwd(wd_old), add = TRUE)
  if (is.null(p_files)) {
    p_files <- list.files("./site_config", "^param\\.yaml$", recursive = TRUE, full.names = TRUE)
  }
  if (!is.null(sites)) {
    p_files <- p_files[basename(dirname(dirname(dirname(p_files)))) %in% sites]
  }
  if (length(p_files) == 0) {
    stop("No parameters files found")
  }

  out <- lapply(p_files, function(i) {
    t0 <- Sys.time()
    msg <- tryCatch({
      runSite(i, clean = clean, batch = batch, workspace = ".")
      NA_character_
    }, error = function(err) conditionMessage(err))
    data.frame(
      p_file = i, 
      status = if (is.na(msg)) "ok" else "error", 
      message = msg,
      mins = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1))
  })
  out <- do.call(rbind, out)

  message("Runs: ", sum(out$status == "ok"), " ok, ", sum(out$status == "error"), " with errors")
  if (any(out$status == "error")) {
    message(paste0("  ", out$p_file[out$status == "error"], ": ", 
      out$message[out$status == "error"], collapse = "\n"))
  }
  out
}

# Run from the command line: Rscript run.R ...
# Not run when this script is sourced, where `sys.nframe()` is above zero
if (!interactive() && sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  usage <- paste0(
    "Usage:\n",
    "  Rscript run.R <param.yaml> [<param.yaml> ...] [--clean] [--workspace=<DIR>]\n",
    "  Rscript run.R --sites=<SITE>[,<SITE> ...] [--clean] [--workspace=<DIR>]\n",
    "  Rscript run.R --all [--clean] [--workspace=<DIR>]\n",
    "--clean deletes the outputs of previous runs first\n",
    "--workspace is the directory with site_config/ and dat/, by default the\n",
    "  working directory. Parameters files are relative to it")

  opt <- args[startsWith(args, "--")]
  p_files <- args[!startsWith(args, "--")]
  sites <- sub("^--sites=", "", opt[startsWith(opt, "--sites=")])
  workspace <- sub("^--workspace=", "", opt[startsWith(opt, "--workspace=")])
  opt_bad <- setdiff(opt, c("--clean", "--all", opt[startsWith(opt, "--sites=")],
    opt[startsWith(opt, "--workspace=")]))
  # One of: parameters files, --sites, --all
  n_mode <- (length(p_files) > 0) + (length(sites) > 0) + ("--all" %in% opt)
  if (length(opt_bad) > 0 || n_mode != 1 || length(sites) > 1 || length(workspace) > 1) {
    message(usage)
    quit(status = 2)
  }
  clean <- "--clean" %in% opt
  workspace <- if (length(workspace) == 1) path.expand(workspace) else getwd()

  if (length(p_files) == 1) {
    # One run. An error stops R with a non-zero exit status
    runSite(p_files, clean = clean, workspace = workspace)
  } else {
    # Several runs. The exit status is 1 if any failed
    runs <- runSiteAll(
      p_files = if (length(p_files) > 0) p_files,
      sites = if (length(sites) > 0) strsplit(sites, ",")[[1]],
      clean = clean, workspace = workspace)
    print(runs[, c("p_file", "status", "mins")])
    if (any(runs$status == "error")) {
      quit(status = 1)
    }
  }
}
