# Copy the L1, L2 and L3 datasets of a run to the directories of official
# GEO-TREES data uploads
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-12-05

# The processing workflow writes the datasets of a run to `out_dir` of its
# parameters file, in <out_dir>/L1/, <out_dir>/L2/ and <out_dir>/L3/. Official
# GEO-TREES data uploads also have a level for the version of the code:
#
#   <SITE>/INV/<ACQUISITION>/<PRODUCT VERSION>/<SOFTWARE VERSION>/<LEVEL>/
#
# e.g. PanamaCanal/INV/2023/v1/v0-1/L3/. This script copies the datasets of a
# run to these directories, in the directory `dest`. Nothing is uploaded, and
# the outputs of the run are not changed.
#
# From the command line, in the workspace, i.e. the directory with
# ./site_config/ and ./dat/:
#
#   Rscript zz_export.R <param.yaml> [<param.yaml> ...] [--dest=<DIR>]
#     [--overwrite] [--workspace=<DIR>]
#
# Or in R: source("./zz_export.R"); exportSite("./site_config/<SITE>/<ACQUISITION>/v1/param.yaml")
#
# This script does not use the other scripts of the repository, so it can be
# run on its own. It needs the packages yaml and jsonlite.

#' Software version recorded in the RO-Crate metadata of a dataset
#'
#' @param file path of `ro-crate-metadata.json`, written by ./10_brm.R
#'
#' @return string, e.g. "v0.1"
#'
exportSoftwareVersion <- function(file) {
  graph <- jsonlite::fromJSON(file, simplifyVector = FALSE)$`@graph`
  is_code <- vapply(graph, function(i) {
    "SoftwareApplication" %in% unlist(i$`@type`)
  }, logical(1))
  ver <- unlist(lapply(graph[is_code], function(i) i$version))
  if (length(ver) != 1 || !nzchar(ver)) {
    stop("The version of the code is not found in ", file)
  }
  ver
}

#' Copy the L1, L2 and L3 datasets of a run to the upload directories
#'
#' The datasets are copied to
#' `<dest>/<SITE>/INV/<ACQUISITION>/<PRODUCT VERSION>/<SOFTWARE VERSION>/<LEVEL>/`.
#' The product version is `product_version` of the parameters file, or the
#' name of `out_dir` if it is not given, as in ./00_param.R, with underscores
#' as hyphens, as in the names of the data files. The software
#' version is read from the RO-Crate metadata of each dataset, so it is the
#' version of the code which made the dataset, with dots as hyphens.
#'
#' Only the files of the run are copied: the RO-Crate metadata, the
#' parameters file, and the data files which the RO-Crate metadata lists. So
#' files left in the directory by a run with another version of the code are
#' not copied. In the copy of the RO-Crate metadata, the paths of the data
#' files are those of the copies.
#'
#' @param p_file path of the parameters file of the run, `param.yaml`
#' @param dest directory in which the upload directories are made
#' @param overwrite if TRUE, files already in an upload directory of this
#'     run are deleted and replaced. If FALSE, the default, they stop the
#'     export
#' @param workspace directory with ./site_config/ and ./dat/, by default the
#'     working directory. Relative paths, in the parameters file and in
#'     `p_file` and `dest`, are relative to it
#'
#' @return invisibly, a dataframe with one row per file copied: `level`,
#'     `from` and `to`
#'
exportSite <- function(p_file, dest = "./dat/upload", overwrite = FALSE,
  workspace = getwd()) {

  old_wd <- setwd(workspace)
  on.exit(setwd(old_wd), add = TRUE)

  if (!file.exists(p_file)) {
    stop("Parameters file not found: ", p_file)
  }
  param <- yaml::read_yaml(p_file)
  for (i in c("site_id", "acquisition_id", "out_dir")) {
    if (length(param[[i]]) != 1 || !nzchar(as.character(param[[i]]))) {
      stop("`", i, "` is not found in ", p_file)
    }
  }
  # As in ./00_param.R
  if (is.null(param$product_version)) {
    param$product_version <- gsub("[^A-Za-z0-9_-]+", "-", basename(param$out_dir))
  }

  levels <- c("L1", "L2", "L3")
  crate_name <- "ro-crate-metadata.json"
  level_dir <- setNames(file.path(param$out_dir, levels), levels)
  crate <- setNames(file.path(level_dir, crate_name), levels)
  if (!all(file.exists(crate))) {
    stop("Datasets not found, run the processing workflow first: ",
      paste(level_dir[!file.exists(crate)], collapse = ", "))
  }

  # Version of the code which made each dataset
  software <- vapply(crate, exportSoftwareVersion, character(1))
  if (length(unique(software)) > 1) {
    stop("The L1, L2 and L3 datasets were made by different versions of the code: ",
      paste(software, collapse = ", "), ". Run the processing workflow again")
  }
  software_sanit <- gsub("\\.", "-", software[1])

  to_dir <- setNames(file.path(dest, param$site_id, "INV", param$acquisition_id,
    gsub("_", "-", param$product_version), software_sanit, levels), levels)

  # Files of each dataset: those which the RO-Crate metadata lists and which
  # are in the directory of the dataset, with the metadata itself
  files <- lapply(levels, function(i) {
    graph <- jsonlite::fromJSON(crate[[i]], simplifyVector = FALSE)$`@graph`
    id <- basename(unlist(lapply(graph, function(j) {
      if ("File" %in% unlist(j$`@type`)) j$`@id`
    })))
    f <- intersect(list.files(level_dir[[i]]), c(id, crate_name))
    if (length(f) < 3) {
      stop("Data files listed in ", crate[[i]], " are not found in ", level_dir[[i]])
    }
    f
  })
  names(files) <- levels

  # Files already in the upload directories
  there <- unlist(lapply(to_dir, list.files, full.names = TRUE, all.files = TRUE,
    no.. = TRUE))
  if (length(there) > 0 && !overwrite) {
    stop("Files are already in ", paste(to_dir[dir.exists(to_dir)], collapse = ", "),
      ". Use overwrite = TRUE, or --overwrite, to replace them")
  }
  unlink(there, recursive = TRUE)

  out <- do.call(rbind, lapply(levels, function(i) {
    dir.create(to_dir[[i]], recursive = TRUE, showWarnings = FALSE)
    from <- file.path(level_dir[[i]], files[[i]])
    to <- file.path(to_dir[[i]], files[[i]])
    ok <- file.copy(from, to, overwrite = TRUE, copy.date = TRUE)
    if (!all(ok)) {
      stop("Files could not be copied to ", to_dir[[i]])
    }
    # Paths of the data files in the metadata are those of the copies
    crate_to <- file.path(to_dir[[i]], crate_name)
    txt <- readLines(crate_to, warn = FALSE)
    writeLines(gsub(paste0(level_dir[[i]], "/"), paste0(to_dir[[i]], "/"), txt,
      fixed = TRUE), crate_to)
    message(i, ": ", length(to), " files copied to ", to_dir[[i]])
    data.frame(level = i, from = from, to = to)
  }))
  invisible(out)
}

# Run from the command line
# Not run when this script is sourced, where `sys.nframe()` is above zero
if (!interactive() && sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  usage <- paste0(
    "Usage:\n",
    "  Rscript zz_export.R <param.yaml> [<param.yaml> ...] [--dest=<DIR>] [--overwrite] [--workspace=<DIR>]\n",
    "--dest is the directory in which the upload directories are made, by\n",
    "  default ./dat/upload\n",
    "--overwrite replaces files already in the upload directories of a run\n",
    "--workspace is the directory with site_config/ and dat/, by default the\n",
    "  working directory. Parameters files and --dest are relative to it")

  opt <- args[startsWith(args, "--")]
  p_files <- args[!startsWith(args, "--")]
  known <- grepl("^--(dest|workspace)=.+|^--overwrite$", opt)
  if (length(p_files) == 0 || any(!known)) {
    message(usage)
    quit(status = 1)
  }
  value <- function(name, default) {
    x <- sub(paste0("^--", name, "="), "", opt[startsWith(opt, paste0("--", name, "="))])
    if (length(x) == 0) default else x[length(x)]
  }
  for (i in p_files) {
    exportSite(i, dest = value("dest", "./dat/upload"),
      overwrite = "--overwrite" %in% opt, workspace = value("workspace", getwd()))
  }
}
