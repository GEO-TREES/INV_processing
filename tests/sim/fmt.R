# Format simulated data, used to test the pipeline, see ./tests/sim/simSite.R
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-12-03

# The simulated tables are already in the GEO-TREES format, so this script
# only checks them and writes them to `outdir`, under the file names expected
# by the other steps. Optional tables are only written if they were simulated

# Read a table with the column classes of its template, NULL if it does not
# exist
readFmt <- function(file, col_class) {
  f <- file.path(indir, file)
  if (!file.exists(f)) {
    return(NULL)
  }
  read.csv(f, colClasses = col_class)
}

stem <- readFmt("stem.csv", stem_col_class)
plot <- readFmt("plot.csv", plot_col_class)
plot_pt <- readFmt("pt.csv", pt_col_class)
height <- readFmt("height.csv", height_col_class)
wd <- readFmt("wd.csv", wd_col_class)
taxon <- readFmt("taxon.csv", taxon_col_class)
stem_dup <- readFmt("stem_dup.csv", stem_dup_col_class)
subplot <- readFmt("subplot.csv", subplot_col_class)

# Check all columns in output objects
colCheck(plot, plot_cols)
colCheck(plot_pt, pt_cols)
colCheck(stem, stem_cols)
if (!is.null(wd)) colCheck(wd, wd_cols)
if (!is.null(height)) colCheck(height, height_cols)
if (!is.null(taxon)) colCheck(taxon, taxon_cols)
if (!is.null(stem_dup)) colCheck(stem_dup, stem_dup_cols)
if (!is.null(subplot)) colCheck(subplot, subplot_cols)

# Check values
valCheck(
  plot = plot,
  stem = stem,
  pt = plot_pt,
  taxon = taxon,
  height = height,
  wd = wd,
  dup = stem_dup,
  subplot = subplot)

# Write to file
write.csv(plot_pt, file.path(outdir, "plot_pt.csv"), row.names = FALSE)
write.csv(plot, file.path(outdir, "plot.csv"), row.names = FALSE)
write.csv(stem, file.path(outdir, "stem.csv"), row.names = FALSE)
for (i in c("height", "wd", "taxon", "stem_dup", "subplot")) {
  x <- get(i)
  if (!is.null(x)) {
    write.csv(x, file.path(outdir, paste0(i, ".csv")), row.names = FALSE)
  }
}
