# Tests for formatting raw tables in the Shiny app, ./app/raw.R, and for
# the single-census checks, ./app/check.R
# Run from the repository root: testthat::test_file("./tests/test_raw.R")

# The app itself is not started. The tests check that raw tables in other
# layouts are read, mapped and converted, that the GEO-TREES tables which
# are made are accepted by `appFmt()` in ./app/fmt.R, as tables uploaded in
# the app are, and that each check flags a known mistake and nothing else

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")
old_wd <- setwd(root)
source("./func.R")
source("./app/fmt.R")
source("./app/raw.R")
source("./app/check.R")

# A raw stem table as a field team may keep it: other names, diameters in
# mm, dates as day/month/year, and status in words
rawExample <- function(n = 60, seed = 1) {
  set.seed(seed)
  d <- round(exp(rnorm(n, log(200), 0.5)))
  h <- 3 * (d / 10)^0.6 * exp(rnorm(n, 0, 0.1))
  data.frame(
    Plot = rep(c("P1", "P2"), each = n / 2),
    Tag = as.character(seq_len(n)),
    `DBH (mm)` = as.character(d),
    Genus = rep(c("Burkea", "Julbernardia", "Brachystegia"), length.out = n),
    Species = rep(c("africana", "paniculata", "spiciformis"), length.out = n),
    Status = rep(c("alive", "alive", "alive", "alive", "dead", "alive"), length.out = n),
    Date = rep(c("03/06/2024", "14/06/2024"), each = n / 2),
    X = as.character(round(runif(n, 0, 100), 1)),
    Y = as.character(round(runif(n, 0, 100), 1)),
    `Height (m)` = as.character(round(h, 1)),
    check.names = FALSE, stringsAsFactors = FALSE)
}

rawExampleMap <- function() {
  list(
    tables = list(stem = list(
      columns = list(
        site_id = list(value = "Site1"), acquisition_id = list(value = "2024"),
        plot_id = list(column = "Plot"), stem_id = list(column = "Tag"),
        diam_cm = list(column = "DBH (mm)", units = "mm"),
        taxon_genus = list(column = "Genus"), taxon_species = list(column = "Species"),
        code = list(column = "Status"),
        measurement_date = list(column = "Date", format = "%d/%m/%Y"),
        x_rel_m = list(column = "X", units = "m"), y_rel_m = list(column = "Y", units = "m"),
        height_m = list(column = "Height (m)", units = "m")),
      codes = list(Status = list(split = "cell", map = list(alive = "AS", dead = "DS"))))),
    plot = list(
      common = list(plot_planar = "TRUE", meas_diam_min_cm = "5", meas_pom_default_m = "1.3",
        meas_tree_stem = "TRUE", meas_tree_group = "TRUE", meas_dead = "TRUE",
        meas_fallen = "FALSE", meas_liana = "NA", meas_palm = "NA", meas_bamboo = "NA",
        meas_plot_loc = "Handheld GNSS", meas_stem_loc = "Tape measures"),
      dims = list(P1 = list(plot_length_m = 100, plot_width_m = 100),
        P2 = list(plot_length_m = 100, plot_width_m = 100))))
}

test_that("raw tables are read whatever their separator and decimal mark", {
  x <- rawExample(6)
  x$`DBH (mm)` <- c("12,5", "20,25", "7", "1.234,5", "", "NA")
  for (i in c("X", "Y", "Height (m)")) {
    x[[i]] <- sub(".", ",", x[[i]], fixed = TRUE)
  }
  f <- tempfile(fileext = ".csv")
  write.table(x, f, sep = ";", row.names = FALSE, quote = TRUE)
  r <- rawRead(f)
  expect_identical(attr(r, "read")$sep, ";")
  expect_identical(attr(r, "read")$dec, ",")
  expect_identical(names(r), names(x))
  expect_identical(rawNum(r$`DBH (mm)`, ","), c(12.5, 20.25, 7, 1234.5, NA, NA))

  # A file written by spreadsheet software, with a byte order mark and tabs
  f2 <- tempfile(fileext = ".txt")
  con <- file(f2, "wb")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("Plot\tTag\tdbh\nP1\t1\t10.5\nP1\t2\t\n\t\t\n")), con)
  close(con)
  r2 <- rawRead(f2)
  expect_identical(names(r2), c("Plot", "Tag", "dbh"))
  expect_identical(nrow(r2), 2L)
  expect_true(is.na(r2$dbh[2]))

  # One column means the separator is wrong
  expect_error(rawRead(f2, sep = ";", dec = "."), "one column")
})

test_that("files are stacked only if they have the same columns", {
  a <- rawExample(6)
  s <- rawStack(list(a.csv = a, b.csv = a[, rev(names(a))]))
  expect_identical(nrow(s), 12L)
  expect_identical(s$.file, rep(c("a.csv", "b.csv"), each = 6))
  expect_identical(s$.row, rep(1:6, 2))
  expect_error(rawStack(list(a.csv = a, b.csv = a[, -1])), "differ in: Plot")
})

test_that("columns are guessed from their names, and not between two columns", {
  g <- rawGuess(names(rawExample(6)))
  expect_identical(g$plot_id, "Plot")
  expect_identical(g$stem_id, "Tag")
  expect_identical(g$diam_cm, "DBH (mm)")
  expect_identical(g$taxon_genus, "Genus")
  expect_identical(g$taxon_species, "Species")
  expect_identical(g$taxon_name, character(0))
  expect_identical(g$code, "Status")
  expect_identical(g$measurement_date, "Date")
  expect_identical(g$x_rel_m, "X")
  expect_identical(g$height_m, "Height (m)")
  # No column is given to two variables
  expect_false(any(duplicated(unlist(g))))

  # Two columns which could be the diameter: neither is guessed
  expect_identical(rawGuess(c("dbh_2019", "dbh_2024", "tag"))$diam_cm, character(0))
  # A column of species without a column of genera holds whole names
  g2 <- rawGuess(c("plot", "tag", "dbh", "species"))
  expect_identical(g2$taxon_name, "species")
  expect_identical(g2$taxon_species, character(0))
  # Layouts of networks
  fp <- rawGuess(c("Plot Code", "TreeID", "Stem Group ID", "D4", "POM", "Recommended Species",
    "F1", "F2", "Census Date", "Census No"))
  expect_identical(fp$plot_id, "Plot Code")
  expect_identical(fp$stem_id, "TreeID")
  expect_identical(fp$tree_id, "Stem Group ID")
  expect_identical(fp$diam_cm, "D4")
  expect_identical(fp$taxon_name, "Recommended Species")
  expect_identical(fp$code, c("F1", "F2"))
  expect_identical(fp$census, "Census No")
  fg <- rawGuess(c("treeID", "stemID", "tag", "StemTag", "sp", "quadrat", "gx", "gy", "dbh",
    "hom", "ExactDate", "DFstatus", "codes"))
  expect_identical(fg$stem_id, "stemID")
  expect_identical(fg$tree_id, "treeID")
  expect_identical(fg$pom_m, "hom")
  expect_identical(fg$x_rel_m, "gx")
  expect_identical(fg$measurement_date, "ExactDate")
})

test_that("dates are read in the format chosen only", {
  # Each format reads its own dates only
  x <- c("2024-06-03", "2024-06", "2024", "2024.5", "03/06/2024", "2024-13-40")
  expect_identical(rawDate(x), c("2024-06-03", NA, NA, NA, NA, NA))
  expect_identical(rawDate(x, "ym"), c(NA, "2024-06", NA, NA, NA, NA))
  expect_identical(rawDate(x, "y"), c(NA, NA, "2024", NA, NA, NA))
  expect_identical(rawDate(x, "dec"), c(NA, NA, "2024.000", "2024.500", NA, NA))
  expect_false("auto" %in% raw_date_formats)
  # Year-first formats are recognised, day and month are never guessed
  expect_identical(rawDateGuess(c("2024-06-03", "2024-06-04")), "%Y-%m-%d")
  expect_identical(rawDateGuess(c("2024-06", NA, "2024-07")), "ym")
  expect_identical(rawDateGuess(c("2023", "2024")), "y")
  expect_identical(rawDateGuess(c("2023.5", "2024.25")), "dec")
  expect_null(rawDateGuess(c("03/06/2024", "04/06/2024")))
  expect_null(rawDateGuess(c("2024", "2024-06")))
  expect_identical(rawDate(c("03/06/2024", "31/12/2023", "12/31/2023", ""), "%d/%m/%Y"),
    c("2024-06-03", "2023-12-31", NA, NA))
  expect_identical(rawDate("03/06/2024", "%m/%d/%Y"), "2024-03-06")
  expect_identical(rawDate(c("45446", "abc"), "excel"), c("2024-06-03", NA))
  expect_identical(rawDate("03/06/2024 10:30", "%d/%m/%Y"), "2024-06-03")
  expect_identical(rawDate("2024-06-03 00:00:00"), "2024-06-03")
})

test_that("codes are joined by the rules of codeCombine()", {
  x <- list(c("A", "S"), c("D", "S", "F"), c("A", "B", "T"), c("A", "M", "H"),
    character(0), c("A", "BS"), NA_character_)
  flat <- vapply(x, function(i) paste(i[!is.na(i)], collapse = ""), character(1))
  flat[flat == ""] <- NA
  expect_identical(rawCodeJoin(x), codeCombine(flat))
  expect_identical(rawCodeJoin(x), c("AS", "DF", "AT", "AM", NA, "ASB", NA))
  # Values which are all ignored give no code
  expect_identical(rawCodeJoin(list(NULL, character(0), "A")), c(NA, NA, "A"))
  expect_identical(as.vector(rawCode(data.frame(s = c("x", "y")),
    list(s = list(split = "cell", map = list())))), c(NA_character_, NA_character_))
  # "Standing" is not added to stems without any code
  expect_identical(rawCodeJoin(list("A", "AF", "AM", character(0)), standing = TRUE),
    c("AS", "AF", "AM", NA))
})

test_that("code columns are translated, and values without a translation are listed", {
  x <- data.frame(status = c("alive", "dead", "alive", NA, "lost"),
    flags = c("b;h", "", "x", "b", NA), stringsAsFactors = FALSE)
  codes <- list(
    status = list(split = "cell", map = list(alive = "AS", dead = "DS")),
    flags = list(split = ";", map = list(b = "B", h = "H", x = "")))
  code <- rawCode(x, codes)
  expect_identical(as.vector(code), c("ASBH", "DS", "AS", "B", NA))
  expect_identical(attr(code, "unmapped")$value, "lost")
  expect_identical(attr(code, "unmapped")$n, 1L)

  expect_identical(rawFlagCount(x$flags, ";")$value, c("b", "h", "x"))
  expect_identical(rawFlagCount(x$flags, ";")$n, c(2L, 1L, 1L))
  expect_identical(rawFlags(c("ab", " c d", NA), "char"), list(c("a", "b"), c("c", "d"), character(0)))
  # Only words are guessed
  expect_identical(rawCodeGuess(c("Alive", "dead", "A", "1", "Dead - standing", "leaning")),
    c("A", "D", "", "", "DS", ""))
})

test_that("a mapping which cannot be applied says why, with names of the page", {
  cols <- names(rawExample(6))
  m <- rawExampleMap()$tables$stem
  expect_identical(rawMapCheck(m, cols), character(0))
  m2 <- m
  m2$columns$diam_cm <- NULL
  m2$columns$plot_id <- list(value = "P1")
  expect_identical(rawMapCheck(m2, cols), "Diameter is needed: choose its column.")
  m6 <- m
  m6$columns$site_id <- NULL
  expect_identical(rawMapCheck(m6, cols), "Site ID is needed: choose its column, or type a value.")
  # The tree ID is not needed: sites which don't group stems into trees
  expect_null(m$columns$tree_id)
  m3 <- m
  m3$columns$stem_id$column <- "Tag number"
  expect_match(rawMapCheck(m3, cols), "Stem ID or tag: the table has no column Tag number",
    all = FALSE)
  m4 <- m
  m4$columns$tree_id <- list(column = "Tag")
  expect_match(rawMapCheck(m4, cols), "Column Tag is chosen for more than one variable")
  m5 <- m
  m5$columns$census <- list(column = "Plot")
  expect_match(rawMapCheck(m5, cols), "Census: choose the census to keep", all = FALSE)
  expect_match(rawMapCheck(list(columns = list(plot_id = list(value = "P1"),
    point_id = list(column = "pt"), x_rel_m = list(column = "x"), y_rel_m = list(column = "y"))),
    c("pt", "x", "y"), "pt"), "Longitude and Latitude, or")
})

test_that("a raw stem table is formatted as a GEO-TREES stem table", {
  x <- rawExample()
  x$`DBH (mm)`[3] <- "12o"
  x$Date[5] <- "2024-06-03"
  fmt <- rawFmt(list(stem = x), rawExampleMap())
  s <- fmt$stem
  expect_identical(nrow(s), nrow(x))
  expect_identical(s$plot_id, x$Plot)
  # mm to cm
  expect_equal(s$diam_cm[1], as.numeric(x$`DBH (mm)`[1]) / 10)
  expect_identical(s$taxon_name[1:2], c("Burkea africana", "Julbernardia paniculata"))
  expect_identical(s$code[1:5], c("AS", "AS", "AS", "AS", "DS"))
  expect_identical(s$measurement_date[1], "2024-06-03")
  expect_false(any(c("taxon_genus", "census") %in% names(s)))
  # Values which cannot be read are empty, and listed
  expect_true(is.na(s$diam_cm[3]) && is.na(s$measurement_date[5]))
  expect_identical(fmt$problems$record_id, c(3L, 5L))
  expect_identical(fmt$problems$value, c("12o", "2024-06-03"))
  expect_identical(fmt$problems$message,
    c("Diameter is not a number", "Measurement date is not a date in the format chosen"))
  # The taxonomy table is made from the genus and species
  expect_identical(fmt$taxon$taxon_name,
    c("Brachystegia spiciformis", "Burkea africana", "Julbernardia paniculata"))
  expect_identical(fmt$taxon$taxon_genus, c("Brachystegia", "Burkea", "Julbernardia"))
  # The plot table has a row per plot of the stem table
  expect_identical(fmt$plot$plot_id, c("P1", "P2"))
  # The site and acquisition are written to the stem and plot tables
  expect_identical(unique(s$site_id), "Site1")
  expect_identical(fmt$plot$site_id, c("Site1", "Site1"))
  expect_identical(fmt$plot$acquisition_id, c("2024", "2024"))
  expect_identical(fmt$plot$meas_liana, c(NA, NA))
  expect_identical(fmt$plot$meas_fallen, c(FALSE, FALSE))
  expect_identical(rawPlotCheck(c("P1", "P2"), rawExampleMap()$plot), character(0))
  expect_match(rawPlotCheck(c("P1", "P3"), rawExampleMap()$plot), "Plot P3: length and width")
  # A minimum diameter or default point of measurement of 0 is refused, as
  # `plotValCheck()` in ./func.R stops on it
  m <- rawExampleMap()$plot
  m$common$meas_diam_min_cm <- "0"
  m$common$meas_pom_default_m <- "0"
  expect_length(grep("must be a number more than 0", rawPlotCheck(c("P1", "P2"), m)), 2L)
})

test_that("circumferences, constants and one census of several are handled", {
  x <- data.frame(tag = c("1", "2", "1", "2"), gbh = c("31.4", "62.8", "34.5", "65.9"),
    cens = c("1", "1", "2", "2"), stringsAsFactors = FALSE)
  map <- list(columns = list(plot_id = list(value = "Plot A"), stem_id = list(column = "tag"),
    diam_cm = list(column = "gbh", units = "circumference, cm"),
    measurement_date = list(value = "2024", format = "y"), census = list(column = "cens")),
    census_keep = "2")
  r <- rawFmtStem(x, map)
  expect_identical(nrow(r$stem), 2L)
  expect_identical(r$dropped, 2L)
  expect_equal(r$stem$diam_cm, c(34.5, 65.9) / pi)
  expect_identical(r$stem$plot_id, c("Plot A", "Plot A"))
  expect_identical(r$stem$measurement_date, c("2024", "2024"))
  # Where each record is in the raw table
  expect_identical(r$source$row, 3:4)
  expect_true(all(is.na(r$stem$code)))
})

test_that("tables formatted from raw tables are accepted by appFmt()", {
  x <- rawExample()
  pt <- data.frame(plot = rep(c("P1", "P2"), each = 4), corner = rep(c("SW", "NW", "NE", "SE"), 2),
    px = rep(c(0, 0, 100, 100), 2), py = rep(c(0, 100, 100, 0), 2),
    lon = c(15.1, 15.1, 15.1009, 15.1009, 15.2, 15.2, 15.2009, 15.2009),
    lat = c(-15.1, -15.0991, -15.0991, -15.1, -15.2, -15.1991, -15.1991, -15.2))
  pt[] <- lapply(pt, as.character)
  map <- rawExampleMap()
  map$tables$pt <- list(columns = list(plot_id = list(column = "plot"),
    point_id = list(column = "corner"), x_rel_m = list(column = "px", units = "m"),
    y_rel_m = list(column = "py", units = "m"), longitude = list(column = "lon"),
    latitude = list(column = "lat")))
  expect_identical(rawMapCheck(map$tables$pt, names(pt), "pt"), character(0))
  fmt <- rawFmt(list(stem = x, pt = pt), map)
  expect_identical(nrow(fmt$problems), 0L)

  indir <- tempfile()
  outdir <- tempfile()
  dir.create(indir)
  dir.create(outdir)
  for (i in c("stem", "plot", "pt", "taxon")) {
    write.csv(fmt[[i]], file.path(indir, app_tables[[i]]$file), row.names = FALSE, na = "")
  }
  env <- new.env(parent = globalenv())
  for (i in names(app_tables)) {
    assign(app_tables[[i]]$cols, read.csv(file.path("./templates",
      paste0(app_tables[[i]]$cols, ".csv"))), envir = env)
  }
  tabs <- suppressWarnings(suppressMessages(
    appFmt(indir, outdir, list(site_id = "Site1", acquisition_id = "2024"), env)))
  expect_identical(nrow(tabs$stem), nrow(x))
  expect_equal(tabs$stem$diam_cm, fmt$stem$diam_cm)
  expect_identical(tabs$stem$measurement_date_res[1], "YYYY-MM-DD")
  expect_equal(tabs$stem$measurement_date[1], decDate("2024-06-03"))
  expect_identical(tabs$stem$tree_id, tabs$stem$stem_id)
  expect_identical(nrow(tabs$pt), 8L)
  expect_true(all(tabs$pt$crs_epsg == 32733))
  expect_identical(tabs$plot$plot_planar, c(TRUE, TRUE))
})

test_that("a mapping is written and read back, and gives the same tables", {
  dir <- tempfile()
  dir.create(dir)
  x <- rawExample()
  x$Status[1] <- "dead: fallen #1"
  write.csv(x[1:30, ], file.path(dir, "p1.csv"), row.names = FALSE)
  write.csv(x[31:60, ], file.path(dir, "p2.csv"), row.names = FALSE)
  map <- rawExampleMap()
  map$tables$stem$files <- c("p1.csv", "p2.csv")
  map$tables$stem$read <- list(sep = ",", dec = ".", skip = 0)
  map$tables$stem$codes$Status$map[["dead: fallen #1"]] <- "DF"
  f <- file.path(dir, "fmt_map.yaml")
  rawMapWrite(map, f)
  back <- rawMapRead(f)
  expect_identical(back$tables$stem$columns$diam_cm, map$tables$stem$columns$diam_cm)
  expect_identical(back$tables$stem$codes$Status$map, map$tables$stem$codes$Status$map)
  fmt <- rawFmt(rawReadAll(back, dir), back)
  expect_identical(fmt$stem$code[1], "DF")
  expect_identical(fmt$source$file[c(1, 31)], c("p1.csv", "p2.csv"))
  expect_identical(fmt$source$row[31], 1L)
  expect_equal(fmt$stem, rawFmt(list(stem = x), map)$stem)
  expect_error(rawMapRead(file.path(root, "templates", "param.yaml")), "not a mapping")
})

## Checks ----

# A stem table without mistakes, as `rawFmt()` gives it
cleanFmt <- function() {
  fmt <- rawFmt(list(stem = rawExample()), rawExampleMap())
  fmt$stem$pom_m <- 1.3
  fmt$stem$tree_id <- fmt$stem$stem_id
  fmt
}
# Checks which flag records of `fmt`
flagged <- function(fmt, ...) {
  f <- rawCheck(fmt, ...)
  unique(f$check)
}

test_that("a table without mistakes has no flags, except names of dead stems", {
  f <- rawCheck(cleanFmt())
  expect_identical(nrow(f), 0L)
  expect_identical(nrow(rawCheckSummary(f)), 0L)
})

test_that("each check flags its mistake, and only that", {
  one <- function(change, check, severity, record = 2L, ...) {
    fmt <- cleanFmt()
    fmt <- change(fmt)
    f <- rawCheck(fmt, ...)
    expect_identical(unique(f$check), check)
    expect_identical(unique(f$severity), severity)
    if (!is.null(record)) {
      expect_identical(sort(f$record_id), record)
    }
    invisible(f)
  }
  set <- function(col, val, i = 2L) function(fmt) {
    fmt$stem[[col]][i] <- val
    fmt
  }
  one(set("plot_id", NA), "Stems without a plot", "error")
  one(set("stem_id", NA), "Stems without a stem ID", "warning")
  one(set("stem_id", "1"), "Stem IDs used more than once in a plot", "warning", 1:2)
  one(set("diam_cm", 0), "Diameters of zero or less", "error")
  one(set("diam_cm", NA), "Live standing stems without a diameter", "warning")
  one(function(fmt) {
    fmt$stem$diam_cm[2] <- 3
    fmt$stem$height_m[2] <- NA
    fmt
  }, "Stems below the minimum diameter of the plot", "warning")
  one(function(fmt) {
    fmt$stem$diam_cm[2] <- 180
    fmt$stem$height_m[2] <- NA
    fmt
  }, "Very large stems", "warning")
  one(set("pom_m", 130), "Points of measurement above 50 m", "error")
  one(set("pom_m", 13), "Points of measurement which may be in other units", "warning")
  one(set("pom_m", 2.5), "Points of measurement which differ from the default", "warning")
  one(set("height_m", 0), "Heights of zero or less", "error")
  one(set("height_m", 60), c("Heights far from the height-diameter model"), "warning")
  one(set("code", "AD"), c("Stems both alive and dead", "Live stems neither standing nor fallen"),
    c("error", "warning"), c(2L, 2L))
  one(set("code", NA), "Stems without a code", "warning")
  one(set("code", "A"), "Live stems neither standing nor fallen", "warning")
  one(set("code", "S"), "Stems neither alive nor dead", "warning")
  one(set("code", "DM"), "Missing stems with a measurement", "error")
  one(set("measurement_date", "1824-06-03"),
    c("Dates before 1900", "Dates far from the other dates of the plot")[1], "error")
  one(set("measurement_date", "2021-06-03"), "Dates far from the other dates of the plot", "warning")
  one(set("x_rel_m", 250), "Stems outside their plot", "warning")
  one(set("x_rel_m", NA), c("Stems with one coordinate", "Plots with stems without coordinates"),
    "warning", NULL)
  one(set("taxon_name", NA), "Stems without a taxonomic name", "warning")
  one(set("taxon_name", "Burkea africanna"), "Names which may be misspelt", "warning")
  one(set("taxon_name", "Burkeaa paniculata", 4L), "Names which may be misspelt", "warning", 4L)
  one(set("taxon_name", "Burkea sp."), "Names not identified to species", "warning")
  one(set("taxon_name", "Fabaceae 12"), "Names with unusual characters", "warning")
  one(function(fmt) {
    fmt$stem$tree_id[2] <- fmt$stem$tree_id[1]
    fmt$stem$x_rel_m[1:2] <- c(10, 30)
    fmt
  }, c("Trees with more than one taxonomic name", "Stems of one tree far apart"), "warning", NULL)
  # A code for a buttress explains a point of measurement which was moved
  expect_identical(flagged(set("code", "ASU")(set("pom_m", 2.5)(cleanFmt()))), character(0))
})

test_that("units and values which cannot be read are flagged", {
  # One plot in mm, read as cm
  fmt <- cleanFmt()
  p2 <- fmt$stem$plot_id == "P2"
  fmt$stem$diam_cm[p2] <- fmt$stem$diam_cm[p2] * 10
  fmt$stem$height_m <- NULL
  f <- rawCheck(fmt, th = list(diam_max_cm = 1000))
  expect_true("Plots whose diameters may be in other units" %in% f$check)
  # The whole table in mm, read as cm
  fmt <- cleanFmt()
  fmt$stem$diam_cm <- fmt$stem$diam_cm * 10
  fmt$stem$height_m <- NULL
  f <- rawCheck(fmt, th = list(diam_max_cm = 1000))
  expect_identical(unique(f$check), "Diameters which may be in other units")
  expect_true(is.na(f$record_id))

  # A value which is not a number is an error, with its place in the file
  x <- rawExample()
  x$`DBH (mm)`[3] <- "12o"
  x$.file <- "census.csv"
  x$.row <- seq_len(nrow(x))
  f <- rawCheck(rawFmt(list(stem = x), rawExampleMap()))
  bad <- f[f$group == "Format", ]
  expect_identical(bad$severity, "error")
  expect_identical(bad$value, "12o")
  expect_identical(bad$file, "census.csv")
  expect_identical(bad$row, 3L)
  expect_match(bad$message, "Diameter is not a number, in column DBH \\(mm\\)")
  # Errors come first in the summary
  s <- rawCheckSummary(f)
  expect_identical(s$severity[1], "error")
  expect_identical(sum(s$n), nrow(f))
})

test_that("plot dimensions are read from a raw plot table", {
  x <- rawExample()
  pl <- data.frame(Name = c("P1", "P2", "P9"), `Length (ft)` = c("328.084", "164.042", "10"),
    Width = c("100", "50", "10"), check.names = FALSE, stringsAsFactors = FALSE)
  g <- rawGuess(names(pl), "plot")
  expect_identical(g$plot_length_m, "Length (ft)")
  expect_identical(g$plot_width_m, "Width")
  map <- rawExampleMap()
  map$plot$dims <- NULL
  map$tables$plot <- list(columns = list(plot_id = list(column = "Name"),
    plot_length_m = list(column = "Length (ft)", units = "ft"),
    plot_width_m = list(column = "Width", units = "m")))
  expect_identical(rawMapCheck(map$tables$plot, names(pl), "plot"), character(0))
  expect_match(rawMapCheck(list(columns = list(plot_id = list(column = "Name"))), names(pl),
    "plot"), "Plot length and Plot width")
  fmt <- rawFmt(list(stem = x, plot = pl), map)
  expect_identical(fmt$plot$plot_id, c("P1", "P2"))
  expect_equal(fmt$plot$plot_length_m, c(100, 50), tolerance = 1e-4)
  expect_equal(fmt$plot$plot_width_m, c(100, 50))
  expect_equal(fmt$plot$meas_diam_min_cm, c(5, 5))
  expect_identical(rawPlotCheck(c("P1", "P2"), map$plot, fmt$plot_tab), character(0))
  # Plots of the stem table which the raw plot table lacks, and bad values
  expect_match(rawPlotCheck(c("P1", "P3"), map$plot, fmt$plot_tab),
    "no row for plot P3 of the stem table")
  pl$Width[2] <- "wide"
  fmt2 <- rawFmt(list(stem = x, plot = pl), map)
  expect_match(rawPlotCheck(c("P1", "P2"), map$plot, fmt2$plot_tab),
    "no plot width above zero for P2")
  # A column of the raw plot table is used in place of the value typed
  pl$`Min DBH` <- c("10", "1", "5")
  map$tables$plot$columns$meas_diam_min_cm <- list(column = "Min DBH", units = "cm")
  map$plot$common$meas_diam_min_cm <- ""
  fmt3 <- rawFmt(list(stem = x, plot = pl), map)
  expect_equal(fmt3$plot$meas_diam_min_cm, c(10, 1))
  # Or one value for all plots, in the units chosen
  map$tables$plot$columns$meas_diam_min_cm <- list(value = "50", units = "mm")
  map$tables$plot$columns$meas_pom_default_m <- list(value = "1.3", units = "m")
  fmt4 <- rawFmt(list(stem = x, plot = pl), map)
  expect_equal(fmt4$plot$meas_diam_min_cm, c(5, 5))
  expect_equal(fmt4$plot$meas_pom_default_m, c(1.3, 1.3))
  # A default point of measurement above 2 m, e.g. 130 typed with m, is
  # a warning, as it is in the pipeline
  map$tables$plot$columns$meas_pom_default_m <- list(value = "130", units = "m")
  fmt5 <- rawFmt(list(stem = x, plot = pl), map)
  expect_false(any(grepl("point of measurement",
    rawPlotCheck(c("P1", "P2"), map$plot, fmt5$plot_tab))))
  fl <- rawCheck(fmt5)
  expect_identical(fl$severity[fl$check == "Default point of measurement above 2 m"],
    c("warning", "warning"))
  # So is a minimum diameter above 10 cm
  map$tables$plot$columns$meas_diam_min_cm <- list(value = "50", units = "cm")
  fmt6 <- rawFmt(list(stem = x, plot = pl), map)
  expect_false(any(grepl("inimum diameter",
    rawPlotCheck(c("P1", "P2"), map$plot, fmt6$plot_tab))))
  fl <- rawCheck(fmt6)
  expect_identical(fl$severity[fl$check == "Minimum diameter above 10 cm"],
    c("warning", "warning"))
})

test_that("height, wood density, repeat diameter and subplot tables are formatted", {
  x <- rawExample()
  x$Quadrat <- rep(c("Q1", "Q2"), length.out = nrow(x))
  map <- rawExampleMap()
  map$tables$stem$columns$subplot_id <- list(column = "Quadrat")
  ht <- data.frame(plot = c("P1", "P1", "P2"), `dbh mm` = c("120", "300", "450"),
    `ht ft` = c("26.2", "49.2", "65.6"), genus = c("Burkea", "Burkea", "Julbernardia"),
    sp = c("africana", NA, "paniculata"), check.names = FALSE, stringsAsFactors = FALSE)
  wd <- data.frame(species = c("Burkea africana", "Julbernardia paniculata"),
    `WD kg m-3` = c("750", "690"), sd = c("50", "40"), n = c("5", "3"),
    check.names = FALSE, stringsAsFactors = FALSE)
  dup <- data.frame(Plot = c("P1", "P1"), Tag = c("1", "2"), gbh = c(x$`DBH (mm)`[1:2]),
    when = c("2024-06", "2024-06"), stringsAsFactors = FALSE)
  dup$gbh <- as.character(round(as.numeric(dup$gbh) * pi, 1))
  sub <- data.frame(plot = rep(c("P1", "P2"), each = 2), quad = rep(c("Q1", "Q2"), 2),
    x0 = c("0", "5000"), x1 = c("5000", "10000"), y0 = "0", y1 = "10000",
    stringsAsFactors = FALSE)
  # A column of species without a column of genera holds whole names
  expect_identical(rawGuess(names(wd), "wd")$taxon_name, "species")
  expect_identical(rawGuess(names(sub), "subplot")$subplot_id, "quad")
  map$tables$height <- list(columns = list(plot_id = list(column = "plot"),
    diam_cm = list(column = "dbh mm", units = "mm"), height_m = list(column = "ht ft", units = "ft"),
    taxon_genus = list(column = "genus"), taxon_species = list(column = "sp")))
  map$tables$wd <- list(columns = list(taxon_name = list(column = "species"),
    wood_density_gcm3 = list(column = "WD kg m-3", units = names(raw_units$wd)[2]),
    wood_density_sd_gcm3 = list(column = "sd", units = names(raw_units$wd)[2]),
    wood_density_n = list(column = "n")))
  map$tables$stem_dup <- list(columns = list(plot_id = list(column = "Plot"),
    stem_id = list(column = "Tag"), diam_cm = list(column = "gbh", units = "circumference, mm"),
    measurement_date = list(column = "when", format = "ym")))
  map$tables$subplot <- list(columns = list(plot_id = list(column = "plot"),
    subplot_id = list(column = "quad"), x_rel_min_m = list(column = "x0", units = "cm"),
    x_rel_max_m = list(column = "x1", units = "cm"), y_rel_min_m = list(column = "y0", units = "cm"),
    y_rel_max_m = list(column = "y1", units = "cm")))
  raw <- list(stem = x, height = ht, wd = wd, stem_dup = dup, subplot = sub)
  for (t in names(raw)) {
    expect_identical(rawMapCheck(map$tables[[t]], names(raw[[t]]), t), character(0))
  }
  expect_match(rawMapCheck(list(columns = list(wood_density_gcm3 = list(column = "sd"))),
    names(wd), "wd"), "Taxonomic name is needed")
  fmt <- rawFmt(raw, map)
  expect_identical(nrow(fmt$problems), 0L)
  expect_equal(fmt$height$diam_cm, c(12, 30, 45))
  expect_equal(fmt$height$height_m, c(26.2, 49.2, 65.6) * 0.3048)
  expect_identical(fmt$height$taxon_name, c("Burkea africana", "Burkea", "Julbernardia paniculata"))
  expect_equal(fmt$wd$wood_density_gcm3, c(0.75, 0.69))
  expect_identical(fmt$wd$wood_density_n, c(5L, 3L))
  expect_equal(fmt$stem_dup$diam_cm, fmt$stem$diam_cm[1:2], tolerance = 1e-2)
  expect_identical(fmt$stem_dup$measurement_date, c("2024-06", "2024-06"))
  expect_equal(fmt$subplot$x_rel_max_m, c(50, 100, 50, 100))
  expect_identical(nrow(rawCheck(fmt)[rawCheck(fmt)$group %in% chk_groups, ]), 0L)

  # The tables are accepted as tables uploaded in the app are
  indir <- tempfile()
  outdir <- tempfile()
  dir.create(indir)
  dir.create(outdir)
  pt <- data.frame(plot_id = rep(c("P1", "P2"), each = 4), point_id = rep(1:4, 2),
    x_rel_m = rep(c(0, 0, 100, 100), 2), y_rel_m = rep(c(0, 100, 100, 0), 2),
    longitude = c(15.1, 15.1, 15.1009, 15.1009, 15.2, 15.2, 15.2009, 15.2009),
    latitude = c(-15.1, -15.0991, -15.0991, -15.1, -15.2, -15.1991, -15.1991, -15.2))
  fmt$pt <- pt
  for (i in intersect(names(app_tables), names(fmt))) {
    write.csv(fmt[[i]], file.path(indir, app_tables[[i]]$file), row.names = FALSE, na = "")
  }
  env <- new.env(parent = globalenv())
  for (i in names(app_tables)) {
    assign(app_tables[[i]]$cols, read.csv(file.path("./templates",
      paste0(app_tables[[i]]$cols, ".csv"))), envir = env)
  }
  tabs <- suppressWarnings(suppressMessages(
    appFmt(indir, outdir, list(site_id = "Site1", acquisition_id = "2024"), env)))
  expect_identical(nrow(tabs$height), 3L)
  expect_identical(nrow(tabs$wd), 2L)
  expect_identical(nrow(tabs$stem_dup), 2L)
  expect_identical(nrow(tabs$subplot), 4L)
  expect_identical(unique(tabs$stem$site_id), "Site1")

  # Mistakes in the other tables are flagged, with the row of the raw table
  ht$`ht ft`[2] <- "tall"
  wd$`WD kg m-3`[1] <- "0.75"
  wd <- rbind(wd, data.frame(species = "Acacia sp", `WD kg m-3` = "800", sd = NA, n = NA,
    check.names = FALSE))
  dup$Tag[2] <- "999"
  sub$x1[1] <- "0"
  sub <- sub[-4, ]
  fl <- rawCheck(rawFmt(list(stem = x, height = ht, wd = wd, stem_dup = dup, subplot = sub), map))
  fl <- fl[fl$group %in% chk_groups, ]
  got <- function(check) fl$row[fl$check == check]
  expect_identical(got("Values which could not be read: Height is not a number"), 2L)
  expect_identical(got("Heights which are missing or not above zero"), 2L)
  expect_identical(got("Wood densities outside 0.08 to 1.39 g cm-3"), 1L)
  expect_identical(got("Names which are not in the stem table"), 3L)
  expect_identical(got("Stems which are not in the stem table"), 2L)
  expect_identical(got("Subplots whose lowest coordinate is not below the highest"), 1L)
  expect_identical(fl$value[fl$check == "Subplots of the stem table without bounds"], "Q2")
  expect_identical(sort(unique(fl$check)), sort(c(
    "Values which could not be read: Height is not a number",
    "Heights which are missing or not above zero",
    "Wood densities outside 0.08 to 1.39 g cm-3", "Names which are not in the stem table",
    "Stems which are not in the stem table",
    "Subplots whose lowest coordinate is not below the highest",
    "Subplots of the stem table without bounds")))
})

test_that("dates after the start of next year are errors, as in the pipeline", {
  stem <- data.frame(record_id = 1:6, plot_id = "P1", stem_id = as.character(1:6),
    measurement_date = c("2026-11-01", "2027-01-01", "2027-01-02", "2027-03", "2027",
      "2027.2"))
  f <- chkDate(stem, today = as.Date("2026-12-05"))
  expect_identical(f$record_id[f$check == "Dates after the start of next year"], 3:6)
  expect_identical(unique(f$severity[f$check == "Dates after the start of next year"]), "error")
  expect_identical(f$record_id[f$check == "Dates in the future"], 2L)
  # `stemValCheck()` in ./func.R stops on a decimal year after next year
  expect_identical(decDate(stem$measurement_date[2:5]) > 2027, c(FALSE, TRUE, TRUE, TRUE))
})

test_that("wood densities without a name, or with a repeated name, are warnings", {
  fmt <- list(stem = data.frame(plot_id = "P1", taxon_name = "Burkea africana"),
    wd = data.frame(taxon_name = c("Burkea africana", "Burkea africana", NA),
      wood_density_gcm3 = c(0.5, 0.6, 0.7)))
  f <- chkTables(fmt)
  expect_identical(f$row[f$check == "Rows without a taxonomic name"], 3L)
  expect_identical(f$row[f$check == "Names with more than one row"], 2L)
  expect_identical(unique(f$severity), "warning")
})

test_that("a stem table with two sites is an error", {
  x <- rawExample()
  x$Site <- c("Other", rep("Site1", nrow(x) - 1))
  map <- rawExampleMap()
  map$tables$stem$columns$site_id <- list(column = "Site")
  fl <- rawCheck(rawFmt(list(stem = x), map))
  expect_identical(fl$record_id[fl$check == "More than one site ID"], 1L)
  expect_identical(fl$severity[fl$check == "More than one site ID"], "error")
})

test_that("the format step makes the tables from raw tables and their mapping", {
  indir <- tempfile()
  outdir <- tempfile()
  dir.create(indir)
  dir.create(outdir)
  x <- rawExample()
  pt <- data.frame(plot = rep(c("P1", "P2"), each = 4), corner = rep(c("SW", "NW", "NE", "SE"), 2),
    px = rep(c(0, 0, 100, 100), 2), py = rep(c(0, 100, 100, 0), 2),
    lon = c(15.1, 15.1, 15.1009, 15.1009, 15.2, 15.2, 15.2009, 15.2009),
    lat = c(-15.1, -15.0991, -15.0991, -15.1, -15.2, -15.1991, -15.1991, -15.2))
  write.csv(x, file.path(indir, "census.csv"), row.names = FALSE)
  write.csv(pt, file.path(indir, "corners.csv"), row.names = FALSE)
  map <- rawExampleMap()
  map$tables$stem$files <- list("census.csv")
  map$tables$pt <- list(files = list("corners.csv"), columns = list(
    plot_id = list(column = "plot"), point_id = list(column = "corner"),
    x_rel_m = list(column = "px", units = "m"), y_rel_m = list(column = "py", units = "m"),
    longitude = list(column = "lon"), latitude = list(column = "lat")))
  rawMapWrite(map, file.path(indir, app_raw_map))
  # Only raw files and the mapping are in the raw data directory
  expect_false(any(file.exists(file.path(indir, c("stem.csv", "plot.csv", "pt.csv")))))
  expect_identical(names(appFmtRaw(indir, tempfile())), c("plot", "pt", "stem", "taxon"))
  env <- new.env(parent = globalenv())
  for (i in names(app_tables)) {
    assign(app_tables[[i]]$cols, read.csv(file.path("./templates",
      paste0(app_tables[[i]]$cols, ".csv"))), envir = env)
  }
  tabs <- suppressWarnings(suppressMessages(
    appFmt(indir, outdir, list(site_id = "Site1", acquisition_id = "2024"), env)))
  expect_true(all(file.exists(file.path(outdir, c("stem.csv", "plot.csv", "plot_pt.csv")))))
  expect_equal(tabs$stem$diam_cm, as.numeric(x$`DBH (mm)`) / 10)
  expect_identical(nrow(tabs$pt), 8L)

  # A table in the GEO-TREES format in the directory is used in its place,
  # and a table in `skip` of the mapping is not made
  tx <- data.frame(taxon_name = c("Burkea africana", "Julbernardia paniculata",
    "Brachystegia spiciformis"), taxon_family = "Leguminosae",
    taxon_genus = c("Burkea", "Julbernardia", "Brachystegia"),
    taxon_species = c("africana", "paniculata", "spiciformis"))
  write.csv(tx, file.path(indir, "taxon.csv"), row.names = FALSE)
  tabs <- suppressWarnings(suppressMessages(
    appFmt(indir, outdir, list(site_id = "Site1", acquisition_id = "2024"), env)))
  expect_identical(unique(tabs$taxon$taxon_family), "Leguminosae")
  unlink(file.path(indir, "taxon.csv"))
  map$skip <- list("taxon")
  rawMapWrite(map, file.path(indir, app_raw_map))
  expect_identical(names(appFmtRaw(indir, tempfile())), c("plot", "pt", "stem"))
  expect_identical(unlist(rawMapRead(file.path(indir, app_raw_map))$skip), "taxon")
})

test_that("tables made in the app are those made from code with the saved mapping", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny)
    library(bslib)
  }))
  source("./app/raw_ui.R")
  dir <- tempfile()
  dir.create(dir)
  x <- rawExample()
  x$`DBH (mm)`[3] <- "12o"
  ht <- data.frame(`dbh mm` = c("120", "300"), `ht ft` = c("26.2", "49.2"),
    genus = c("Burkea", "Julbernardia"), sp = c("africana", "paniculata"), check.names = FALSE)
  write.csv(x, file.path(dir, "census.csv"), row.names = FALSE)
  write.table(ht, file.path(dir, "heights.csv"), sep = ";", dec = ",", row.names = FALSE)
  map <- rawExampleMap()
  map$tables$height <- list(columns = list(diam_cm = list(column = "dbh mm", units = "mm"),
    height_m = list(column = "ht ft", units = "ft"), taxon_genus = list(column = "genus"),
    taxon_species = list(column = "sp")))

  out <- NULL
  testServer(rawServer, args = list(onDone = function(res) out <<- res, onBack = function() NULL), {
    # The choices of the pages, set as the inputs of the pages set them
    session$setInputs(sep = "guess", dec = "guess", skip = 0, standing = FALSE,
      stem_files = data.frame(name = "census.csv", datapath = file.path(dir, "census.csv")),
      height_files = data.frame(name = "heights.csv", datapath = file.path(dir, "heights.csv")))
    for (t in c("stem", "height")) {
      for (v in names(raw_vars[[t]])) {
        m <- map$tables[[t]]$columns[[v]]
        col <- if (length(m$column) > 0) m$column else if (!isTRUE(raw_vars[[t]][[v]]$multi)) raw_none
        args <- list(col, if (is.null(m$value)) "" else m$value, m$units, m$format)
        names(args) <- paste(c("col", "val", "unit", "fmt"), t, v, sep = "_")
        do.call(session$setInputs, args[!vapply(args, is.null, logical(1))])
      }
    }
    rv$code$Status <- unlist(map$tables$stem$codes$Status$map)
    common <- map$plot$common
    names(common) <- paste0("pl_", names(common))
    do.call(session$setInputs, c(common, list(pl_len = 100, pl_wid = 100, pl_differ = FALSE)))
    session$setInputs(pl_meas_diam_min_cm = 5, pl_meas_pom_default_m = 1.3)
    session$flushReact()

    app <- fmtAll()
    expect_identical(nrow(app$stem), nrow(x))
    expect_equal(app$height$height_m, c(26.2, 49.2) * 0.3048)
    # The error in the raw table blocks "Use these tables"
    session$setInputs(use = 1)
    expect_null(out)
    expect_identical(sum(flags()$severity == "error"), 1L)

    # The tables, raw files, mapping and flags as the app writes them
    res <- writeAll(tempfile())
    code_map <- rawMapRead(file.path(res$source, "fmt_map.yaml"))
    code <- rawFmt(rawReadAll(code_map, res$source), code_map)
    for (i in c("stem", "plot", "taxon", "height", "problems", "source")) {
      expect_identical(code[[i]], app[[i]], info = i)
    }
    expect_identical(rawCheck(code, code_map$checks), flags())
    # And as the format step makes them from the raw data directory
    step <- appFmtRaw(res$source, tempfile())
    expect_setequal(names(step), names(res$tables))
    for (i in names(step)) {
      expect_identical(readLines(step[[i]]), readLines(res$tables[[i]]), info = i)
    }
    expect_identical(read.csv(file.path(res$source, "flags.csv"))$record_id[1], 3L)
  })
})

test_that("what the format step stops on is an error of the checks", {
  cols <- lapply(app_tables, function(i) read.csv(file.path("./templates", paste0(i$cols, ".csv"))))
  env <- new.env(parent = globalenv())
  for (i in names(app_tables)) {
    assign(app_tables[[i]]$cols, cols[[i]], envir = env)
  }
  x <- rawExample()
  dup <- data.frame(Plot = "P1", Tag = c("1", "2"), d = x$`DBH (mm)`[1:2], stringsAsFactors = FALSE)
  pt <- data.frame(plot_id = rep(c("P1", "P2"), each = 4), point_id = rep(1:4, 2),
    x_rel_m = rep(c(0, 0, 100, 100), 2), y_rel_m = rep(c(0, 100, 100, 0), 2),
    longitude = c(15.1, 15.1, 15.1009, 15.1009, 15.2, 15.2, 15.2009, 15.2009),
    latitude = c(-15.1, -15.0991, -15.0991, -15.1, -15.2, -15.1991, -15.1991, -15.2))
  map <- rawExampleMap()
  map$tables$stem_dup <- list(columns = list(plot_id = list(column = "Plot"),
    stem_id = list(column = "Tag"), diam_cm = list(column = "d", units = "mm")))
  # Does the format step accept the tables, and do the checks have an error?
  both <- function(x, dup) {
    fmt <- rawFmt(list(stem = x, stem_dup = dup), map)
    fmt$pt <- pt
    indir <- tempfile()
    outdir <- tempfile()
    dir.create(indir)
    dir.create(outdir)
    for (i in intersect(names(app_tables), names(fmt))) {
      write.csv(fmt[[i]], file.path(indir, app_tables[[i]]$file), row.names = FALSE, na = "")
    }
    step <- tryCatch({
      suppressWarnings(suppressMessages(appFmt(indir, outdir,
        list(site_id = "Site1", acquisition_id = "2024"), env)))
      "ok"
    }, error = function(e) conditionMessage(e))
    fl <- rawCheck(fmt, cols = cols)
    list(step = step, errors = unique(fl$check[fl$severity == "error"]))
  }
  r <- both(x, dup)
  expect_identical(r$step, "ok")
  expect_identical(r$errors, character(0))
  # A repeat measurement of a stem which the stem table doesn't have
  dup2 <- dup
  dup2$Tag[2] <- "999"
  r <- both(x, dup2)
  expect_match(r$step, "not in 'stem'")
  expect_identical(r$errors, "Stems which are not in the stem table")
  # A diameter and a height beyond the ranges of the template
  x2 <- x
  x2$`DBH (mm)`[4] <- "12000"
  x2$`Height (m)`[9] <- "120"
  r <- both(x2, dup)
  expect_match(r$step, "must be <= ")
  expect_setequal(r$errors, c("Diameters above 1000 cm", "Heights above 100 m"))
  # The same in the table of repeat measurements
  dup3 <- dup
  dup3$d[1] <- "12000"
  r <- both(x, dup3)
  expect_match(r$step, "stem_dup\\$diam_cm` must be <= 1000")
  expect_identical(r$errors, "Values outside the range which the pipeline accepts")
})

setwd(old_wd)
