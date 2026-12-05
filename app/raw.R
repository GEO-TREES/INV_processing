# Format raw tables into GEO-TREES tables, in the GEO-TREES Shiny app
# Used by the pages "Format raw data", see ./raw_ui.R

# Raw tables are tables in any layout, e.g. an export of a database or a
# spreadsheet of field data. A mapping says which column of a raw table
# holds each column of a GEO-TREES table, see ../templates/, in which units,
# and what the values of the code columns mean. `rawFmt()` applies a mapping
# to raw tables, and returns the GEO-TREES tables, which are then uploaded
# as tables in the GEO-TREES format are, see ./fmt.R. A mapping is a list,
# written to a text file, `fmt_map.yaml`, so that the same raw tables give
# the same GEO-TREES tables again without the app:
#   rawFmt(rawReadAll(map, dir), map)

# Nothing here changes a measurement, except to convert units and codes as
# the mapping says. Values which cannot be read are left empty, and listed
# in `problems`

#' GEO-TREES stem codes, in the order of ../templates/stem_codes.csv
#'
raw_codes <- c(A = "Alive", D = "Dead", S = "Standing", F = "Fallen",
  M = "Missing, not found", B = "Broken above the POM",
  T = "Broken below the POM", U = "Buttress, POM moved up",
  I = "Irregular where measured", H = "Hollow")

#' Units of measurements which can be converted, as factors to multiply by
#'
#' Circumferences are converted to diameters
#'
raw_units <- list(
  diam = c("cm" = 1, "mm" = 0.1, "m" = 100, "in" = 2.54,
    "circumference, cm" = 1 / pi, "circumference, mm" = 0.1 / pi),
  diam_min = c("cm" = 1, "mm" = 0.1),
  len = c("m" = 1, "cm" = 0.01, "mm" = 0.001, "ft" = 0.3048),
  wd = c("g cm-3" = 1, "kg m-3" = 0.001))

#' Date formats of raw tables
#'
#' Day and month are never guessed, because 03/04/2024 is a valid date both
#' ways
#'
raw_date_formats <- c(
  "YYYY-MM-DD" = "%Y-%m-%d", "YYYY-MM" = "ym", "YYYY" = "y",
  "Decimal year, e.g. 2024.45" = "dec",
  "DD/MM/YYYY" = "%d/%m/%Y", "MM/DD/YYYY" = "%m/%d/%Y",
  "YYYY/MM/DD" = "%Y/%m/%d", "DD-MM-YYYY" = "%d-%m-%Y",
  "MM-DD-YYYY" = "%m-%d-%Y", "DD.MM.YYYY" = "%d.%m.%Y",
  "DD/MM/YY" = "%d/%m/%y", "MM/DD/YY" = "%m/%d/%y",
  "Day number of a spreadsheet, e.g. 45000" = "excel")

#' Raw tables which can be formatted
#'
#' Named as the tables of `app_tables` in ./fmt.R which they are formatted
#' as. `label` is the name of the upload on the page, `name` the name of the
#' table in messages, and `help` is shown under the upload. Several files
#' can be stacked for tables with `multiple`
#'
raw_tables <- list(
  stem = list(label = "Raw stem table", name = "stem table", multiple = TRUE,
    help = paste("One row per stem measurement. Several files with the same columns,",
      "e.g. one per plot, can be chosen together, and are stacked.")),
  plot = list(label = "Raw plot table", name = "plot table",
    help = paste("One row per plot, with its length and width. Without it, plot",
      "dimensions are typed on the page Plots.")),
  pt = list(label = "Raw table of GNSS points of the plots", name = "table of GNSS points",
    help = paste("One row per GNSS point, e.g. the plot corners, with its position in the",
      "stem map and its longitude and latitude or UTM coordinates.")),
  height = list(label = "Raw table of height-diameter measurements",
    name = "table of height-diameter measurements", multiple = TRUE,
    help = "One row per tree with a diameter and a height, used to fit a local height-diameter model."),
  wd = list(label = "Raw table of wood density measurements",
    name = "table of wood density measurements",
    help = "One row per taxonomic name, with its wood density."),
  stem_dup = list(label = "Raw table of repeat diameter measurements",
    name = "table of repeat diameter measurements", multiple = TRUE,
    help = "One row per stem which was measured a second time, used to estimate diameter measurement error."),
  subplot = list(label = "Raw table of field subplot bounds", name = "table of field subplot bounds",
    help = "One row per field subplot, with the X and Y coordinates of its edges in the plot."))

#' Variables of each raw table which can be mapped
#'
#' One entry per variable: `label` is its name on the page, `need` whether
#' it must be mapped, `type` how its values are read ("text", "num", "date",
#' "code" or "lgl"), `units` the name of its units in `raw_units`, `multi`
#' whether several columns can be chosen, `const` whether a single value
#' can be typed in place of a column, and `guess` regular expressions which
#' match names of columns which hold it, tried in order, on names in lower
#' case with characters other than letters and digits removed. `help` is
#' shown under the input. Variables whose name is not a column of the
#' GEO-TREES table (`taxon_genus`, `census`, ...) are used to make other
#' columns, see `rawFmtStem()`
#'
raw_vars <- list(
  stem = list(
    site_id = list(label = "Site ID", need = TRUE, type = "text", const = TRUE,
      guess = c("^site(id|name|code)?$"),
      help = "The GEO-TREES site name, the same for every row. It is usually not a column of the table, and is typed."),
    acquisition_id = list(label = "Acquisition ID", need = FALSE, type = "text", const = TRUE,
      guess = c("^acquisition(id)?$"),
      help = "Commonly the census year, e.g. 2024, the same for every row. It can also be typed later, on the page Site and acquisition."),
    plot_id = list(label = "Plot", need = TRUE, type = "text", const = TRUE,
      guess = c("^plot(id|code|name|no|number)?$", "^plot", "^parcel", "^quadrat$"),
      help = "The plot of each stem. If the table holds one plot, its name can be typed instead."),
    stem_id = list(label = "Stem ID or tag", need = TRUE, type = "text",
      guess = c("^stemid$", "^stemtag$", "^tag(id|no|number)?$", "^treeid$", "^id$", "^tag", "^stem"),
      help = "Unique for each stem within a plot, normally the tag."),
    tree_id = list(label = "Tree ID", need = FALSE, type = "text",
      guess = c("^tree(id|tag)$", "^stemgroupid$", "^individual(id)?$"),
      help = "Shared by the stems of a multi-stemmed tree. Without it, each stem is a tree."),
    subplot_id = list(label = "Subplot", need = FALSE, type = "text",
      guess = c("^subplot(id|no|number)?$", "^quadrat(id|name)?$", "^sub"),
      help = "The field subplot or quadrat of each stem within its plot."),
    diam_cm = list(label = "Diameter", need = TRUE, type = "num", units = "diam",
      guess = c("^d(bh)?(cm|mm)?$", "^diam(eter)?(cm|mm)?$", "^dbh", "^diam", "^d4$", "^gbh", "^circ"),
      help = "Stem diameter, or circumference."),
    pom_m = list(label = "Point of measurement (POM)", need = FALSE, type = "num", units = "len",
      guess = c("^pom(m|cm|mm)?$", "^hom(m|cm)?$", "^pom", "^hom"),
      help = "The height on the stem at which the diameter was measured."),
    height_m = list(label = "Height", need = FALSE, type = "num", units = "len",
      guess = c("^h(eight)?(m)?$", "^(tree|total|stem)?height(m)?$", "^height", "^htot"),
      help = "Total height of the tree."),
    taxon_name = list(label = "Taxonomic name", need = FALSE, type = "text",
      guess = c("^taxon(name)?$", "^(scientific|species|latin)name$", "^recommendedspecies$",
        "^binomial$", "^latin$"),
      help = "The whole name in one column, e.g. Burkea africana. Or leave empty, and give the genus and species below."),
    taxon_genus = list(label = "Genus", need = FALSE, type = "text",
      guess = c("^genus(name)?$", "^genus"),
      help = "Used with the species epithet if there is no column with the whole name."),
    taxon_species = list(label = "Species epithet", need = FALSE, type = "text",
      guess = c("^(species)?epithet$", "^sp(ecies)?$", "^specificepithet$"),
      help = "E.g. africana. Pasted after the genus."),
    taxon_family = list(label = "Family", need = FALSE, type = "text",
      guess = c("^family(name)?$", "^family"),
      help = "Written to the taxonomy table, with the genus and species."),
    code = list(label = "Status and condition codes", need = FALSE, type = "code", multi = TRUE,
      guess = c("^(tree|stem)?(status|code|codes|flag|flags)$", "^alive$", "^dfstatus$", "^f[1-5]$"),
      help = "Every column which says whether a stem is alive, dead, fallen, broken, missing, etc. Their values are translated to GEO-TREES codes on the next page."),
    measurement_date = list(label = "Measurement date", need = FALSE, type = "date", const = TRUE,
      guess = c("^(measurement|census|exact|meas)?date$", "^date", "^censusdate$", "^year$"),
      help = "The date each stem was measured. If the table has no dates, one date for all stems can be typed instead, in the format chosen, e.g. 2024-06 with YYYY-MM."),
    x_rel_m = list(label = "X coordinate in the plot", need = FALSE, type = "num", units = "len",
      guess = c("^(g|p|plot|standardised)?x(rel)?(m)?$", "^xrelm$", "^(plot|g)x"),
      help = "Distance of the stem from the plot origin, along the X axis of the plot. Not a coordinate within a subplot, nor longitude."),
    y_rel_m = list(label = "Y coordinate in the plot", need = FALSE, type = "num", units = "len",
      guess = c("^(g|p|plot|standardised)?y(rel)?(m)?$", "^yrelm$", "^(plot|g)y"),
      help = "Distance of the stem from the plot origin, along the Y axis of the plot."),
    growth_form = list(label = "Growth form", need = FALSE, type = "text",
      guess = c("^growthform$", "^lifeform$", "^habit$"),
      help = "E.g. tree, palm, liana. Values are kept as they are."),
    notes = list(label = "Notes", need = FALSE, type = "text", multi = TRUE,
      guess = c("^(notes?|comments?|remarks?|observations?)$"),
      help = "Columns of free text, pasted together."),
    census = list(label = "Census", need = FALSE, type = "text",
      guess = c("^census(id|no|number)?$", "^plotcensusnumber$", "^censusno$"),
      help = "Only if the table holds more than one census of the same plots. One census is then kept.")),
  pt = list(
    plot_id = list(label = "Plot", need = TRUE, type = "text", const = TRUE,
      guess = c("^plot(id|code|name|no|number)?$", "^plot"),
      help = "The plot of each point. If the table holds one plot, its name can be typed instead."),
    point_id = list(label = "Point ID", need = TRUE, type = "text",
      guess = c("^(point|corner|pt)(id|name|no)?$", "^name$", "^id$", "^corner", "^point"),
      help = "Unique for each point within a plot, e.g. SW, NE."),
    x_rel_m = list(label = "X coordinate in the plot", need = TRUE, type = "num", units = "len",
      guess = c("^(p|plot)?x(rel)?(m)?$", "^xrelm$"),
      help = "Where the point is in the stem map, e.g. 0 and 100 for the corners of a 100 m plot."),
    y_rel_m = list(label = "Y coordinate in the plot", need = TRUE, type = "num", units = "len",
      guess = c("^(p|plot)?y(rel)?(m)?$", "^yrelm$"),
      help = "Where the point is in the stem map."),
    longitude = list(label = "Longitude", need = FALSE, type = "num",
      guess = c("^lon(g|gitude)?(dd|wgs84)?$", "^lon"),
      help = "WGS84 decimal degrees. Give longitude and latitude, or easting, northing and EPSG code."),
    latitude = list(label = "Latitude", need = FALSE, type = "num",
      guess = c("^lat(itude)?(dd|wgs84)?$", "^lat"),
      help = "WGS84 decimal degrees."),
    rover_easting_utm_m = list(label = "UTM easting", need = FALSE, type = "num",
      guess = c("^(utm)?east(ing)?(utm)?(m)?$", "^utmx$", "^easting"),
      help = "In metres."),
    rover_northing_utm_m = list(label = "UTM northing", need = FALSE, type = "num",
      guess = c("^(utm)?north(ing)?(utm)?(m)?$", "^utmy$", "^northing"),
      help = "In metres."),
    crs_epsg = list(label = "EPSG code of the UTM zone", need = FALSE, type = "num", const = TRUE,
      guess = c("^(crs)?epsg(code)?$"),
      help = "E.g. 32733 for UTM zone 33S. One code for all points can be typed instead."),
    corner = list(label = "Is the point a plot corner?", need = FALSE, type = "lgl",
      guess = c("^(is)?corner$"),
      help = "TRUE or FALSE. Without it, every point is a corner.")),
  plot = list(
    plot_id = list(label = "Plot", need = TRUE, type = "text",
      guess = c("^plot(id|code|name|no|number)?$", "^plot", "^(name|id|code)$"),
      help = "The names of the plots, as they are in the stem table."),
    plot_length_m = list(label = "Plot length", need = FALSE, type = "num", units = "len",
      guess = c("^(plot)?length(m)?$", "^maximumdimension(m)?$", "^(plot)?len(m)?$", "^dimx$", "^(plot)?length"),
      help = "Without it, plot dimensions are typed on the page Plots."),
    plot_width_m = list(label = "Plot width", need = FALSE, type = "num", units = "len",
      guess = c("^(plot)?width(m)?$", "^minimumdimension(m)?$", "^(plot)?wid(m)?$", "^dimy$", "^(plot)?width"),
      help = "Without it, plot dimensions are typed on the page Plots."),
    meas_diam_min_cm = list(label = "Minimum diameter of stems which were measured", need = FALSE,
      type = "num", units = "diam_min", const = TRUE,
      guess = c("^(meas)?(min|minimum)(dbh|diam|diameter)(cm|mm)?$", "^(dbh|diam)min(cm|mm)?$"),
      help = "A column if it differs between plots, or one value for all plots, in the units chosen. Without either, it is typed on the page Plots."),
    meas_pom_default_m = list(label = "Default point of measurement", need = FALSE,
      type = "num", units = "len", const = TRUE,
      guess = c("^(default)?pom(default)?(m|cm)?$"),
      help = "A column if it differs between plots, or one value for all plots, in the units chosen. Without either, it is typed on the page Plots.")),
  height = list(
    plot_id = list(label = "Plot", need = FALSE, type = "text", const = TRUE,
      guess = c("^plot(id|code|name|no|number)?$", "^plot"),
      help = "The plot of each tree, if height-diameter models are fitted for each plot."),
    diam_cm = list(label = "Diameter", need = TRUE, type = "num", units = "diam",
      guess = c("^d(bh)?(cm|mm)?$", "^diam(eter)?(cm|mm)?$", "^dbh", "^diam", "^gbh", "^circ"),
      help = "Stem diameter, or circumference."),
    height_m = list(label = "Height", need = TRUE, type = "num", units = "len",
      guess = c("^h(eight)?(m)?$", "^(tree|total|stem)?height(m)?$", "^height", "^htot"),
      help = "Total height of the tree."),
    taxon_name = list(label = "Taxonomic name", need = FALSE, type = "text",
      guess = c("^taxon(name)?$", "^(scientific|species|latin)name$", "^binomial$", "^latin$"),
      help = "The whole name in one column. Or leave empty, and give the genus and species below."),
    taxon_genus = list(label = "Genus", need = FALSE, type = "text",
      guess = c("^genus(name)?$", "^genus"),
      help = "Used with the species epithet if there is no column with the whole name."),
    taxon_species = list(label = "Species epithet", need = FALSE, type = "text",
      guess = c("^(species)?epithet$", "^sp(ecies)?$", "^specificepithet$"),
      help = "E.g. africana. Pasted after the genus.")),
  wd = list(
    taxon_name = list(label = "Taxonomic name", need = FALSE, type = "text",
      guess = c("^taxon(name)?$", "^(scientific|species|latin)name$", "^binomial$", "^latin$"),
      help = "The whole name in one column, as it is in the stem table. Or leave empty, and give the genus and species below."),
    taxon_genus = list(label = "Genus", need = FALSE, type = "text",
      guess = c("^genus(name)?$", "^genus"),
      help = "Used with the species epithet if there is no column with the whole name."),
    taxon_species = list(label = "Species epithet", need = FALSE, type = "text",
      guess = c("^(species)?epithet$", "^sp(ecies)?$", "^specificepithet$"),
      help = "E.g. africana. Pasted after the genus."),
    wood_density_gcm3 = list(label = "Wood density", need = TRUE, type = "num", units = "wd",
      guess = c("^(wd|wsg|wooddensity|density)(gcm3|kgm3|mean)?$", "^wd", "^wooddens", "^wsg"),
      help = "Mean wood density of the name: oven-dry mass over green volume."),
    wood_density_sd_gcm3 = list(label = "Standard deviation of wood density", need = FALSE,
      type = "num", units = "wd",
      guess = c("^(wd|wsg|wooddensity|density)sd(gcm3|kgm3)?$", "^sd(wd|wsg)?$"),
      help = "Among the samples of the name."),
    wood_density_n = list(label = "Number of samples", need = FALSE, type = "num",
      guess = c("^(wd|wsg|wooddensity)?n(samples?)?$", "^samples$"),
      help = "The number of wood samples of the name.")),
  stem_dup = list(
    plot_id = list(label = "Plot", need = TRUE, type = "text", const = TRUE,
      guess = c("^plot(id|code|name|no|number)?$", "^plot"),
      help = "The plot of each stem. If the table holds one plot, its name can be typed instead."),
    stem_id = list(label = "Stem ID or tag", need = TRUE, type = "text",
      guess = c("^stemid$", "^stemtag$", "^tag(id|no|number)?$", "^treeid$", "^id$", "^tag", "^stem"),
      help = "As it is in the stem table, to match the two measurements of each stem."),
    diam_cm = list(label = "Diameter", need = TRUE, type = "num", units = "diam",
      guess = c("^d(bh)?(cm|mm)?$", "^diam(eter)?(cm|mm)?$", "^dbh", "^diam", "^gbh", "^circ"),
      help = "The repeat measurement of stem diameter, or circumference."),
    pom_m = list(label = "Point of measurement (POM)", need = FALSE, type = "num", units = "len",
      guess = c("^pom(m|cm|mm)?$", "^hom(m|cm)?$", "^pom", "^hom"),
      help = "The height on the stem at which the diameter was measured."),
    measurement_date = list(label = "Measurement date", need = FALSE, type = "date", const = TRUE,
      guess = c("^(measurement|census|exact|meas)?date$", "^date"),
      help = "The date of the repeat measurement. One date for all stems can be typed instead, in the format chosen."),
    team = list(label = "Team", need = FALSE, type = "text",
      guess = c("^(field)?(team|crew|observer|recorder)(id|name)?$"),
      help = "Who made the repeat measurement."),
    notes = list(label = "Notes", need = FALSE, type = "text", multi = TRUE,
      guess = c("^(notes?|comments?|remarks?|observations?)$"),
      help = "Columns of free text, pasted together.")),
  subplot = list(
    plot_id = list(label = "Plot", need = TRUE, type = "text", const = TRUE,
      guess = c("^plot(id|code|name|no|number)?$", "^plot"),
      help = "The plot of each subplot. If the table holds one plot, its name can be typed instead."),
    subplot_id = list(label = "Subplot", need = TRUE, type = "text",
      guess = c("^subplot(id|no|number|name)?$", "^quad(rat)?(id|name)?$", "^sub", "^quad"),
      help = "As it is in the stem table."),
    x_rel_min_m = list(label = "Lowest X coordinate of the subplot", need = TRUE, type = "num",
      units = "len", guess = c("^x(rel)?min(m)?$", "^(min|start|west)x$", "^x(0|1|start|lo|low)$"),
      help = "In the coordinates of the plot, as the X coordinates of stems."),
    x_rel_max_m = list(label = "Highest X coordinate of the subplot", need = TRUE, type = "num",
      units = "len", guess = c("^x(rel)?max(m)?$", "^(max|end|east)x$", "^x(2|end|hi|high)$"),
      help = "In the coordinates of the plot."),
    y_rel_min_m = list(label = "Lowest Y coordinate of the subplot", need = TRUE, type = "num",
      units = "len", guess = c("^y(rel)?min(m)?$", "^(min|start|south)y$", "^y(0|1|start|lo|low)$"),
      help = "In the coordinates of the plot."),
    y_rel_max_m = list(label = "Highest Y coordinate of the subplot", need = TRUE, type = "num",
      units = "len", guess = c("^y(rel)?max(m)?$", "^(max|end|north)y$", "^y(2|end|hi|high)$"),
      help = "In the coordinates of the plot.")))

#' Values of the plot table which are typed on the page "Plots"
#'
#' The same for all plots, except the dimensions. `type` is "num", "lgl",
#' "lgl_na" for questions where "not present" is an answer, or "text"
#'
raw_plot_vars <- list(
  plot_planar = list(label = "Plot projection", type = "lgl"),
  meas_diam_min_cm = list(label = "Minimum diameter of stems which were measured (cm)", type = "num"),
  meas_pom_default_m = list(label = "Default point of measurement (m)", type = "num"),
  meas_tree_stem = list(label = "Was every stem of a multi-stemmed tree measured?", type = "lgl"),
  meas_tree_group = list(label = "Can stems be grouped into trees?", type = "lgl"),
  meas_dead = list(label = "Were dead stems measured?", type = "lgl"),
  meas_fallen = list(label = "Were fallen stems measured?", type = "lgl"),
  meas_liana = list(label = "Were lianas measured?", type = "lgl_na"),
  meas_palm = list(label = "Were palms measured?", type = "lgl_na"),
  meas_bamboo = list(label = "Were woody bamboos measured?", type = "lgl_na"),
  meas_plot_loc = list(label = "How were the plot corners geo-located?", type = "text"),
  meas_stem_loc = list(label = "How were stems mapped within the plot?", type = "text"))

#' Guess how a delimited text file is written
#'
#' @param file path of the file
#' @param n number of lines read
#'
#' @return list with `sep`, the separator which splits the first lines into
#'     the same number of fields, more than one, and `dec`, "," if
#'     the separator is ";" and fields look like numbers with a decimal
#'     comma, otherwise "."
#'
rawGuessRead <- function(file, n = 20) {
  l <- readLines(file, n = n, warn = FALSE, encoding = "UTF-8")
  l <- l[nzchar(trimws(l))]
  n_field <- lapply(c(",", ";", "\t", "|"), function(s) {
    lengths(lapply(l, function(i) scan(text = i, what = "", sep = s, quiet = TRUE,
      quote = "\"", strip.white = TRUE, fill = TRUE)))
  })
  names(n_field) <- c(",", ";", "\t", "|")
  # The separator which gives the most fields, the same number on each line
  same <- vapply(n_field, function(i) length(i) > 0 && all(i == i[1]) && i[1] > 1, logical(1))
  sep <- if (any(same)) {
    names(which.max(vapply(n_field[same], `[`, numeric(1), 1)))
  } else {
    names(which.max(vapply(n_field, function(i) if (length(i) > 0) stats::median(i) else 0,
      numeric(1))))
  }
  dec <- "."
  if (sep != "," && length(l) > 1) {
    f <- gsub("\"", "", unlist(strsplit(l[-1], sep, fixed = TRUE)))
    if (sum(grepl("^-?\\d+,\\d+$", trimws(f))) > sum(grepl("^-?\\d+\\.\\d+$", trimws(f)))) {
      dec <- ","
    }
  }
  list(sep = sep, dec = dec)
}

#' Read a raw table as text
#'
#' @param file path of a delimited text file
#' @param sep separator, or NULL to guess it, see `rawGuessRead()`
#' @param dec decimal mark, or NULL to guess it
#' @param skip number of lines before the line of column names
#'
#' @return data frame of character columns, with the values as they are in
#'     the file, without spaces around them, and empty values as NA.
#'     Attribute "read" is a list of `sep`, `dec` and `skip`. Columns
#'     without a name are named `column_<n>`. Stops if the file cannot be
#'     read, or has one column
#'
rawRead <- function(file, sep = NULL, dec = NULL, skip = 0) {
  g <- if (is.null(sep) || is.null(dec)) rawGuessRead(file, n = 20 + skip) else NULL
  sep <- if (is.null(sep)) g$sep else sep
  dec <- if (is.null(dec)) g$dec else dec
  x <- tryCatch(
    utils::read.table(file, sep = sep, header = TRUE, colClasses = "character",
      check.names = FALSE, quote = "\"", comment.char = "", fill = TRUE,
      skip = skip, na.strings = character(0), fileEncoding = "UTF-8-BOM",
      strip.white = TRUE),
    error = function(e) {
      stop("Could not read ", basename(file), ": ", conditionMessage(e), call. = FALSE)
    })
  if (ncol(x) < 2) {
    stop(basename(file), " was read as one column. Check the separator.", call. = FALSE)
  }
  empty <- is.na(names(x)) | !nzchar(trimws(names(x)))
  names(x)[empty] <- paste0("column_", which(empty))
  names(x) <- make.unique(trimws(names(x)), sep = "_")
  x[] <- lapply(x, function(i) {
    i <- trimws(i)
    i[i %in% c("", "NA", "N/A", "na", "NULL", "null")] <- NA_character_
    i
  })
  # Rows without any value, e.g. at the end of a spreadsheet
  x <- x[rowSums(!is.na(x)) > 0, , drop = FALSE]
  rownames(x) <- NULL
  attr(x, "read") <- list(sep = sep, dec = dec, skip = skip)
  x
}

#' Stack raw tables with the same columns
#'
#' @param x list of data frames, from `rawRead()`, named by their file
#'
#' @return data frame with the rows of all tables, and columns `.file`, the
#'     name of the table of each row, and `.row`, its row in that table,
#'     where the first row of values is 1. Stops if the tables don't have
#'     the same columns
#'
rawStack <- function(x) {
  cols <- names(x[[1]])
  for (i in seq_along(x)) {
    if (!setequal(names(x[[i]]), cols)) {
      d <- union(setdiff(names(x[[i]]), cols), setdiff(cols, names(x[[i]])))
      stop("Files can only be stacked if they have the same columns. ", names(x)[i],
        " and ", names(x)[1], " differ in: ", paste(d, collapse = ", "), call. = FALSE)
    }
  }
  out <- do.call(rbind, lapply(seq_along(x), function(i) {
    y <- x[[i]][, cols, drop = FALSE]
    y$.file <- rep(names(x)[i], nrow(y))
    y$.row <- seq_len(nrow(y))
    y
  }))
  rownames(out) <- NULL
  attr(out, "read") <- attr(x[[1]], "read")
  out
}

#' Guess which column of a raw table holds each variable
#'
#' @param cols names of the columns of the raw table
#' @param table name of the table in `raw_vars`
#'
#' @return named list, one entry per variable of the table, of the names of
#'     the columns guessed, `character(0)` without a guess. A variable
#'     takes the columns matched by the first of its patterns which matches
#'     any column: all of them if several columns can be chosen, the
#'     column if there is one, and none if there are several, so that
#'     nothing is guessed between two columns. A column is given to one
#'     variable only, the first in the order of `raw_vars`
#'
rawGuess <- function(cols, table = "stem") {
  key <- gsub("[^a-z0-9]", "", tolower(cols))
  used <- character(0)
  out <- lapply(raw_vars[[table]], function(v) {
    for (p in v$guess) {
      hit <- setdiff(cols[grepl(p, key)], used)
      if (length(hit) == 0) {
        next
      }
      if (!isTRUE(v$multi) && length(hit) > 1) {
        return(character(0))
      }
      used <<- c(used, hit)
      return(hit)
    }
    character(0)
  })
  # A column "species" without a column of genera holds whole names
  if (length(out$taxon_species) > 0 &&
    length(out$taxon_genus) == 0 && length(out$taxon_name) == 0) {
    out$taxon_name <- out$taxon_species
    out$taxon_species <- character(0)
  }
  out
}

#' Read numbers written as text
#'
#' @param x character vector
#' @param dec decimal mark
#'
#' @return numeric vector, NA where a value is not a number. With a decimal
#'     comma, points are read as marks of thousands, and the reverse
#'
rawNum <- function(x, dec = ".") {
  x <- gsub("\\s", "", as.character(x))
  x <- if (dec == ",") gsub(",", ".", gsub(".", "", x, fixed = TRUE), fixed = TRUE) else
    gsub(",", "", x, fixed = TRUE)
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

#' Read dates of a raw table
#'
#' @param x character vector
#' @param format one of `raw_date_formats`
#'
#' @return character vector of dates as the stem table of the GEO-TREES
#'     format accepts them, see `appFmtTable()` in ./fmt.R: YYYY-MM-DD,
#'     YYYY-MM, YYYY, or a decimal year with three decimal places. NA where
#'     a value is not a date in this format
#'
rawDate <- function(x, format = "%Y-%m-%d") {
  x <- trimws(as.character(x))
  if (format == "ym") {
    return(ifelse(grepl("^\\d{4}-(0[1-9]|1[0-2])$", x), x, NA_character_))
  }
  if (format == "y") {
    return(ifelse(grepl("^\\d{4}$", x), x, NA_character_))
  }
  if (format == "dec") {
    # A whole number is written with decimal places, so that it is not
    # read as a year
    ok <- grepl("^\\d{4}(\\.\\d+)?$", x)
    return(ifelse(ok, sprintf("%.3f", suppressWarnings(as.numeric(ifelse(ok, x, NA)))),
      NA_character_))
  }
  d <- if (format == "excel") {
    n <- suppressWarnings(as.numeric(x))
    n[!is.na(n) & (n < 1 | n > 80000)] <- NA
    as.Date(floor(n), origin = "1899-12-30")
  } else {
    # Dates with a time after them, e.g. 01/06/2024 10:30
    as.Date(sub("[ T]\\d{1,2}:\\d{2}.*$", "", x), format = format)
  }
  out <- format(d, "%Y-%m-%d")
  # Years of two digits are read as years 0 to 99 by some formats
  out[!is.na(d) & as.integer(format(d, "%Y")) < 1000] <- NA_character_
  if (format == "%Y-%m-%d") {
    out[!grepl("^\\d{4}-\\d{2}-\\d{2}", x)] <- NA_character_
  }
  out
}

#' Guess the format of dates which are written year first
#'
#' @param x character vector
#'
#' @return one of `raw_date_formats`, if every value is a date in that
#'     format: YYYY-MM-DD, YYYY-MM, YYYY or a decimal year. NULL otherwise,
#'     e.g. for dates with slashes, where day and month cannot be told apart
#'
rawDateGuess <- function(x) {
  x <- trimws(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) {
    return(NULL)
  }
  for (f in c("%Y-%m-%d", "ym", "y")) {
    if (!anyNA(rawDate(x, f))) {
      return(f)
    }
  }
  if (all(grepl("^\\d{4}\\.\\d+$", x))) "dec" else NULL
}

#' Read TRUE and FALSE written as text
#'
#' @param x character vector
#'
#' @return logical vector, NA where a value is neither
#'
rawLgl <- function(x) {
  x <- toupper(trimws(as.character(x)))
  out <- rep(NA, length(x))
  out[x %in% c("TRUE", "T", "YES", "Y", "1")] <- TRUE
  out[x %in% c("FALSE", "F", "NO", "N", "0")] <- FALSE
  out
}

#' Split the values of a code column into flags
#'
#' @param x character vector, the values of a code column
#' @param split "cell" if each value is one flag, "char" if each character
#'     is a flag, or the character which separates flags, e.g. ";".
#'
#' @return list of character vectors, the flags of each value, without
#'     spaces around them. Empty values have no flags
#'
rawFlags <- function(x, split = "cell") {
  x <- ifelse(is.na(x), "", trimws(as.character(x)))
  f <- if (split == "cell") {
    as.list(x)
  } else if (split == "char") {
    strsplit(gsub("\\s", "", x), "")
  } else {
    strsplit(x, split, fixed = TRUE)
  }
  lapply(f, function(i) {
    i <- trimws(i)
    i[nzchar(i)]
  })
}

#' Values of a code column, with their number of rows
#'
#' @param x character vector, the values of a code column
#' @param split see `rawFlags()`
#'
#' @return data frame with `value` and `n`, the number of rows with the
#'     flag, most frequent first
#'
rawFlagCount <- function(x, split = "cell") {
  f <- unlist(lapply(rawFlags(x, split), unique))
  if (length(f) == 0) {
    return(data.frame(value = character(0), n = integer(0)))
  }
  n <- sort(table(f), decreasing = TRUE)
  data.frame(value = names(n), n = as.integer(n), stringsAsFactors = FALSE)
}

#' Join GEO-TREES stem codes into a valid `code` value
#'
#' The rules of `codeCombine()` in ../func.R, which the format scripts in
#' ../network_conv/ use, see ../tests/test_raw.R
#'
#' @param x list of character vectors of codes, e.g. `c("A", "BS")`
#' @param standing logical, add "S" (standing) to rows which are not "F"
#'     (fallen) or "M" (missing), and have another code
#'
#' @return character vector, each code once, in the order of `raw_codes`.
#'     "F" replaces "S", "T" replaces "B", and "M" removes all codes except
#'     "A" and "D". NA without a code
#'
rawCodeJoin <- function(x, standing = FALSE) {
  out <- vapply(x, function(i) {
    y <- unique(unlist(strsplit(as.character(i[!is.na(i)]), "")))
    if ("F" %in% y) y <- setdiff(y, "S")
    if ("T" %in% y) y <- setdiff(y, "B")
    if ("M" %in% y) y <- intersect(y, c("A", "D", "M"))
    if (standing && length(y) > 0 && !any(c("F", "M") %in% y)) y <- c(y, "S")
    paste(names(raw_codes)[names(raw_codes) %in% y], collapse = "")
  }, character(1))
  out[out == ""] <- NA_character_
  out
}

#' Translate the code columns of a raw table to GEO-TREES stem codes
#'
#' @param x data frame, the raw table
#' @param codes list, one entry per code column, named by the column, with
#'     `split`, see `rawFlags()`, and `map`, a named list or vector: names
#'     are the values of the column, and values the GEO-TREES codes they
#'     mean, e.g. `list(alive = "AS", "dead standing" = "DS", leaning = "")`.
#'     Values which are not in `map`, or are mapped to "", give no code
#' @param standing see `rawCodeJoin()`
#'
#' @return character vector of `code`, one value per row of `x`. Attribute
#'     "unmapped" is a data frame of the values without an entry in `map`:
#'     `column`, `value` and `n`
#'
rawCode <- function(x, codes, standing = FALSE) {
  if (length(codes) == 0) {
    return(structure(rep(NA_character_, nrow(x)),
      unmapped = data.frame(column = character(0), value = character(0), n = integer(0))))
  }
  unmapped <- list()
  for (col in names(codes)) {
    split <- if (is.null(codes[[col]]$split)) "cell" else codes[[col]]$split
    n <- rawFlagCount(x[[col]], split)
    miss <- setdiff(n$value, names(unlist(codes[[col]]$map)))
    if (length(miss) > 0) {
      unmapped[[col]] <- data.frame(column = col, value = miss,
        n = n$n[match(miss, n$value)], stringsAsFactors = FALSE)
    }
  }
  # Each combination of values of the code columns is translated once
  key <- do.call(paste, c(lapply(x[names(codes)], function(i) ifelse(is.na(i), "", i)),
    sep = "\r"))
  first <- which(!duplicated(key))
  per_col <- lapply(names(codes), function(col) {
    map <- unlist(codes[[col]]$map)
    split <- if (is.null(codes[[col]]$split)) "cell" else codes[[col]]$split
    lapply(rawFlags(x[[col]][first], split), function(i) unname(map[i[i %in% names(map)]]))
  })
  joined <- lapply(seq_along(first), function(i) unlist(lapply(per_col, `[[`, i)))
  out <- rawCodeJoin(joined, standing)[match(key, key[first])]
  attr(out, "unmapped") <- if (length(unmapped) > 0) do.call(rbind, unname(unmapped)) else
    data.frame(column = character(0), value = character(0), n = integer(0))
  out
}

#' Guess the GEO-TREES codes of the values of a code column
#'
#' Only whole words whose meaning is not in doubt are guessed. Letters and
#' numbers, e.g. "A" or "1", mean different things in different networks,
#' and are left for the user
#'
#' @param value character vector of values
#'
#' @return character vector of GEO-TREES codes, "" without a guess
#'
rawCodeGuess <- function(value) {
  key <- gsub("[^a-z]", "", tolower(value))
  words <- c(alive = "A", live = "A", living = "A", dead = "D", died = "D",
    standing = "S", fallen = "F", missing = "M", notfound = "M",
    broken = "", hollow = "H", buttress = "U", buttressed = "U",
    irregular = "I", deadstanding = "DS", standingdead = "DS",
    deadfallen = "DF", fallendead = "DF")
  out <- unname(words[key])
  out[is.na(out)] <- ""
  out
}

#' Check a mapping against a raw table
#'
#' @param map mapping of one table, see `rawFmtStem()`
#' @param cols names of the columns of the raw table
#' @param table name of the table in `raw_vars`
#'
#' @return character vector of messages, one per problem, with the names
#'     of the inputs on the page. Empty if the mapping can be applied
#'
rawMapCheck <- function(map, cols, table = "stem") {
  vars <- raw_vars[[table]]
  msg <- character(0)
  has <- function(v) {
    m <- map$columns[[v]]
    length(m$column) > 0 || (!is.null(m$value) && nzchar(trimws(m$value)))
  }
  for (v in names(vars)) {
    m <- map$columns[[v]]
    gone <- setdiff(m$column, cols)
    if (length(gone) > 0) {
      msg <- c(msg, paste0(vars[[v]]$label, ": the table has no column ",
        paste(gone, collapse = ", "), "."))
    }
    if (vars[[v]]$need && !has(v)) {
      msg <- c(msg, paste0(vars[[v]]$label, " is needed: choose its column",
        if (isTRUE(vars[[v]]$const)) ", or type a value", "."))
    }
  }
  if ("taxon_species" %in% names(vars) && has("taxon_species") && !has("taxon_genus") &&
    !has("taxon_name")) {
    msg <- c(msg, "Species epithet: choose the column of Genus too, or of Taxonomic name.")
  }
  if (table == "stem" && has("census") &&
    (is.null(map$census_keep) || !nzchar(map$census_keep))) {
    msg <- c(msg, "Census: choose the census to keep.")
  }
  if (table == "wd" && !has("taxon_name") && !has("taxon_genus")) {
    msg <- c(msg, "Taxonomic name is needed: choose its column, or the column of Genus.")
  }
  if (table == "plot" && length(rawPlotCols(map)) == 0) {
    msg <- c(msg, paste("Choose the column of Plot length and Plot width, or remove the",
      "raw plot table and type the dimensions on the page Plots."))
  }
  if (table == "pt") {
    lonlat <- has("longitude") && has("latitude")
    utm <- has("rover_easting_utm_m") && has("rover_northing_utm_m") && has("crs_epsg")
    if (!lonlat && !utm) {
      msg <- c(msg, paste("Choose the columns of Longitude and Latitude, or of UTM easting,",
        "UTM northing and EPSG code of the UTM zone."))
    }
  }
  # A column used for two variables is nearly always a mistake
  used <- unlist(lapply(names(vars), function(v) {
    setNames(rep(vars[[v]]$label, length(map$columns[[v]]$column)), map$columns[[v]]$column)
  }))
  dup <- unique(names(used)[duplicated(names(used))])
  for (d in dup) {
    msg <- c(msg, paste0("Column ", d, " is chosen for more than one variable: ",
      paste(used[names(used) == d], collapse = ", "), "."))
  }
  msg
}

#' Values of one variable of a raw table
#'
#' @param x data frame, the raw table
#' @param m mapping of the variable: `column`, or `value`, a single value
#'     for all rows, and `units` or `format`
#' @param v the variable, an entry of `raw_vars`
#' @param dec decimal mark of the table
#'
#' @return list with `value`, a vector with one value per row of `x`,
#'     converted to the type and units of the GEO-TREES column, and `bad`,
#'     a logical vector, TRUE where a value of the raw table could not be
#'     read, and is NA in `value`. NULL if the variable is not mapped
#'
rawVar <- function(x, m, v, dec = ".") {
  n <- nrow(x)
  if (length(m$column) > 0) {
    raw <- if (length(m$column) == 1) {
      x[[m$column]]
    } else {
      # Several columns are pasted, e.g. columns of notes
      apply(x[, m$column, drop = FALSE], 1, function(i) {
        i <- i[!is.na(i)]
        if (length(i) == 0) NA_character_ else paste(i, collapse = "; ")
      })
    }
  } else if (!is.null(m$value) && nzchar(trimws(m$value))) {
    raw <- rep(trimws(as.character(m$value)), n)
  } else {
    return(NULL)
  }
  val <- switch(v$type,
    num = {
      f <- if (is.null(v$units) || is.null(m$units)) 1 else raw_units[[v$units]][[m$units]]
      rawNum(raw, dec) * f
    },
    date = rawDate(raw, if (is.null(m$format)) "%Y-%m-%d" else m$format),
    lgl = rawLgl(raw),
    raw)
  list(value = val, bad = !is.na(raw) & is.na(val))
}

#' Format a raw stem table as a GEO-TREES stem table
#'
#' @param x data frame, the raw stem table, from `rawRead()` or
#'     `rawStack()`
#' @param map mapping of the table, a list:
#'     * `columns` - one entry per variable of `raw_vars$stem` which is
#'       mapped, with `column`, the names of its columns in `x`, or `value`,
#'       a single value for all rows, and `units`, a name in `raw_units`,
#'       or `format`, one of `raw_date_formats`
#'     * `codes` and `standing` - how the code columns are translated, see
#'       `rawCode()`
#'     * `census_keep` - the value of the census column of the rows which
#'       are kept, if a census column is mapped
#'
#' @return list with:
#'     * `stem` - data frame with the columns of the GEO-TREES stem table
#'       which could be filled, and `record_id`, the row number. Other
#'       columns are added, empty, by `appFmtTable()` in ./fmt.R
#'     * `taxon` - taxonomy table, with a row per taxonomic name, if the
#'       genus or the family were mapped, otherwise NULL
#'     * `source` - data frame with a row per row of `stem`: `record_id`,
#'       and `file` and `row`, where the record is in the raw tables
#'     * `problems` - data frame of values which could not be read, and
#'       are empty in `stem`: `record_id`, `column`, the name of the
#'       GEO-TREES column, `raw_column`, `value` and `message`
#'     * `unmapped` - values of code columns without a translation, see
#'       `rawCode()`
#'     * `dropped` - number of rows of other censuses which were not kept
#'
rawFmtStem <- function(x, map) {
  vars <- raw_vars$stem
  dec <- if (is.null(attr(x, "read")$dec)) "." else attr(x, "read")$dec
  if (is.null(x$.file)) {
    x$.file <- rep(NA_character_, nrow(x))
    x$.row <- seq_len(nrow(x))
  }

  # One census is kept
  dropped <- 0
  cen <- map$columns$census$column
  if (length(cen) > 0) {
    keep <- !is.na(x[[cen]]) & x[[cen]] == as.character(map$census_keep)
    dropped <- sum(!keep)
    x <- x[keep, , drop = FALSE]
  }

  n <- nrow(x)
  out <- data.frame(record_id = seq_len(n))
  problems <- list()
  for (v in setdiff(names(vars), c("code", "census"))) {
    m <- map$columns[[v]]
    r <- rawVar(x, m, vars[[v]], dec)
    if (is.null(r)) {
      next
    }
    out[[v]] <- r$value
    if (any(r$bad)) {
      what <- c(num = "is not a number", date = "is not a date in the format chosen",
        lgl = "is not TRUE or FALSE")[[vars[[v]]$type]]
      problems[[v]] <- data.frame(record_id = out$record_id[r$bad], column = v,
        raw_column = paste(m$column, collapse = ", "),
        value = if (length(m$column) == 1) x[[m$column]][r$bad] else m$value,
        message = paste(vars[[v]]$label, what), stringsAsFactors = FALSE)
    }
  }

  # Taxonomic names from the genus and species, if there is no column of
  # whole names
  taxon <- NULL
  if (is.null(out$taxon_name) && !is.null(out$taxon_genus)) {
    sp <- if (is.null(out$taxon_species)) rep(NA_character_, n) else out$taxon_species
    out$taxon_name <- ifelse(is.na(out$taxon_genus), NA_character_,
      ifelse(is.na(sp), out$taxon_genus, paste(out$taxon_genus, sp)))
  }
  if (!is.null(out$taxon_name) &&
    (!is.null(out$taxon_genus) || !is.null(out$taxon_family))) {
    tx <- c("taxon_name", "taxon_family", "taxon_genus", "taxon_species")
    taxon <- out[!is.na(out$taxon_name), intersect(tx, names(out)), drop = FALSE]
    # A name with two families or genera keeps the most frequent
    key <- do.call(paste, c(taxon, sep = "\r"))
    taxon <- taxon[order(-as.integer(table(key)[key])), , drop = FALSE]
    taxon <- taxon[!duplicated(taxon$taxon_name), , drop = FALSE]
    taxon <- taxon[order(taxon$taxon_name), , drop = FALSE]
    rownames(taxon) <- NULL
  }
  out[c("taxon_genus", "taxon_species", "taxon_family")] <- NULL

  # Stem codes
  code_cols <- map$columns$code$column
  code <- rawCode(x, map$codes[intersect(code_cols, names(map$codes))], isTRUE(map$standing))
  out$code <- as.vector(code)

  # Columns in the order of the template, as far as they are filled
  ord <- c("record_id", "site_id", "acquisition_id", "plot_id", "subplot_id", "tree_id", "stem_id",
    "measurement_date", "taxon_name", "x_rel_m", "y_rel_m", "diam_cm", "pom_m",
    "height_m", "code", "growth_form", "notes")
  out <- out[, intersect(ord, names(out)), drop = FALSE]
  # Needed by `appFmtTable()`, empty if they are not mapped
  if (is.null(out$taxon_name)) {
    out$taxon_name <- rep(NA_character_, n)
  }

  list(stem = out, taxon = taxon,
    source = data.frame(record_id = out$record_id, file = x$.file, row = x$.row,
      stringsAsFactors = FALSE),
    problems = if (length(problems) > 0) do.call(rbind, unname(problems)) else
      data.frame(record_id = integer(0), column = character(0),
        raw_column = character(0), value = character(0), message = character(0)),
    unmapped = attr(code, "unmapped"), dropped = dropped)
}

#' Format a raw table, other than the stem table, as a GEO-TREES table
#'
#' @param x data frame, the raw table, from `rawRead()`
#' @param map mapping of the table, with `columns`, see `rawFmtStem()`
#' @param table name of the table in `raw_vars`
#'
#' @return list with `table`, a data frame with the columns which could be
#'     filled, as `appFmtTable()` in ./fmt.R reads them, and `problems`,
#'     see `rawFmtStem()`, with the row of the raw table as `record_id`.
#'     GNSS points have longitude and latitude, or UTM coordinates and
#'     their EPSG code. Taxonomic names are made from the genus and species
#'     if there is no column of whole names
#'
rawFmtTable <- function(x, map, table) {
  vars <- raw_vars[[table]]
  dec <- if (is.null(attr(x, "read")$dec)) "." else attr(x, "read")$dec
  out <- data.frame(row = seq_len(nrow(x)))
  problems <- list()
  for (v in names(vars)) {
    m <- map$columns[[v]]
    r <- rawVar(x, m, vars[[v]], dec)
    if (is.null(r)) {
      next
    }
    out[[v]] <- r$value
    if (any(r$bad)) {
      what <- c(num = "is not a number", date = "is not a date in the format chosen",
        lgl = "is not TRUE or FALSE")[[vars[[v]]$type]]
      problems[[v]] <- data.frame(record_id = out$row[r$bad], column = v,
        raw_column = paste(m$column, collapse = ", "),
        value = if (length(m$column) == 1) x[[m$column]][r$bad] else m$value,
        message = paste(vars[[v]]$label, what), stringsAsFactors = FALSE)
    }
  }
  out$row <- NULL
  if (table == "pt") {
    # Either longitude and latitude, or UTM coordinates
    if (all(c("longitude", "latitude") %in% names(out))) {
      out[c("rover_easting_utm_m", "rover_northing_utm_m", "crs_epsg")] <- NULL
    } else {
      out[c("longitude", "latitude")] <- NULL
      if (!is.null(out$crs_epsg)) {
        out$crs_epsg <- as.integer(out$crs_epsg)
      }
    }
  }
  if ("taxon_genus" %in% names(vars)) {
    if (is.null(out$taxon_name) && !is.null(out$taxon_genus)) {
      sp <- if (is.null(out$taxon_species)) rep(NA_character_, nrow(out)) else out$taxon_species
      out$taxon_name <- ifelse(is.na(out$taxon_genus), NA_character_,
        ifelse(is.na(sp), out$taxon_genus, paste(out$taxon_genus, sp)))
      out <- out[, c("taxon_name", setdiff(names(out), "taxon_name")), drop = FALSE]
    }
    out[c("taxon_genus", "taxon_species")] <- NULL
  }
  if (!is.null(out$wood_density_n)) {
    out$wood_density_n <- as.integer(round(out$wood_density_n))
  }
  list(table = out,
    problems = if (length(problems) > 0) do.call(rbind, unname(problems)) else
      data.frame(record_id = integer(0), column = character(0),
        raw_column = character(0), value = character(0), message = character(0)))
}

#' Columns of the plot table which a raw plot table fills
#'
#' @param map mapping of the raw plot table, or NULL
#'
#' @return names of the variables of `raw_vars$plot` which are mapped, other
#'     than the plot
#'
rawPlotCols <- function(map) {
  setdiff(names(map$columns)[vapply(map$columns, function(m) {
    length(m$column) > 0 || !is.null(m$value)
  }, logical(1))], "plot_id")
}

#' Make a GEO-TREES plot table from values typed on the page
#'
#' @param plot_ids names of the plots, from the stem table
#' @param map mapping of the plot table, a list with `common`, a named
#'     list of the values of `raw_plot_vars`, the same for all plots, and
#'     `dims`, a named list with one entry per plot of `plot_length_m` and
#'     `plot_width_m`
#' @param tab a raw plot table which was formatted, from `rawFmtTable()`,
#'     or NULL. Its columns are used in place of the values typed
#' @param ids optional list of `site_id` and `acquisition_id`, single
#'     values, written to the table
#'
#' @return data frame with one row per plot, and the columns of the plot
#'     table which are needed, see `app_tables` in ./fmt.R. Values which
#'     were not typed, and values of plots which are not in `tab`, are NA
#'
rawFmtPlot <- function(plot_ids, map, tab = NULL, ids = NULL) {
  out <- data.frame(plot_id = as.character(plot_ids), stringsAsFactors = FALSE)
  num <- function(v) {
    v <- suppressWarnings(as.numeric(v))
    if (length(v) == 0) NA_real_ else v
  }
  for (i in c("plot_length_m", "plot_width_m")) {
    out[[i]] <- vapply(out$plot_id, function(p) num(map$dims[[p]][[i]]), numeric(1))
  }
  for (v in names(raw_plot_vars)) {
    val <- map$common[[v]]
    out[[v]] <- rep(switch(raw_plot_vars[[v]]$type,
      num = num(val),
      text = if (is.null(val) || !nzchar(trimws(val))) NA_character_ else trimws(val),
      # "lgl" and "lgl_na": "TRUE", "FALSE", or "NA" for "not present"
      if (is.null(val) || !val %in% c("TRUE", "FALSE")) NA else val == "TRUE"),
      nrow(out))
  }
  if (!is.null(tab)) {
    i <- match(out$plot_id, tab$plot_id)
    for (v in setdiff(names(tab), "plot_id")) {
      out[[v]] <- tab[[v]][i]
    }
  }
  for (v in c("acquisition_id", "site_id")) {
    if (length(ids[[v]]) == 1 && !is.na(ids[[v]])) {
      out[[v]] <- rep(as.character(ids[[v]]), nrow(out))
    }
  }
  out[, c(intersect(c("site_id", "acquisition_id"), names(out)), "plot_id", "plot_planar",
    "plot_length_m", "plot_width_m", setdiff(names(raw_plot_vars), "plot_planar")), drop = FALSE]
}

#' Check the values of the plot table
#'
#' @param plot_ids names of the plots
#' @param map mapping of the plot table, see `rawFmtPlot()`
#' @param tab a raw plot table which was formatted, or NULL
#'
#' @return character vector of messages, one per value which is needed and
#'     was not typed, or is not valid, with the names of the inputs on the
#'     page. Empty if the plot table can be made
#'
rawPlotCheck <- function(plot_ids, map, tab = NULL) {
  msg <- character(0)
  from_tab <- setdiff(names(tab), "plot_id")
  for (v in setdiff(names(raw_plot_vars), from_tab)) {
    val <- map$common[[v]]
    type <- raw_plot_vars[[v]]$type
    lab <- raw_plot_vars[[v]]$label
    empty <- is.null(val) || length(val) == 0 || is.na(val) || !nzchar(trimws(as.character(val)))
    if (empty) {
      msg <- c(msg, paste0(lab, ": an answer is needed."))
    } else if (type == "num" && (is.na(suppressWarnings(as.numeric(val))) || as.numeric(val) <= 0)) {
      msg <- c(msg, paste0(lab, ": must be a number more than 0."))
    }
  }
  if (!all(c("plot_length_m", "plot_width_m") %in% from_tab)) {
    for (p in plot_ids) {
      d <- suppressWarnings(as.numeric(unlist(map$dims[[p]][c("plot_length_m", "plot_width_m")])))
      if (length(d) < 2 || any(is.na(d)) || any(d <= 0)) {
        msg <- c(msg, paste0("Plot ", p, ": length and width are needed, in metres."))
      }
    }
  }
  # Values of the raw plot table
  if (!is.null(tab)) {
    miss <- setdiff(plot_ids, tab$plot_id)
    if (length(miss) > 0) {
      msg <- c(msg, paste0("The raw plot table has no row for ",
        if (length(miss) == 1) "plot " else "plots ", paste(utils::head(miss, 8), collapse = ", "),
        if (length(miss) > 8) ", ...", " of the stem table."))
    }
    dup <- unique(tab$plot_id[duplicated(tab$plot_id)])
    if (length(dup) > 0) {
      msg <- c(msg, paste0("The raw plot table has more than one row for ",
        paste(utils::head(dup, 8), collapse = ", "), "."))
    }
    here <- tab[tab$plot_id %in% plot_ids, , drop = FALSE]
    for (v in from_tab) {
      bad <- here$plot_id[is.na(here[[v]]) | here[[v]] <= 0]
      if (length(bad) > 0) {
        msg <- c(msg, paste0("The raw plot table has no ", tolower(raw_vars$plot[[v]]$label),
          " above zero for ", paste(utils::head(bad, 8), collapse = ", "), "."))
      }
      # A minimum diameter above 10 cm and a default point of measurement
      # above 2 m are warnings of the checks, as they are in the pipeline,
      # see `rawCheck()` in ./check.R
    }
  }
  msg
}

#' Format raw tables as GEO-TREES tables
#'
#' @param tables named list of raw tables, from `rawRead()` or `rawStack()`:
#'     `stem`, and optionally the other tables of `raw_tables`
#' @param map mapping, a list with `tables`, a list of the mapping of each
#'     raw table, see `rawFmtStem()` and `rawFmtTable()`, and `plot`, see
#'     `rawFmtPlot()`
#' @param stem_fmt the stem table formatted before, from `rawFmtStem()`, so
#'     that it is not formatted again
#'
#' @return list with the GEO-TREES tables `stem` and `plot`, `taxon` if it
#'     could be made, and the other tables which were given, and `source`,
#'     `problems`, `unmapped` and `dropped`, see `rawFmtStem()`. `problems`
#'     has a column `table`
#'
rawFmt <- function(tables, map, stem_fmt = NULL) {
  s <- if (is.null(stem_fmt)) rawFmtStem(tables$stem, map$tables$stem) else stem_fmt
  out <- list(stem = s$stem, taxon = s$taxon, source = s$source,
    unmapped = s$unmapped, dropped = s$dropped)
  problems <- if (nrow(s$problems) > 0) cbind(table = "stem", s$problems) else NULL
  plot_tab <- NULL
  for (t in setdiff(names(raw_tables), "stem")) {
    if (is.null(tables[[t]]) || is.null(map$tables[[t]])) {
      next
    }
    r <- rawFmtTable(tables[[t]], map$tables[[t]], t)
    if (t == "plot") {
      plot_tab <- r$table
    } else {
      out[[t]] <- r$table
    }
    if (nrow(r$problems) > 0) {
      problems <- rbind(problems, cbind(table = t, r$problems))
    }
  }
  plot_ids <- sort(unique(s$stem$plot_id[!is.na(s$stem$plot_id)]))
  if (!is.null(map$plot) || !is.null(plot_tab)) {
    one <- function(v) {
      u <- unique(s$stem[[v]][!is.na(s$stem[[v]])])
      if (length(u) == 1) u else NULL
    }
    out$plot <- rawFmtPlot(plot_ids, map$plot, plot_tab,
      list(site_id = one("site_id"), acquisition_id = one("acquisition_id")))
    out$plot_tab <- plot_tab
  }
  out$problems <- if (is.null(problems)) data.frame(table = character(0),
    record_id = integer(0), column = character(0), raw_column = character(0),
    value = character(0), message = character(0)) else problems
  out
}

#' Write a mapping to a text file
#'
#' @param map mapping, see `rawFmt()`. `files`, in the mapping of each
#'     table, are the names of its raw files, and `read` how they are read,
#'     see `rawRead()`
#' @param file path of the file, `fmt_map.yaml`
#'
rawMapWrite <- function(map, file) {
  map$version <- 1L
  # Values of a code column can be any text, so they are written as pairs
  # of `value` and `code`, not as names
  for (t in names(map$tables)) {
    map$tables[[t]]$codes <- lapply(map$tables[[t]]$codes, function(k) {
      m <- unlist(k$map)
      k$map <- lapply(seq_along(m), function(i) list(value = names(m)[i], code = unname(m[i])))
      k
    })
  }
  writeLines(c(
    "# How raw tables are formatted as GEO-TREES tables",
    "# Written by the GEO-TREES Shiny app, see `rawFmt()` in ./app/raw.R",
    yaml::as.yaml(map, indent.mapping.sequence = TRUE)), file)
  invisible(file)
}

#' Read a mapping from a text file
#'
#' @param file path of the file, written by `rawMapWrite()`
#'
#' @return mapping, see `rawFmt()`. Stops if the file is not a mapping
#'
rawMapRead <- function(file) {
  map <- tryCatch(yaml::read_yaml(file), error = function(e) {
    stop("Could not read the mapping: ", conditionMessage(e), call. = FALSE)
  })
  if (!is.list(map) || is.null(map$tables$stem$columns)) {
    stop("This file is not a mapping saved by the app, `fmt_map.yaml`.", call. = FALSE)
  }
  for (t in names(map$tables)) {
    map$tables[[t]]$columns <- lapply(map$tables[[t]]$columns, function(m) {
      m$column <- as.character(unlist(m$column))
      m
    })
    map$tables[[t]]$codes <- lapply(map$tables[[t]]$codes, function(k) {
      k$map <- as.list(setNames(
        vapply(k$map, function(i) as.character(i$code), character(1)),
        vapply(k$map, function(i) as.character(i$value), character(1))))
      k
    })
  }
  map
}

#' Read the raw tables of a mapping
#'
#' @param map mapping, see `rawMapWrite()`
#' @param dir directory of the raw files
#'
#' @return named list of raw tables, for `rawFmt()`
#'
rawReadAll <- function(map, dir) {
  tabs <- lapply(map$tables, function(t) {
    if (length(t$files) == 0) {
      return(NULL)
    }
    x <- lapply(setNames(unlist(t$files), unlist(t$files)), function(f) {
      rawRead(file.path(dir, f), sep = t$read$sep, dec = t$read$dec,
        skip = if (is.null(t$read$skip)) 0 else t$read$skip)
    })
    if (length(x) > 1) rawStack(x) else {
      y <- x[[1]]
      y$.file <- rep(names(x), nrow(y))
      y$.row <- seq_len(nrow(y))
      y
    }
  })
  tabs[!vapply(tabs, is.null, logical(1))]
}
