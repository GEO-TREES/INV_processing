# Shiny app to process a GEO-TREES tree inventory acquisition step by step
# Run from the repository root: shiny::runApp("./app")

# The app guides the user through the choices of ./templates/param.yaml:
# upload the data tables, choose the methods of each processing step, and
# look at the results of each step. Every choice is written to the
# parameters file of the acquisition,
# ./site_config/<SITE>/<ACQUISITION>/<VERSION>/param.yaml, where <VERSION> is
# the name of the version of the outputs, `product_version`, and the steps are run
# with `runSite()` in ./run.R, as they are without the app. So the run can be
# repeated exactly afterwards: Rscript run.R <param.yaml> --clean

# Packages of the app which the pipeline does not use, or only in places
app_pkg <- c("shiny", "bslib", "callr", "yaml", "zip", "httr2", "stringdist")
app_pkg_miss <- app_pkg[!vapply(app_pkg, requireNamespace, logical(1), quietly = TRUE)]
if (length(app_pkg_miss) > 0) {
  stop("The app needs packages which are not installed: renv::install(c(",
    paste0("\"", app_pkg_miss, "\"", collapse = ", "), "))", call. = FALSE)
}

library(shiny)
library(bslib)

# shiny::runApp() sets the working directory to ./app. The pipeline uses
# paths relative to the repository root
if (!file.exists("./run.R") && file.exists("../run.R")) {
  setwd("..")
}
if (!file.exists("./run.R") || !file.exists("./func.R")) {
  stop("Run the app from the root of the INV_processing repository: ",
    "shiny::runApp(\"./app\")")
}
app_root <- normalizePath(getwd())

# Workspace: the directory with ./site_config/ and ./dat/, where the app
# writes parameters files, uploaded tables and outputs. It is chosen on the
# Data page, and kept in `app_ws_file` for the next start of the app. By 
# default the repository root. It can also be set before starting the app:
#   options(inv.workspace = "~/geo-trees")
#   shiny::runApp("/path/to/INV_processing/app")
app_ws_file <- file.path(tools::R_user_dir("INV_processing", "config"), "workspace.txt")
app_ws <- getOption("inv.workspace", Sys.getenv("INV_WORKSPACE", ""))
if (!nzchar(app_ws) && file.exists(app_ws_file)) {
  app_ws <- readLines(app_ws_file, n = 1, warn = FALSE)
  if (length(app_ws) == 0 || !dir.exists(app_ws)) {
    app_ws <- ""
  }
}
if (!nzchar(app_ws)) {
  app_ws <- app_root
}
if (!dir.exists(app_ws)) {
  dir.create(app_ws, recursive = TRUE)
  message("Created the workspace ", app_ws)
}
app_ws <- normalizePath(app_ws)
message("Workspace: ", app_ws)

source("./app/param.R")
source("./app/fmt.R")
source("./app/help.R")
source("./app/preview.R")
source("./app/taxa.R")
# Pages to format raw tables, and their checks
source("./app/raw.R")
source("./app/check.R")
source("./app/raw_ui.R")

# Uploads of up to 500 MB, stem tables of large plots are large
options(shiny.maxRequestSize = 500 * 1024^2)

# Column spec tables, see ./templates/
app_cols <- lapply(app_tables, function(x) {
  read.csv(file.path("./templates", paste0(x$cols, ".csv")))
})

# Example data, of the worked example in ./vignettes/
app_example_dir <- file.path(app_root, "vignettes/worked_example/data-raw/data")
app_example <- c(plot = "plot.csv", pt = "pt.csv", stem = "stem.csv",
  taxon = "taxa.csv", height = "hd.csv", wd = "wd.csv", stem_dup = "stem_dup.csv",
  subplot = "subplot.csv")
# Matches of the names of the example data to World Flora Online
app_example_wfo <- file.path(app_example_dir, "wfo_cache.csv")

# Growth forms offered to exclude from AGB density, with those in the stem
# table. See the GEO-TREES Tree Inventory Guidelines, Section 7
app_growth_forms <- c("strangler", "liana", "palm", "bamboo", "tree-fern",
  "grass-tree", "cactus", "banana", "cycad", "pandan", "shrub", "herb", "fern")

#' Choices of growth forms to exclude, with those of the stem table first
#'
#' @param in_table values of `growth_form` in the stem table
#' @param selected values which are selected, kept as choices
#'
#' @return character vector, or a list of two groups if the stem table has
#'     growth forms
#'
growthChoices <- function(in_table, selected = NULL) {
  other <- setdiff(union(app_growth_forms, selected), in_table)
  if (length(in_table) == 0) {
    return(other)
  }
  list("In the stem table" = as.list(sort(in_table)),
    "Other growth forms" = as.list(other))
}

# Whether a C++ toolchain works, which the height-diameter model fitted with
# brms needs, checked by compiling a small C file the first time it is asked.
# An option of RStudio which offers to install the tools is not used. If
# pkgbuild is not installed, the toolchain is assumed to work
appToolchain <- local({
  ok <- NULL
  function() {
    if (is.null(ok)) {
      op <- options(buildtools.check = NULL)
      on.exit(options(op))
      ok <<- !requireNamespace("pkgbuild", quietly = TRUE) ||
        isTRUE(tryCatch(pkgbuild::has_build_tools(debug = FALSE), error = function(e) TRUE))
    }
    ok
  }
})

# Allometries which stems can name in `agb_allometry` in the stem table, see
# `agb_allometries` in ./func.R
app_builtin_allom <- local({
  e <- new.env()
  source("./func.R", local = e)
  vapply(e$agb_allometries, function(x) x$description, character(1))
})
# The same allometries as equations which give AGB (Mg), to draw them
app_builtin_allom_eq <- local({
  e <- new.env()
  source("./func.R", local = e)
  lapply(e$agb_allometries, function(x) {
    rhs <- paste(deparse(x$formula[[2]]), collapse = " ")
    par <- x$parameters[1, setdiff(names(x$parameters), "sigma"), drop = FALSE]
    list(formula = if (identical(x$link, "log")) paste0("exp(", rhs, ")") else rhs,
      parameters = unlist(par), units = "Mg")
  })
})

# The file of name matching choices is read and written as in the pipeline
app_wfo <- local({
  e <- new.env()
  source("./func.R", local = e)
  list(read = e$wfoCacheRead, write = e$wfoCacheWrite)
})
# Repeat diameter measurements are paired as in the pipeline
app_dup <- local({
  e <- new.env()
  source("./func.R", local = e)
  list(pairs = e$dupPairs, decDate = e$decDate)
})
# Corner error and taper correction are estimated as in the pipeline
app_fn <- local({
  e <- new.env()
  source("./func.R", local = e)
  list(cornerErrorSD = e$cornerErrorSD, cornerRmsSD = e$cornerRmsSD, taperB = e$taperB,
    taperCustom = e$taperCustom)
})

app_software_version <- yaml::read_yaml("./version.yaml")$software_version

# Pages of the app, in order. `step` is the last processing step run by the
# page, and `figs` and `tables` are its results: figures in report/ by their
# prefix, and tables by their path in the directory of outputs
app_pages <- list(
  data = list(title = "Data"),
  site = list(title = "Site and acquisition", step = "fmt",
    tables = c("fmt/plot.csv")),
  stems = list(title = "Stem selection", step = "05_record_fil",
    figs = "^05_", tables = c("05_record_fil/record_status.csv")),
  taxa = list(title = "Taxonomy", step = "01_taxa",
    tables = c("01_taxa/taxa_outcome.csv", "report/taxa_review.csv")),
  wd = list(title = "Wood density", step = "02_wd", figs = "^02_"),
  height = list(title = "Height", step = "03_height",
    figs = "^03_", tables = c("03_height/height_mod_comp.csv")),
  agb = list(title = "Biomass allometry", step = "04_agb_stem", figs = "^04_"),
  quad = list(title = "Plots and quadrats", step = "06_quad",
    figs = "^06_", tables = c("06_quad/plot_poly_check.csv", "report/stem_outside.csv")),
  mc = list(title = "Uncertainty", step = "07_agb_mc",
    figs = "^07_", tables = c("07_agb_mc/plot_agb.csv", "07_agb_mc/diam_error.csv")),
  run = list(title = "Review and run", step = "11_report"),
  results = list(title = "Results"))

# Inputs which set parameters, and their type, used to read their values
# and to fill them from a parameters file
app_inputs <- c(
  site_id = "text", acquisition_id = "text", product_version = "text",
  raw_dir = "text", out_dir = "text",
  taper_species = "textarea",
  author_name = "text", author_email = "text", affiliation = "text",
  agbd_diam_min_cm = "numeric", include_broken = "checkbox",
  growth_form_exclude = "selectize", missing_diam_method = "radio",
  wd_method = "radio", taxon_method = "radio",
  height_method = "radio", height_field = "select", taper_method = "select",
  agb_method = "radio", stem_allometry = "checkbox", multi_stem_method = "radio",
  quad_dim_x = "numeric", quad_dim_y = "numeric", quad_origin = "radio",
  quad_origin_x = "numeric", quad_origin_y = "numeric", quad_grid_tol = "numeric",
  polygon_method = "radio", corner_outlier_dist_m = "numeric",
  outside_max_dist_m = "numeric", corner_error = "radio", corner_error_sd = "numeric",
  diam_error = "radio", diam_error_sd = "numeric", unmapped_method = "radio",
  crown_method = "radio")

# What the formula of each custom model gives, and the variables it uses
app_eq_what <- list(
  height_custom = "height (m) from the diameter, D (cm)",
  taper_custom = paste("taper parameter b, from the measured diameter, D (cm), the height",
    "of measurement, HOM (m), wood density, WD (g cm-3), and a species term, SP"),
  agb_custom = "AGB from the diameter, D (cm), height, H (m), and wood density, WD (g cm-3)",
  crown_custom = "crown area (m2) from the diameter, D (cm)")

# Custom models, each with its own inputs, see `eqUI()`
app_eq <- c("height_custom", "taper_custom", "agb_custom", "crown_custom")
app_eq_fields <- c(formula = "text", parameters = "text", sigma = "numeric",
  link = "select", units = "select", reference = "text",
  vcov = "textarea", draws = "text", model = "text", variables = "text",
  how = "radio")

# UI ----

#' Upload of a file used by a custom model, in the same style as the tables 
#' of the Data page. The path of the file, as written to param.yaml, is kept 
#' in a hidden text input, `id`_`field`, see `eqFile()` in the server
eqFileUI <- function(id, field, value, accept, label) {
  div(class = "eq-file",
    fileInput(paste0(id, "_", field, "_up"), L(label, field), accept = accept, width = "100%"),
    div(style = "display: none;", textInput(paste0(id, "_", field), NULL, value)),
    uiOutput(paste0(id, "_", field, "_status")))
}

#' Inputs of a custom model: an equation with its parameters
eqUI <- function(id, what, formula, parameters, sigma = NULL, units = FALSE,
  link = TRUE, note = NULL, sel_link = "log", sel_units = "kg", reference = "",
  adv = character(0), vcov = "", draws = "", model = "", variables = "") {
  has_model <- "model" %in% adv
  how_id <- paste0(id, "_how")
  # Shown for an equation, and for a fitted model, see `how`
  when <- function(side, ...) {
    if (!has_model) {
      return(if (side == "text") tagList(...))
    }
    conditionalPanel(sprintf("input['%s'] %s 'model'", how_id, if (side == "model") "==" else "!="), ...)
  }
  par_adv <- setdiff(adv, "model")
  div(class = "eq-box",
    # An equation which is typed, or a fitted model which is uploaded
    if (has_model) radioButtons(how_id, L("How the model is provided", "how"),
      c("Formula and parameters" = "text", "Model fitted with brms, uploaded as a file" = "model"),
      selected = if (nzchar(model)) "model" else "text", width = "100%"),
    when("text",
      textInput(paste0(id, "_formula"), L(paste0("Formula: ", what), "formula", req = TRUE), formula, width = "100%"),
      textInput(paste0(id, "_parameters"), L("Parameters", "parameters", req = TRUE), parameters, width = "100%",
        placeholder = "a = 57.1, b = 0.73")),
    if (has_model) when("model",
      eqFileUI(id, "model", model, ".rds", "Model fitted with brms (.rds)"),
      textInput(paste0(id, "_variables"),
        L("Variables of the fitted model", "variables"), variables, width = "100%",
        placeholder = paste("e.g.", switch(id,
          height_custom = "height_m = H; dbh_cm = D",
          taper_custom = "taper_b = b; dbh_cm = D; hom_m = HOM",
          crown_custom = "crown_area_m2 = CA; dbh_cm = D",
          "agb_kg = AGB; dbh_cm = D; height_m = H")))),
    uiOutput(paste0(id, "_check")),
    if (!is.null(sigma) || link) when("text",
      do.call(layout_columns, c(list(col_widths = 4), Filter(Negate(is.null), list(
        if (!is.null(sigma)) numericInput(paste0(id, "_sigma"),
          L("Residual SD (sigma)", "sigma", req = TRUE), sigma, min = 0, step = 0.01),
        if (link) selectInput(paste0(id, "_link"), L("Residual error", "link"),
          c("Log-normal (formula gives the median)" = "log", "Normal" = "identity"),
          selected = sel_link)))))),
    if (units) selectInput(paste0(id, "_units"), L("Units of AGB", "units"), c("kg", "Mg"),
      selected = sel_units, width = "200px"),
    textInput(paste0(id, "_reference"), L("Reference", "reference"), reference, width = "100%",
      placeholder = "e.g. Martinez-Cano et al. (2019)"),
    if (!is.null(note)) when("text", p(class = "text-muted small", note)),
    # Uncertainty of the parameters of an equation
    if (length(par_adv) > 0) when("text",
      accordion(open = any(nzchar(c(vcov, draws))), accordion_panel(
        "Parameter uncertainty (advanced)",
        if ("vcov" %in% adv) textAreaInput(paste0(id, "_vcov"),
          L("Covariance matrix of the parameters", "vcov"), vcov, width = "100%", rows = 3,
          placeholder = "One row per parameter, in the order above, e.g.\n0.0004, -0.00004\n-0.00004, 0.000005"),
        if ("draws" %in% adv) eqFileUI(id, "draws", draws, ".csv",
          "File of draws of the parameters (.csv), in place of Parameters")))))
}

#' Buttons at the bottom of a page, and the results of its step
#' Text input of a directory, with a button which opens a folder dialog
#'
#' @param id ID of the text input, the button is `<id>_browse`
#' @param label label of the input, the tooltip is that of `id`
#'
#' @return tag
#'
dirInput <- function(id, label) {
  div(class = "dir-input",
    textInput(id, L(label, id), "", width = "100%",
      placeholder = appDirs("<site ID>", "<acquisition ID>")[[id]]),
    actionButton(paste0(id, "_browse"), "Browse", class = "btn-outline-secondary",
      title = "Choose a folder on this computer"))
}

# The button which runs the step of a page is above the results of the step,
# and the buttons to move between pages are at the bottom of the page, below
# the results and anything else given in `...`
pageFoot <- function(id, run_label = NULL, ...) {
  tagList(
    if (!is.null(run_label)) div(class = "page-foot",
      actionButton(paste0("go_", id), run_label, class = "btn-primary")),
    uiOutput(paste0("res_", id)),
    ...,
    div(class = "page-foot",
      if (id != "data") actionButton(paste0("back_", id), "Back", class = "btn-outline-secondary"),
      if (!id %in% c("run", "results")) actionButton(paste0("next_", id), "Continue",
        class = if (is.null(run_label)) "btn-primary" else "btn-outline-primary")))
}

hint <- function(...) p(class = "text-muted small", ...)

#' What a choice does to the uploaded tables, shown under the choice
info <- function(...) div(class = "choice-info", ...)

#' A figure which shows the effect of the choices of a page, before it is run
pvUI <- function(id, title, note = NULL, height = "340px") {
  card(card_header(title),
    uiOutput(paste0("pv_", id, "_group")),
    plotOutput(paste0("pv_", id), height = height),
    if (!is.null(note)) hint(note))
}

#' A figure of the stems of a step which was run. The IDs of the stem under
#' the pointer are shown, and stems which are clicked are listed below
ptUI <- function(id) {
  tagList(
    div(class = "pt-wrap",
      plotOutput(paste0("pt_", id), height = "400px", click = paste0("pt_", id, "_click"),
        hover = hoverOpts(paste0("pt_", id, "_hover"), delay = 60, delayType = "throttle",
          nullOutside = TRUE)),
      uiOutput(paste0("pt_", id, "_tip"))),
    uiOutput(paste0("pt_", id, "_sel")))
}

#' Label of an input which is needed, marked with a red asterisk
Req <- function(label) {
  tagList(label, span(class = "req", title = "Needed", "*"))
}

#' Label of an input, with a help mark which shows its help text
L <- function(label, id, req = FALSE) {
  tagList(if (req) Req(label) else label, tooltip(
    span(class = "help-mark", tabindex = "0", role = "button",
      `aria-label` = "Help", "?"),
    app_help[[id]], placement = "right"))
}

# Note at the top of a page which has inputs filled from a parameters file
# which was loaded, see `output$file_note_*` in the server
fileNote <- function(id) uiOutput(paste0("file_note_", id))

# Endpoint of the World Flora Online API, the default of BIOMASS
app_wfo_uri <- "https://list.worldfloraonline.org/gql.php"

ui <- page_sidebar(
  title = div(class = "d-flex align-items-center px-3 py-2",
    tags$img(src = "geotrees.png", alt = "GEO-TREES", class = "me-3",
      style = "height: 48px; width: auto;"),
    span("GEO-TREES tree inventory processing")),
  window_title = "GEO-TREES tree inventory processing",
  theme = bs_theme(version = 5, primary = "#1f6f50"),
  fillable = FALSE,
  # A page is shown from its top, wherever the page before it was scrolled to
  # A browser can keep what was typed when a page is reloaded. The app starts
  # again on a reload, so the page is put back to its first state too, and
  # the browser asks before leaving a page on which something was entered
  tags$head(tags$script(HTML("
    document.addEventListener('DOMContentLoaded', function() {
      document.querySelectorAll('input, select, textarea').forEach(function(e) {
        e.setAttribute('autocomplete', 'off');
        if (e.type === 'checkbox' || e.type === 'radio') {
          e.checked = e.defaultChecked;
        } else if (e.tagName === 'SELECT') {
          Array.prototype.forEach.call(e.options, function(o) { o.selected = o.defaultSelected; });
        } else if (e.type === 'file') {
          e.value = '';
        } else {
          e.value = e.defaultValue;
        }
      });
    });
    var appEntered = false;
    document.addEventListener('change', function() { appEntered = true; }, true);
    window.addEventListener('beforeunload', function(e) {
      if (appEntered) {
        e.preventDefault();
        e.returnValue = '';
      }
    });"))),
  tags$head(tags$script(HTML("
    Shiny.addCustomMessageHandler('file_reset', function(id) {
      var el = document.getElementById(id);
      if (!el) return;
      el.value = '';
      var box = el.closest('.shiny-input-container');
      if (!box) return;
      var txt = box.querySelector('input[type=text]');
      if (txt) txt.value = '';
      var bar = box.querySelector('.progress');
      if (bar) bar.style.visibility = 'hidden';
    });
    // Mark the inputs filled from a parameters file which was loaded, beside
    // their label. The marks which could be placed are reported back
    Shiny.addCustomMessageHandler('file_mark', function(x) {
      document.querySelectorAll('.from-file[data-for]').forEach(function(e) { e.remove(); });
      var done = [];
      (x.ids || []).forEach(function(id) {
        var lab = document.getElementById(id + '-label');
        if (!lab || lab.classList.contains('shiny-label-null')) {
          var el = document.getElementById(id);
          var box = el ? el.closest('.checkbox') : null;
          lab = box ? box.querySelector('label span') : null;
        }
        if (!lab) return;
        var m = document.createElement('span');
        m.className = 'from-file';
        m.setAttribute('data-for', id);
        m.title = 'Filled from the parameters file which was uploaded';
        m.textContent = 'param.yaml';
        lab.appendChild(m);
        done.push(id);
      });
      Shiny.setInputValue('file_marked', {ids: done, n: x.n}, {priority: 'event'});
    });
    Shiny.addCustomMessageHandler('file_unmark', function(ids) {
      [].concat(ids).forEach(function(id) {
        document.querySelectorAll('.from-file[data-for=\"' + id + '\"]')
          .forEach(function(e) { e.remove(); });
      });
    });
    Shiny.addCustomMessageHandler('page_top', function(x) {
      setTimeout(function() {
        window.scrollTo(0, 0);
        document.querySelectorAll('.main, .bslib-page-main, main, html, body')
          .forEach(function(e) { e.scrollTop = 0; });
      }, 50);
    });"))),
  tags$head(tags$style(HTML("
    .step-link { display: block; padding: 8px 12px; border-radius: 6px;
      color: inherit; text-decoration: none; margin-bottom: 2px; }
    .step-link:hover { background: rgba(31, 111, 80, 0.08); }
    .step-link.active { background: rgba(31, 111, 80, 0.16); font-weight: 600; }
    .step-mark { display: inline-block; width: 1.4em; color: #1f6f50; }
    .from-file { display: inline-block; margin-left: 0.5em; padding: 0 0.45em;
      border-radius: 0.6em; background: #e9ecef; color: #5c636a;
      font-size: 0.75em; font-weight: 400; white-space: nowrap;
      vertical-align: middle; }
    .help-mark { display: inline-block; width: 1.25em; height: 1.25em;
      line-height: 1.25em; margin-left: 6px; border-radius: 50%;
      background: #1f6f50; color: #fff; font-size: 0.75em; font-weight: 700;
      text-align: center; cursor: help; vertical-align: text-top; }
    .tooltip-inner { max-width: 360px; text-align: left; }
    .wfo-dot { display: inline-block; width: 12px; height: 12px; border-radius: 50%;
      margin-right: 6px; vertical-align: -1px; }
    .req { color: #d03b3b; font-weight: 700; margin-left: 3px; }
    .page-foot { display: flex; gap: 8px; margin: 16px 0; flex-wrap: wrap; }
    .eq-box { border-left: 3px solid #1f6f50; padding-left: 12px; margin: 8px 0 16px; }
    .run-log { max-height: 320px; overflow: auto; font-size: 12px;
      background: #f6f6f4; padding: 8px; white-space: pre-wrap; }
    .pt-wrap { position: relative; }
    .pt-tip { position: absolute; z-index: 10; pointer-events: none; background: #0b0b0b;
      color: #fff; font-size: 0.8rem; line-height: 1.35; padding: 6px 9px;
      border-radius: 4px; white-space: nowrap; }
    .res-fig { max-width: 100%; height: auto; border: 1px solid #e6e5e1;
      margin-bottom: 4px; }
    .tab-status { font-size: 0.875rem; }
    .dir-input { display: flex; gap: .5rem; align-items: flex-end; }
    .dir-input .shiny-input-container { flex: 1 1 auto; }
    .dir-input .btn { margin-bottom: 1rem; white-space: nowrap; }
    .choice-info { font-size: 0.875rem; border-left: 3px solid #1f6f50; background: #f3f8f5;
      padding: 8px 12px; margin: 0 0 1rem 0; }
    .choice-info .table { margin-bottom: 0.25rem; background: transparent; }
    pre.yaml { background: #f6f6f4; padding: 12px; font-size: 13px; }
    /* The list of a dropdown is drawn over the edge of its box, not cut by it */
    .card.bslib-card, .card.bslib-card > .card-body { overflow: visible !important; }
    .selectize-dropdown { z-index: 1060; }
    /* Page titles stand apart from the sub-headings of a page */
    .tab-pane > h3 { font-size: 1.9rem; font-weight: 600; padding-bottom: 0.4rem;
      margin-bottom: 1rem; border-bottom: 1px solid var(--bs-border-color); }
    .tab-pane > h4, .tab-pane > .shiny-panel-conditional > h4 { margin-top: 1.5rem; }
    .tab-pane > h3 + h4 { margin-top: 0; }
    .accordion-button.collapsed .accordion-title::after { content: ' (Click to expand)'; color: var(--bs-secondary-color); font-size: 0.875em; }
  "))),
  sidebar = sidebar(width = 270,
    uiOutput("nav"),
    hr(),
    uiOutput("status")),

  navset_hidden(id = "page",

    nav_panel_hidden("data",
      h3("Data"),
      h4("Introduction"),
      p("This app guides you through processing tree inventory data",
        "from one acquisition of a single GEO-TREES site, to estimate above-ground",
        "biomass density (AGBD) with uncertainty. Every choice you make",
        "is saved to a parameters file, ", code("param.yaml"), "so the run can be reproduced",
        "exactly either within or outside the app."),
      p("There are four ways to start, all on this page:"),
      tags$ul(
        tags$li("Upload an existing parameters file (", code("param.yaml", .noWS = "outside"), "), to start from the",
          "choices of an earlier run. The data tables are then read from the",
          "raw data directory named in the file, if they are found there."),
        tags$li("Upload data tables as .csv files in the GEO-TREES L0 format,",
          "one file for each table. Templates for each table can be downloaded",
          "with", strong("Download templates", .noWS = "after"), "."),
        tags$li("Load example data with", strong("Use example data", .noWS = "after"), ",",
          "to try the app on one 25 ha plot without preparing any files."),
        tags$li("Format tables which are not in the GEO-TREES format with",
          strong("Format raw data", .noWS = "after"), ", by choosing which column holds each",
          "variable. The formatted tables are then listed as if they had been uploaded.")), 
      p(class = "text-muted small", span(class = "req", "*"), " mandatory fields"),
      h4("Upload existing parameters file"),
      card(
        p("A", code("param.yaml"), "file keeps track of the choices specified for a given",
          "run, which can then be exported to reproduce future runs exactly."),
        fileInput("load_upload", "Upload param.yaml file",
          accept = c(".yaml", ".yml"), width = "100%"),
        uiOutput("load_summary")),
      h4("Workspace and data folders"),
      card(
        fileNote("data"),
        p("Specify a workspace folder for the app to store uploaded parameters, raw data tables and outputs."),
        div(class = "dir-input",
          textInput("workspace", "Workspace", app_ws, width = "100%"),
          actionButton("workspace_browse", "Browse", class = "btn-outline-secondary",
            title = "Choose a folder on this computer"),
          actionButton("workspace_use", "Use this folder", class = "btn-outline-primary")),
        dirInput("raw_dir", "Directory in workspace where uploaded tables are saved"),
        dirInput("out_dir", "Directory in workspace where outputs are saved"),
        uiOutput("site_paths")),
      uiOutput("data_mode"),
      conditionalPanel("output.upload_mode == 'app'",
        h4("Upload data tables in GEO-TREES format"),
        p("Upload data tables as .csv files, in the",
          "GEO-TREES L0 data format. Plot metadata, GNSS survey points, and stem",
          "measurement tables are required."),
        div(class = "page-foot",
          downloadButton("templates", "Download templates", class = "btn-outline-primary"),
          actionButton("example", "Use example data", class = "btn-outline-primary")),
        do.call(layout_columns, c(list(col_widths = c(6, 6)),
          lapply(names(app_tables), function(i) {
            card(card_header(app_tables[[i]]$label,
                if (app_tables[[i]]$required) span(class = "req", "*") else " (optional)"),
              hint(app_tables[[i]]$help),
              fileInput(paste0("up_", i), NULL, accept = ".csv", width = "100%"),
              uiOutput(paste0("up_status_", i)))
          }))),
        h4("Format raw data tables"),
        card(
          p("If the raw data tables are not in the GEO-TREES format",
            "they can be formatted here first. The",
            "tables which are made are then listed above, as if they had been uploaded."),
          div(actionButton("raw_open", "Format raw data", class = "btn-outline-primary")),
          uiOutput("raw_note"))),
      pageFoot("data")),

    # Pages to format raw tables, opened from the Data page, see ./raw_ui.R
    nav_panel_hidden("raw", rawUI("raw")),

    nav_panel_hidden("site",
      h3("Site and acquisition"),
      fileNote("site"),
      card(card_header("Acquisition"),
        layout_columns(col_widths = c(4, 4, 4),
          textInput("site_id", L("Site ID", "site_id", req = TRUE), "", placeholder = "e.g. PanamaCanal"),
          textInput("acquisition_id", L("Acquisition ID", "acquisition_id", req = TRUE), "", placeholder = "e.g. 2023"),
          textInput("product_version", L("Output version", "product_version", req = TRUE), "v1", placeholder = "e.g. v1")),
        uiOutput("version_note"),
        uiOutput("id_note")),
      card(card_header("Author of the outputs"),
        layout_columns(col_widths = c(6, 6),
          textInput("author_name", L("Name", "author_name", req = TRUE), ""),
          textInput("author_email", Req("Email"), ""),
          textInput("affiliation", Req("Affiliation"), "")),
        uiOutput("email_check")),
      pageFoot("site", "Save and check the data")),

    nav_panel_hidden("stems",
      h3("Stem selection"),
      fileNote("stems"),
      p("Which stems are used to estimate AGB density. By default, only",
        "living and standing stems are included."),
      accordion(open = FALSE, class = "mb-3", accordion_panel("How stem codes are used",
        p("The ", code("code"), " column of the stem measurement table describes the state of each stem, with",
          "one letter for each code, concatenated together, e.g. ", code("AS"),
          " for a stem which is alive and standing. Stems require both ", code("A"), 
          " and ", code("S"), " by default to be included in AGB density estimates. Codes are capital letters."),
        tags$table(class = "table table-sm",
          tags$thead(tags$tr(tags$th("Code"), tags$th("Meaning"), tags$th("How it is used"))),
          tags$tbody(lapply(seq_len(nrow(app_stem_codes)), function(i) tags$tr(
            tags$td(code(app_stem_codes$code[i])), tags$td(app_stem_codes$meaning[i]),
            tags$td(app_stem_codes$use[i]))))),
        uiOutput("code_list"))),
      uiOutput("code_warn"),
      card(
        numericInput("agbd_diam_min_cm", L("Minimum diameter for AGB density (cm)", "agbd_diam_min_cm", req = TRUE), 10, min = 0),
        uiOutput("diam_min_note"),
        hint("Stems below the larger of this and the measurement threshold of",
          "the plot have AGB estimates, but are not included in AGB density estimates."),
        checkboxInput("include_broken", L("Include stems broken above the point of measurement", "include_broken"), TRUE),
        uiOutput("broken_info"),
        selectizeInput("growth_form_exclude", L("Growth forms to exclude", "growth_form_exclude"),
          choices = app_growth_forms, selected = character(0),
          multiple = TRUE, options = list(create = TRUE), width = "100%"),
        uiOutput("growth_note"),
        radioButtons("missing_diam_method", L("Living stems without a diameter", "missing_diam_method"),
          c("Exclude" = "exclude",
            "Impute diameter in each simulation from other trees in the plot" = "impute"),
          selected = "exclude", width = "100%"),
        uiOutput("missing_diam_info")),
      pvUI("stems", "Effect of stem selection choices"),
      pageFoot("stems", "Select stems")),

    nav_panel_hidden("taxa",
      h3("Taxonomy"),
      fileNote("taxa"),
      p("The taxonomic names of stem, height and wood density measurements are",
        "matched to the", a("World Flora Online", href = "https://worldfloraonline.org/",
          target = "_blank", rel = "noopener", .noWS = "after"), ", to correct spelling and replace",
        "synonyms with accepted names. The accepted names are then used to",
        "find the wood density of each stem."),
      # Only shown when there is a taxonomy table
      conditionalPanel("output.has_taxon",
        card(card_header("Taxonomy table"),
          uiOutput("taxon_note"),
          radioButtons("taxon_method", L("Names resolved in the taxonomy table", "taxon_method"),
            c("Match to World Flora Online" = "wfo",
              "Use names as is, without matching to World Flora Online" = "table"), width = "100%"),
          uiOutput("taxon_method_info"),
          hint("Where the taxonomy table gives the genus of a name, its genus and",
            "species take the place of that name. Names which it does not resolve",
            "are matched from the name in the stem table. Its family is used for",
            "names which could not be matched, e.g. stems identified only to family."))),
      card(card_header("Matching to World Flora Online"),
        uiOutput("wfo_light"),
        uiOutput("taxa_note"),
        radioButtons("wfo_mode", L("Names matched in earlier runs", "wfo_mode"),
          c("Reuse earlier matches, and look up new names" = "reuse",
            "Reuse earlier matches only, without an internet connection" = "offline",
            "Match every name again" = "fresh"), width = "100%"),
        uiOutput("cache_info"),
        checkboxInput("taxa_manual", L("Choose a match for names left unmatched, after the step has run", "taxa_manual"),
          TRUE, width = "100%"),
        hint("Names with several possible matches are left unmatched when this",
          "step is run. They are then listed below, where you can choose among",
          "the candidates of each one. The choices are saved with the raw",
          "data and used by every later run.")),
      pageFoot("taxa", "Match taxonomic names", uiOutput("taxa_pick"))),

    nav_panel_hidden("wd",
      h3("Wood density"),
      fileNote("wd"),
      p("Each stem is given a wood density based on its accepted taxonomic name, at the",
        "lowest taxonomic level available: species, genus, family,",
        "or the plot-level mean."),
      card(
        radioButtons("wd_method", L("Source of wood density", "wd_method"),
          choiceNames = list(
            a("Global Wood Density Database", href = "https://doi.org/10.1111/nph.70860",
              target = "_blank", rel = "noopener"),
            "Local measurements, with the global database for other taxa",
            "Local measurements only"),
          choiceValues = c("regional", "field", "local"), width = "100%"),
        uiOutput("wd_note"),
        uiOutput("wd_info")),
      pageFoot("wd", "Estimate wood density")),

    nav_panel_hidden("height",
      h3("Height"),
      fileNote("height"),
      card(
        radioButtons("height_method", L("Stem height", "height_method"),
          c("No height model: the allometry uses the climate of the site (Chave et al. 2014, Eq. 7)" = "regional",
            "Fit a height-diameter model to the height measurements" = "field",
            "A published height-diameter model" = "custom"), width = "100%"),
        uiOutput("height_note"),
        uiOutput("height_info"),
        uiOutput("height_use_info"),
        conditionalPanel("input.height_method == 'field'",
          selectInput("height_field", L("Form of the model", "height_field"),
            c("Best fit (lowest residual error)" = "best",
              "Log-linear (log1)" = "log1", "Log-quadratic (log2)" = "log2",
              "Weibull" = "weibull", "Michaelis-Menten" = "michaelis")),
          hint("The model is fitted as a Bayesian model with brms, so that the",
            "uncertainty of its parameters is propagated to AGB. This needs a",
            "C++ toolchain, and can take several minutes.")),
        conditionalPanel("input.height_method == 'custom'",
          eqUI("height_custom", app_eq_what$height_custom,
            "a * D^b / (k + D^b)", "a = 57.1, b = 0.73, k = 21.79", sigma = 0.181,
            adv = c("vcov", "draws", "model")))),
      conditionalPanel("input.height_method != 'regional'",
        pvUI("height", "Height against diameter",
          note = uiOutput("pv_height_note", inline = TRUE))),
      card(card_header("Taper correction"),
        selectInput("taper_method", L("Diameters measured above 1.3 m", "taper_method"),
          c("Not corrected" = "none",
            "Cushman et al. (2021)" = "cushman2021",
            "Cushman et al. (2014), Barro Colorado Island only" = "cushman2014",
            "Another taper model" = "custom")),
        conditionalPanel("input.taper_method == 'custom'",
          eqUI("taper_custom", app_eq_what$taper_custom,
            "a + b1 * log(D) + b2 * log(HOM) + b3 * log(WD)",
            "a = 0.151, b1 = -0.025, b2 = -0.02, b3 = -0.021", link = FALSE,
            note = "d = D exp(-b (h - 1.3)). Logs are natural logs.", adv = "model")),
        conditionalPanel("input.taper_method == 'cushman2014' || input.taper_method == 'custom'",
          textAreaInput("taper_species", L("Species terms of the taper model (optional)", "taper_species"),
            "", width = "100%", rows = 3,
            placeholder = "One taxon name per line, e.g.\nCeiba pentandra = 0.0495")),
        uiOutput("taper_info"),
        conditionalPanel("input.taper_method != 'none'",
          plotOutput("pv_taper", height = "300px"))),
      pageFoot("height", "Estimate heights")),

    nav_panel_hidden("agb",
      h3("Biomass allometry"),
      fileNote("agb"),
      card(
        radioButtons("agb_method", L("Allometry of the site", "agb_method"),
          c("Chave et al. (2014)" = "regional", "Another allometry" = "custom"),
          width = "100%"),
        conditionalPanel("input.agb_method == 'custom'",
          eqUI("agb_custom", app_eq_what$agb_custom,
            "a * (WD * D^2 * H)^b", "a = 0.0632, b = 0.976", sigma = 0.357, units = TRUE,
            adv = c("vcov", "draws", "model"),
            note = paste("With a log-normal error the formula gives the median AGB.",
              "Many published coefficients include the correction exp(sigma^2 / 2):",
              "give the coefficient without it. An allometry which uses H needs",
              "a height-diameter model, chosen on the Height page."))),
        checkboxInput("stem_allometry",
          L("Stems use the allometry named in the agb_allometry column of the stem table",
            "stem_allometry"), FALSE, width = "100%"),
        uiOutput("allom_list"),
        conditionalPanel("input.stem_allometry", uiOutput("allom_inputs")),
        radioButtons("multi_stem_method", L("Multi-stemmed trees", "multi_stem_method"),
          c("One estimate per stem" = "stem",
            "One estimate per tree, from its equivalent diameter" = "equivalent"),
          width = "100%"),
        uiOutput("multi_info")),
      conditionalPanel("input.agb_method == 'custom' || input.stem_allometry",
        pvUI("agb", "Allometries compared")),
      pageFoot("agb", "Estimate stem biomass")),

    nav_panel_hidden("quad",
      h3("Plots and quadrats"),
      fileNote("quad"),
      card(card_header("Quadrats"),
        layout_columns(col_widths = c(4, 4, 4),
          numericInput("quad_dim_x", L("Quadrat width, x (m)", "quad_dim", req = TRUE), 50, min = 1),
          numericInput("quad_dim_y", Req("Quadrat length, y (m)"), 50, min = 1),
          # A percentage on the page, a proportion in param.yaml
          numericInput("quad_grid_tol", L("Largest share of a plot left outside the quadrat grid (%)", "quad_grid_tol", req = TRUE),
            10, min = 0, max = 100, step = 5)),
        radioButtons("quad_origin", L("Alignment of the quadrat grid in each plot", "quad_origin"),
          c("Centred" = "centre", "From the origin corner" = "corner",
            "Offset from the origin corner" = "offset"), inline = TRUE),
        conditionalPanel("input.quad_origin == 'offset'",
          layout_columns(col_widths = c(4, 4),
            numericInput("quad_origin_x", "Offset x (m)", 0, min = 0),
            numericInput("quad_origin_y", "Offset y (m)", 0, min = 0))),
        uiOutput("quad_fit_info"),
        numericInput("outside_max_dist_m",
          L("Stems outside the grid are kept within this distance of a quadrat (m)", "outside_max_dist_m"), 0, min = 0),
        uiOutput("outside_info")),
      pvUI("quad", "Quadrat grid in each plot",
        paste("Blue: quadrats. Orange: strips of the plot which are in no quadrat.",
          "Drawn from the relative coordinates of the plot corners, before the",
          "plot is fitted to its GNSS coordinates."), height = "auto"),
      card(card_header("Plot polygons"),
        radioButtons("polygon_method", L("Fit of each plot to its GNSS points", "polygon_method"),
          c("Procrustes: rotation and translation, keeps the plot dimensions" = "procrustes",
            "Affine: also allows scaling and shear" = "affine",
            "Exact: use the GNSS coordinates of the corner points" = "exact"), width = "100%"),
        numericInput("corner_outlier_dist_m",
          L("GNSS points further than this from their fitted position are outliers (m)", "corner_outlier_dist_m"), 10, min = 0.1),
        uiOutput("outlier_info"),
        uiOutput("pv_poly_group"),
        plotOutput("pv_poly", height = "auto"),
        hint("The GNSS points of each plot, and the plot polygon fitted to them by each",
          "method, as drawn by BIOMASS::check_plot_coords(). The method chosen above has",
          "the thick line. Outliers are those of the method",
          "chosen. Coordinates are in metres from the centre of the plot."),
        radioButtons("corner_error", L("Error of GNSS coordinates, propagated to quadrat area", "corner_error"),
          c("None" = "none", "Estimated from the fit of the plot polygons" = "residual",
            "RMS errors reported by the GNSS receiver" = "rms",
            "A standard deviation" = "sd"), width = "100%"),
        conditionalPanel("input.corner_error == 'sd'",
          numericInput("corner_error_sd", "Standard deviation (m)", 1, min = 0)),
        uiOutput("corner_error_info")),
      pageFoot("quad", "Fit plots and make quadrats")),

    nav_panel_hidden("mc",
      h3("Uncertainty"),
      fileNote("mc"),
      p("Errors in diameter, wood density, height and the allometry are",
        "propagated to quadrat AGB density by Monte Carlo simulation."),
      card(
        radioButtons("diam_error", L("Diameter measurement error", "diam_error"),
          choiceNames = list(
            a("Chave et al. (2004)", href = "https://doi.org/10.1098/rstb.2003.1425",
              target = "_blank", rel = "noopener"),
            "Estimated from repeat measurements", "A standard deviation", "None"),
          choiceValues = c("chave2004", "field", "sd", "none"), width = "100%"),
        conditionalPanel("input.diam_error == 'sd'",
          numericInput("diam_error_sd", "Standard deviation (cm)", 0.5, min = 0.01)),
        uiOutput("diam_note"),
        conditionalPanel("input.diam_error == 'field'",
          div(class = "eq-box",
            strong("Diameter measurement error in the repeat measurements"),
            hint("Repeat measurements are given in the table of repeat diameter ",
              "measurements on the Data page: stems measured a second time, independently, ",
              "at the same point of measurement and within a year of the first measurement, not ",
              "the measurements of another census. At least 30 usable pairs are needed."),
            uiOutput("diam_fit"),
            plotOutput("pv_diam_error", height = "340px"),
            hint("Each point is a stem measured twice. The error model is estimated ",
              "again, in the same way, when the step is run."))),
        radioButtons("unmapped_method", L("Trees without coordinates", "unmapped_method"),
          c("Exclude them from AGB density" = "exclude",
            "Place them at random in their subplot or plot in each simulation" = "random"),
          width = "100%"),
        uiOutput("unmapped_info")),
      card(card_header("Crown-distributed AGB"),
        radioButtons("crown_method", L("AGB of each tree", "crown_method"),
          c("In the quadrat containing its stems" = "none",
            "Spread over crown area, estimated from crown area allometry" = "custom"),
          width = "100%"),
        conditionalPanel("input.crown_method == 'custom'",
          eqUI("crown_custom", app_eq_what$crown_custom,
            "a * D^b", "a = 0.57, b = 1.34", sigma = 0.549, adv = "model"))),
      checkboxInput("preview_nsim",
        L("Preview with 50 simulations, which is faster. The full run always uses all simulations", "preview_nsim"), TRUE,
        width = "100%"),
      pageFoot("mc", "Propagate errors")),

    nav_panel_hidden("run",
      h3("Review and run"),
      p("These are the parameters of the run. The full run deletes the outputs",
        "of the previews, and runs every step from the start, exactly as it",
        "runs without the app."),
      uiOutput("yaml_path"),
      verbatimTextOutput("yaml"),
      div(class = "page-foot",
        actionButton("save_yaml", "Save param.yaml", class = "btn-outline-primary"),
        downloadButton("dl_yaml", "Download param.yaml", class = "btn-outline-primary"),
        actionButton("go_run", "Run the full pipeline", class = "btn-primary")),
      uiOutput("repro"),
      div(class = "page-foot",
        actionButton("back_run", "Back", class = "btn-outline-secondary"))),

    nav_panel_hidden("results",
      h3("Results"),
      uiOutput("results"))
  ),

  card(card_header("Run log"),
    uiOutput("run_msg"),
    uiOutput("cancel_ui"),
    accordion(open = FALSE, accordion_panel("Full log",
      div(class = "run-log", textOutput("log")))))
)

# Server ----

server <- function(input, output, session) {

  # shiny runs the app in ./app. Paths of the parameters file are relative to
  # the workspace, and the code is read from `app_root`
  setwd(app_ws)

  rv <- reactiveValues(
    # Workspace, see `wsSet()`
    ws = app_ws,
    page = "data",
    # Parameters of a parameters file which was loaded
    base = NULL,
    # Inputs which still show the mark of a value filled from that file
    file_left = character(0),
    # Tables to upload: path and name of each file
    up = list(),
    # Process of the run, its log file, and what it runs
    proc = NULL, log_file = NULL, run = NULL, eq_file_tick = 0, eq_file_err = list(),
    # "idle", "running", "ok", "error" or "cancelled"
    state = "idle",
    log = character(0),
    # Directories filled in from the IDs
    rm = list(), auto_dir = list(), auto_id = list(), plot_ids = NULL, example = FALSE,
    # Directory of the raw tables, mapping and flags of tables which were
    # formatted from raw tables, kept with the tables. See ./raw_ui.R
    raw_src = NULL,
    # Last step which finished, with the parameters it used
    step_done = NULL, p_done = NULL,
    # Has the full run finished, with these parameters?
    full_done = FALSE,
    # Changes when the data are saved, to refresh what depends on them
    data_tick = 0, res_tick = 0)

  ## Navigation ----

  goPage <- function(id) {
    rv$page <- id
    nav_select("page", id, session = session)
    session$sendCustomMessage("page_top", list())
  }
  pageDone <- function(id) {
    s <- app_pages[[id]]$step
    if (id == "results") {
      return(isTRUE(rv$full_done))
    }
    if (id == "data") {
      return(dataReady())
    }
    if (is.null(s) || is.null(rv$step_done)) {
      return(FALSE)
    }
    if (id == "run") {
      return(isTRUE(rv$full_done))
    }
    match(rv$step_done, app_step_order) >= match(s, app_step_order)
  }
  output$nav <- renderUI({
    ff <- fromFile()
    tagList(lapply(seq_along(app_pages), function(i) {
      id <- names(app_pages)[i]
      # The pages to format raw tables are part of the Data page
      tags$a(class = paste("step-link",
        if (rv$page == id || (id == "data" && rv$page == "raw")) "active"), href = "#",
        onclick = sprintf(
          "Shiny.setInputValue('nav_to', '%s', {priority: 'event'}); return false;", id),
        span(class = "step-mark",
          if (pageDone(id)) "\u2713" else
            if (isTRUE(ff[id])) "\u25cf" else paste0(i, ".")),
        app_pages[[id]]$title,
        if (isTRUE(ff[id]) && !pageDone(id))
          tags$small(class = "text-muted", " from file"))
    }))
  })
  observeEvent(input$nav_to, goPage(input$nav_to))
  lapply(seq_along(app_pages), function(i) {
    id <- names(app_pages)[i]
    if (i > 1) {
      observeEvent(input[[paste0("back_", id)]], goPage(names(app_pages)[i - 1]))
    }
    if (i < length(app_pages)) {
      observeEvent(input[[paste0("next_", id)]], {
        if (id == "site" && is.null(paramNow(notify = TRUE, site_only = TRUE))) {
          return()
        }
        goPage(names(app_pages)[i + 1])
      })
    }
  })

  ## Parameters ----

  inputValues <- function() {
    v <- lapply(setNames(names(app_inputs), names(app_inputs)), function(i) input[[i]])
    # A percentage on the page, a proportion in param.yaml
    if (is.numeric(v$quad_grid_tol)) {
      v$quad_grid_tol <- v$quad_grid_tol / 100
    }
    eqValues <- function(prefix) {
      x <- lapply(setNames(names(app_eq_fields), names(app_eq_fields)),
        function(j) input[[paste0(prefix, "_", j)]])
      # A model which is typed has no file of a fitted model
      if (!identical(x$how, "model")) {
        x$model <- ""
        x$variables <- ""
      }
      x
    }
    for (i in app_eq) {
      v[[i]] <- eqValues(i)
    }
    # Allometries of stems, one set of inputs for each name, see `allomNeed()`
    need <- allomNeed()
    v$stem_allometry_custom <- lapply(setNames(seq_along(need), need), function(k) {
      eqValues(paste0("sac", k))
    })
    v$stem_allometry_names <- names(rv$allom)
    v$stem_allometry_builtin <- names(app_builtin_allom)
    v
  }

  # Parameters from the inputs, or NULL with a notification if a value is
  # not valid. `site_only` only checks the inputs of the Site and acquisition page
  paramNow <- function(notify = FALSE, site_only = FALSE) {
    tryCatch(appParamBuild(inputValues(), rv$base), error = function(e) {
      msg <- conditionMessage(e)
      site_msg <- grepl("site_id|acquisition_id|product_version|author|affiliation|license", msg)
      if (site_only && !site_msg) {
        return(list())
      }
      if (notify) {
        showNotification(appUserMsg(msg), type = "error", duration = 8)
      }
      NULL
    })
  }
  param <- reactive(paramNow())

  # Choose the workspace. Paths which start with ./ are relative to it, so
  # the app works in it, and it is kept for the next start of the app
  wsSet <- function(path) {
    path <- path.expand(trimws(path))
    if (!nzchar(path) || !grepl("^(/|[A-Za-z]:[/\\\\])", path)) {
      showNotification("Type the full path of the workspace folder, or choose it with Browse.",
        type = "warning", duration = 8)
      return(invisible(FALSE))
    }
    if (!dir.exists(path) && !dir.create(path, recursive = TRUE, showWarnings = FALSE)) {
      showNotification(paste("The folder could not be created:", path), type = "error")
      return(invisible(FALSE))
    }
    path <- normalizePath(path)
    app_ws <<- path
    setwd(path)
    dir.create(dirname(app_ws_file), recursive = TRUE, showWarnings = FALSE)
    try(writeLines(path, app_ws_file), silent = TRUE)
    rv$ws <- path
    updateTextInput(session, "workspace", value = path)
    showNotification(paste("Workspace:", path), type = "message")
    invisible(TRUE)
  }
  # The form can keep an old value after a reload
  updateTextInput(session, "workspace", value = app_ws)
  observeEvent(input$workspace_use, wsSet(input$workspace))
  observeEvent(input$workspace_browse, {
    path <- tryCatch(appDirChoose("Workspace folder", start = rv$ws), error = function(e) e)
    if (inherits(path, "error")) {
      showNotification(paste("A folder dialog could not be opened, so type",
        "the path of the folder in the box."), type = "warning", duration = 8)
    } else if (!is.null(path)) {
      wsSet(path)
    }
  })

  # Directories of the acquisition, from the inputs of the Site and
  # acquisition page alone. They must not follow the other pages: the tables
  # read from these directories decide which inputs other pages have, see
  # `allomNeed()`, so following every input can go round in circles
  dirs <- reactive({
    rv$ws
    p <- lapply(setNames(nm = c("site_id", "acquisition_id", "product_version", 
      "raw_dir", "out_dir")), function(i) trimws(input[[i]] %||% ""))
    if (!all(vapply(p[1:2], appIdOk, logical(1))) || !appVersionOk(p$product_version)) {
      return(NULL)
    }
    # The parameters file and the default output directory are named by the
    # version of the outputs
    d <- appDirs(p$site_id, p$acquisition_id, p$product_version)
    for (i in c("raw_dir", "out_dir")) {
      if (!nzchar(p[[i]])) {
        p[[i]] <- d[[i]]
      }
    }
    # Outputs are written to the output directory itself, as in ./00_param.R
    ver_dir <- p$out_dir
    c(d, list(indir = p$raw_dir, ver_dir = ver_dir,
      report_dir = file.path(ver_dir, "report"),
      fmt = file.path(d$acq_dir, "fmt.R")))
  })

  # Directories follow the IDs, unless the user has typed other directories
  idDirs <- reactive({
    rv$ws
    ids <- list(input$site_id, input$acquisition_id, trimws(input$product_version %||% ""))
    if (!all(vapply(ids[1:2], appIdOk, logical(1))) || !appVersionOk(ids[[3]])) {
      return(NULL)
    }
    appDirs(ids[[1]], ids[[2]], ids[[3]])
  })
  observe({
    d <- idDirs()
    req(d)
    for (i in c("raw_dir", "out_dir")) {
      now <- trimws(isolate(input[[i]]) %||% "")
      if (!nzchar(now) || identical(now, isolate(rv$auto_dir[[i]]))) {
        updateTextInput(session, i, value = d[[i]])
      }
      rv$auto_dir[[i]] <- d[[i]]
    }
  })
  # Until the IDs are valid the boxes are empty, and show the default
  # directory in grey, with the IDs which are known
  observe({
    ids <- list(input$site_id, input$acquisition_id)
    alt <- c("<site ID>", "<acquisition ID>")
    ids <- lapply(1:2, function(i) if (appIdOk(ids[[i]])) ids[[i]] else alt[i])
    ver <- trimws(input$product_version %||% "")
    d <- appDirs(ids[[1]], ids[[2]], if (appVersionOk(ver)) ver else "v1")
    for (i in c("raw_dir", "out_dir")) {
      updateTextInput(session, i, placeholder = d[[i]])
    }
  })
  # A directory which is emptied goes back to its default
  lapply(c("raw_dir", "out_dir"), function(i) {
    observeEvent(input[[i]], {
      d <- isolate(idDirs())
      if (!is.null(d) && !nzchar(trimws(input[[i]]))) {
        updateTextInput(session, i, value = d[[i]])
      }
    }, ignoreInit = TRUE)
  })

  # Choose a directory with the folder dialog of the computer
  lapply(c("raw_dir", "out_dir"), function(i) {
    observeEvent(input[[paste0(i, "_browse")]], {
      now <- trimws(input[[i]] %||% "")
      path <- tryCatch(appDirChoose(
        if (i == "raw_dir") "Folder where the uploaded tables are saved" else "Folder for the outputs",
        start = now), error = function(e) e)
      if (inherits(path, "error")) {
        showNotification(paste("A folder dialog could not be opened, so type",
          "the path of the folder in the box."), type = "warning", duration = 8)
      } else if (!is.null(path)) {
        updateTextInput(session, i, value = appDirRel(path, app_ws))
      }
    })
  })

  output$site_paths <- renderUI({
    d <- dirs()
    if (is.null(d)) {
      return(hint("Once the site and acquisition IDs are known, the files of the run are listed here."))
    }
    rv$data_tick
    out_dir <- d$ver_dir
    ver <- trimws(input$product_version %||% "")
    # Full path: a relative path is in the workspace
    full <- function(path) {
      if (grepl("^(/|~|[A-Za-z]:)", path)) path else file.path(rv$ws, sub("^\\./", "", path))
    }
    raw_found <- dir.exists(d$indir)
    raw_msg <- if (uploadMode() == "script") {
      tagList("The format script ", code(full(d$fmt)), " reads the raw data in ", code(full(d$indir), .noWS = "after"),
        if (raw_found) ", which was found." else ", which was not found.")
    } else if (raw_found) {
      tagList("The raw data directory ", code(full(d$indir)), " was found",
        tags$ul(class = "mb-0", lapply(names(app_tables), function(i) {
          x <- app_tables[[i]]
          found <- file.exists(file.path(d$indir, x$file))
          # Made by the format step from raw tables saved with their mapping
          from_raw <- !found && i %in% names(rawSaved(d$indir))
          up <- !is.null(rv$up[[i]])
          tags$li(class = if (found || from_raw) "text-success" else if (!up && x$required) "text-danger",
            if (found || from_raw) "\u2713 " else "\u2717 ", x$label, " (", code(x$file, .noWS = "outside"),
            if (from_raw && !up) tagList("): formatted from the raw tables, with ", code(app_raw_map))
            else if ((found || from_raw) && up) "): a new upload replaces it when the data are saved"
            else if (!found && up) "): uploaded, saved there when the data are saved"
            else if (!found && x$required) "): missing, required"
            else if (!found) "): not present, optional"
            else ")")
        })))
    } else {
      tagList("The raw data directory ", code(full(d$indir)), " was not found.",
        "Upload raw data tables below or set the raw data directory above.")
    }
    tagList(
      hint("Parameters file: ", code(full(d$p_file)), br(),
        "Tables read from: ", code(full(d$indir)), br(),
        "Outputs written to: ", code(full(d$ver_dir)), br(),
        "Output files are named with the output version ", code(gsub("_", "-", ver), .noWS = "after"),
        if (grepl("_", ver)) ", with its underscores as hyphens"),
      div(class = paste("alert py-2 mb-2", if (raw_found) "alert-secondary" else "alert-warning"),
        raw_msg),
      div(class = "alert alert-secondary py-2",
        "The output directory ", code(full(out_dir)),
        if (dir.exists(out_dir)) " was found."
        else " was not found, so will be created."))
  })

  # Fill the inputs with the values `v`, or only the inputs `ids`
  setInputs <- function(v, ids = NULL) {
    for (i in intersect(names(app_inputs), ids %||% names(app_inputs))) {
      val <- v[[i]]
      if (i == "quad_grid_tol" && is.numeric(val)) {
        val <- val * 100
      }
      switch(app_inputs[[i]],
        text = updateTextInput(session, i, value = val %||% ""),
        textarea = updateTextAreaInput(session, i, value = val %||% ""),
        numeric = updateNumericInput(session, i, value = val),
        checkbox = updateCheckboxInput(session, i, value = isTRUE(val)),
        radio = updateRadioButtons(session, i, selected = val),
        select = updateSelectInput(session, i, selected = val),
        selectize = {
          # The values of the file, until the page answers with them: the
          # observer of the stem table can run before it does
          gf_pending <<- list(val)
          updateSelectizeInput(session, i,
            choices = growthChoices(isolate(rv$growth_forms), val), selected = val)
        })
    }
    for (i in app_eq) {
      if (!is.null(v[[i]])) {
        for (j in names(app_eq_fields)) {
          val <- v[[i]][[j]]
          if (is.null(val)) {
            next
          }
          id <- paste0(i, "_", j)
          if (!is.null(ids) && !id %in% ids) {
            next
          }
          switch(app_eq_fields[[j]],
            text = updateTextInput(session, id, value = val),
            textarea = updateTextAreaInput(session, id, value = val),
            numeric = updateNumericInput(session, id, value = val),
            radio = updateRadioButtons(session, id, selected = val),
            select = updateSelectInput(session, id, selected = val))
        }
      }
    }
  }

  # Inputs filled from a parameters file are marked beside their label, see
  # the `file_mark` handler of the page. `value` is the value each was given,
  # `armed` the inputs which have taken that value, `n` counts the files
  file_mark <- new.env()
  file_mark$value <- list()
  file_mark$armed <- character(0)
  file_mark$n <- 0
  fileMark <- function(x) {
    file_mark$value <- x
    file_mark$armed <- character(0)
    file_mark$n <- file_mark$n + 1
    rv$file_left <- character(0)
    session$sendCustomMessage("file_mark", list(ids = as.list(names(x)), n = file_mark$n))
  }
  # The marks which the page could place
  observeEvent(input$file_marked, {
    if (identical(as.numeric(input$file_marked$n), as.numeric(file_mark$n))) {
      rv$file_left <- intersect(names(file_mark$value), unlist(input$file_marked$ids))
    }
  })
  # A mark is removed once the value is changed. The input first has to take
  # the value of the file, which happens after the page answers
  observe({
    left <- rv$file_left
    for (i in left) {
      same <- appSameValue(input[[i]], file_mark$value[[i]])
      if (same) {
        file_mark$armed <- union(file_mark$armed, i)
      } else if (i %in% file_mark$armed) {
        session$sendCustomMessage("file_unmark", list(i))
        rv$file_left <- setdiff(isolate(rv$file_left), i)
      }
    }
  })
  # Number of marked inputs, at the top of each page
  lapply(c("data", names(app_page_params)), function(pg) {
    out_id <- paste0("file_note_", pg)
    output[[out_id]] <- renderUI({
      n <- sum(appInputPage(rv$file_left) %in% pg)
      # Tables found through the file, on the Data page
      nt <- if (pg == "data") length(fileTables()) else 0
      if (n + nt == 0) {
        return(NULL)
      }
      what <- c(
        if (n > 0) paste0(n, if (n == 1) " field" else " fields", " on this page ",
          if (n == 1) "was" else "were", " filled from the uploaded parameters file"),
        if (nt > 0) paste0(nt, if (nt == 1) " table was" else " tables were",
          " found in the raw data directory named in ",
          if (n > 0) "it" else "the uploaded parameters file"))
      p(class = "text-muted small", paste0(paste(what, collapse = ", and "), ", marked "),
        span(class = "from-file", style = "margin-left: 0;", "param.yaml", .noWS = "after"),
        paste0(". The mark is removed when the value is changed",
          if (nt > 0) ", or the table is replaced or removed", "."))
    })
    outputOptions(output, out_id, suspendWhenHidden = FALSE)
  })

  # Fill the app from a parameters file. `label` is its name, for messages
  loadParam <- function(file, label) {
    p <- tryCatch(yaml::read_yaml(file), error = function(e) {
      showNotification(paste0("Could not read ", label, ": ", conditionMessage(e)),
        type = "error", duration = 12)
      NULL
    })
    if (is.null(p)) {
      return(invisible(FALSE))
    }
    chk <- appParamFileCheck(p)
    if (!is.null(chk$error)) {
      showNotification(paste0(label, " was not loaded. ", chk$error),
        type = "error", duration = 15)
      return(invisible(FALSE))
    }
    # Entries which are not valid are ignored, see `output$load_summary`
    p <- chk$p
    rv$base <- p
    rv$base_label <- label
    rv$base_check <- chk
    rv$step_done <- NULL
    rv$p_done <- NULL
    rv$full_done <- FALSE
    rv$up <- list()
    vals <- appParamValues(p)
    setInputs(vals)
    fileMark(appFromFile(p, vals))
    showNotification(paste("Loaded", label), type = "message")
    if (length(chk$ignored) > 0) {
      showNotification(paste0(length(chk$ignored), if (length(chk$ignored) == 1) 
        " entry of the file is" else " entries of the file are", 
        " not valid and ignored, see the list on the Data page."), 
        type = "warning", duration = 12)
    }
    invisible(TRUE)
  }
  observeEvent(input$load_upload, {
    loadParam(input$load_upload$datapath, input$load_upload$name)
  })
  # Remove the parameters file which was loaded. The inputs which still have
  # the values of the file go back to their defaults, and inputs changed
  # since keep their values. No file is deleted, and uploaded tables are kept
  observeEvent(input$load_rm, {
    left <- rv$file_left
    rv$base <- NULL
    rv$base_label <- NULL
    rv$base_check <- NULL
    fileMark(list())
    setInputs(appParamValues(appParamDefault()), ids = left)
    session$sendCustomMessage("file_reset", "load_upload")
    # Site and acquisition IDs which were emptied are taken from the plot
    # table again, if one was uploaded
    rv$data_tick <- rv$data_tick + 1
    showNotification("Removed the parameters file", type = "message")
  })

  # Pages whose choices are those of the file which was loaded
  fromFile <- reactive(appPageFromFile(param(), rv$base))

  # Are the data of the acquisition in place, so the run can start?
  dataReady <- function() {
    d <- dirs()
    if (is.null(d)) {
      return(FALSE)
    }
    if (uploadMode() == "script") {
      return(dir.exists(d$indir))
    }
    need <- names(app_tables)[vapply(app_tables, `[[`, logical(1), "required")]
    all(vapply(need, function(i) !is.null(tableFile(i)), logical(1)))
  }

  output$load_summary <- renderUI({
    req(rv$base)
    rv$data_tick
    chk <- rv$base_check
    ff <- fromFile()
    p <- param()
    d <- dirs()
    pages <- setdiff(names(ff), "site")
    changed <- pages[!ff[pages]]
    ready <- !is.null(p) && dataReady()
    div(class = "alert alert-success mb-0",
      strong(paste0("Loaded ", rv$base_label, ".")),
      actionLink("load_rm", "Remove", class = "btn btn-sm btn-outline-secondary ms-2 me-2 py-0",
        title = "Remove this parameters file"),
      "Pages marked ",
      span(class = "step-mark", "\u25cf"), " in the list on the left have been completed ",
      "using the choices in param.yaml.",
      tags$ul(class = "mb-2",
        if (is.null(p)) tags$li(class = "text-danger",
          "The Site and acquisition page still needs a value: ",
          tryCatch({
            appParamBuild(inputValues(), rv$base)
            ""
          }, error = function(e) appUserMsg(conditionMessage(e)))),
        if (!is.null(p) && !dataReady()) tags$li(
          "Skip to Review and run appears once the required tables are found, ",
          "see Workspace and data folders below."),
        if (length(changed) > 0) tags$li("You have changed: ",
          paste0(paste(vapply(app_pages[changed], `[[`, character(1), "title"), collapse = ", "), ".")),
        if (length(chk$added) > 0) tags$li("Not in the file, so set to their default: ",
          paste0(paste(chk$added, collapse = ", "), ".")),
        if (length(chk$ignored) > 0) tags$li(class = "text-danger",
          strong("Not valid, ignored: "), "these entries of the file are not used, ",
          "and are not written to the parameters file which the app saves.",
          tags$ul(lapply(names(chk$ignored), function(i) tags$li(code(i)))))),
      # Only once the data are in place, as the run needs them
      if (ready) actionButton("skip_run", "Skip to Review and run",
        class = "btn-success"))
  })
  observeEvent(input$skip_run, {
    if (is.null(paramNow(notify = TRUE))) {
      return()
    }
    if (!dataReady()) {
      goPage("data")
      showNotification("The choices are filled in. Only the data are needed.",
        type = "warning", duration = 8)
    } else {
      goPage("run")
    }
  })

  # Check the formula and parameters of a custom model as they are typed.
  # `id` is the prefix of its inputs, and `vars` the variables it can use
  eqCheck <- function(id, vars, sigma = TRUE) {
    output[[paste0(id, "_check")]] <- renderUI({
      formula <- input[[paste0(id, "_formula")]]
      req(!is.null(formula))
      adv <- function(i) trimws(input[[paste0(id, "_", i)]] %||% "")
      if (identical(input[[paste0(id, "_how")]], "model")) {
        if (!nzchar(adv("model"))) {
          return(NULL)
        }
        vp <- tryCatch(appPairsParse(adv("variables")), error = function(e) conditionMessage(e))
        if (is.character(vp)) {
          return(div(class = "alert alert-danger py-2", "The variables of the model ", vp))
        }
        return(div(class = "alert alert-info py-2", "The fitted model ", code(adv("model")),
          " is used, with the uncertainty of its parameters. ",
          "The file is read when the step is run."))
      }
      draws <- nzchar(adv("draws"))
      par <- if (draws) list() else tryCatch(appParseNamed(input[[paste0(id, "_parameters")]]),
        error = function(e) conditionMessage(e))
      problems <- if (is.character(par)) {
        par
      } else if (draws) {
        if (inherits(try(str2lang(formula), silent = TRUE), "try-error")) "The formula can't be read"
      } else {
        appEqCheck(formula, par, names(vars))
      }
      s <- input[[paste0(id, "_sigma")]]
      if (sigma && !draws && (is.null(s) || is.na(s) || s < 0)) {
        problems <- c(problems, "Give sigma, the residual standard deviation, 0 or more")
      }
      if (!draws && !is.character(par) && nzchar(adv("vcov"))) {
        vc <- tryCatch(appVcovParse(adv("vcov"), names(par)), error = function(e) conditionMessage(e))
        if (is.character(vc)) {
          problems <- c(problems, vc)
        }
      }
      if (draws && length(problems) == 0) {
        return(div(class = "alert alert-info py-2", "A file of parameter draws was uploaded: ",
          code(adv("draws"), .noWS = "after"), ". Each column of the file is a parameter of the ",
          "formula, and each row is one set of values of the parameters, e.g. a draw from ",
          "the posterior of a fitted model. These sets of values are used in place of the ",
          "values in the Parameters box above, so that the uncertainty of ",
          "the parameters is included in the estimates. The file is read when the step is run."))
      }
      if (length(problems) > 0) {
        return(div(class = "alert alert-danger py-2",
          if (length(problems) == 1) problems else tags$ul(class = "mb-0",
            lapply(problems, tags$li))))
      }
      div(class = "text-success small mb-2", "\u2713 The formula uses ",
        paste(intersect(names(vars), all.vars(str2lang(formula))), collapse = ", "),
        " and the parameters ", paste0(paste(names(par), collapse = ", "), "."),
        span(class = "text-muted", " Variables: ",
          paste0(paste0(names(vars), ", ", vars, collapse = "; "), ".")))
    })
  }
  lapply(app_eq, function(i) {
    eqCheck(i, app_eq_vars[[i]], sigma = i != "taper_custom")
  })

  # Files of a custom model: draws of its parameters, or a fitted model. An
  # upload is saved with the raw data, as the tables are, and its path goes in
  # the parameters file. `id` is the prefix of the inputs of the model, and
  # `name` gives the name of the saved file, e.g. agb_custom_draws.csv
  eq_file_ext <- c(draws = ".csv", model = ".rds")
  eq_file_done <- character(0)
  eqFile <- function(id, name = function() id) {
    if (id %in% eq_file_done) {
      return(invisible())
    }
    eq_file_done <<- c(eq_file_done, id)
    lapply(names(eq_file_ext), function(j) {
      key <- paste0(id, "_", j)
      observeEvent(input[[paste0(key, "_up")]], {
        f <- input[[paste0(key, "_up")]]
        d <- dirs()
        if (is.null(d)) {
          showNotification(paste("Give the Site ID and the Acquisition ID first,",
            "on the Site and acquisition page, so the file can be saved with the tables."),
            type = "error")
          return()
        }
        problem <- appEqFileCheck(f$datapath, j)
        if (!is.null(problem)) {
          rv$eq_file_err[[key]] <- paste0(f$name, ": ", problem)
          return()
        }
        rv$eq_file_err[[key]] <- NULL
        dest <- file.path(d$indir, paste0(gsub("[^A-Za-z0-9_.-]", "_", name()), "_", j,
          eq_file_ext[[j]]))
        dir.create(d$indir, showWarnings = FALSE, recursive = TRUE)
        file.copy(f$datapath, dest, overwrite = TRUE)
        rv$eq_file_tick <- rv$eq_file_tick + 1
        updateTextInput(session, key, value = dest)
      })
      observeEvent(input[[paste0(key, "_rm")]], {
        rv$eq_file_err[[key]] <- NULL
        updateTextInput(session, key, value = "")
      })
      output[[paste0(key, "_status")]] <- renderUI({
        rv$eq_file_tick
        path <- trimws(input[[key]] %||% "")
        err <- rv$eq_file_err[[key]]
        # Nothing is shown until a file is given
        if (is.null(err) && !nzchar(path)) {
          return(NULL)
        }
        div(class = "tab-status mb-3",
          if (!is.null(err)) div(class = "text-danger", "Not used: ", err),
          if (nzchar(path)) {
            tagList(
              div("Saved: ", code(path), " ",
                actionLink(paste0(key, "_rm"), "Remove")),
              if (!file.exists(path)) div(class = "text-danger",
                "This file does not exist. Upload it again."))
          })
      })
    })
  }
  lapply(app_eq, eqFile)

  ## Data ----

  # "script" if the acquisition has a format script written by hand, which
  # reads the raw data itself. Otherwise "app": tables are uploaded here
  uploadMode <- reactive({
    d <- dirs()
    if (!is.null(d) && file.exists(d$fmt) && !appFmtIsApp(d$fmt)) "script" else "app"
  })
  output$upload_mode <- reactive(uploadMode())
  outputOptions(output, "upload_mode", suspendWhenHidden = FALSE)

  output$data_mode <- renderUI({
    d <- dirs()
    if (is.null(d)) {
      return(NULL)
    }
    if (uploadMode() == "script") {
      div(class = "alert alert-info",
        "This acquisition has its own format script, ", code(d$fmt, .noWS = "after"),
        ", which reads the raw data in ", code(d$indir, .noWS = "after"),
        ". The app uses it, so there is nothing to upload. ",
        if (!dir.exists(d$indir)) strong("The raw data directory does not exist yet."))
    }
  })

  # Tables made from the raw tables which are saved in the raw data directory
  # with their mapping, see `appFmtRaw()` in ./fmt.R. Made once for each save
  raw_saved <- new.env()
  rawSaved <- function(indir) {
    f <- file.path(indir, app_raw_map)
    if (!file.exists(f)) {
      return(character(0))
    }
    key <- paste(indir, file.mtime(f))
    if (!identical(raw_saved$key, key)) {
      raw_saved$tabs <- tryCatch(appFmtRaw(indir, tempfile("raw_saved_")),
        error = function(e) character(0))
      raw_saved$key <- key
    }
    raw_saved$tabs
  }

  # Table to use: a new upload, the table saved in the raw data directory, or
  # the table made from the raw tables saved there
  tableFile <- function(i) {
    d <- dirs()
    if (!is.null(rv$up[[i]])) {
      return(list(path = rv$up[[i]]$path, name = rv$up[[i]]$name, new = TRUE))
    }
    # A saved table which the user removed, see `up_rm_`
    if (!is.null(d) && !isTRUE(rv$rm[[i]])) {
      f <- file.path(d$indir, app_tables[[i]]$file)
      if (file.exists(f)) {
        return(list(path = f, name = f, new = FALSE))
      }
      r <- rawSaved(d$indir)
      if (i %in% names(r)) {
        return(list(path = r[[i]], new = FALSE,
          name = paste0(app_tables[[i]]$file, ", formatted from the raw tables")))
      }
    }
    NULL
  }
  # Tables found in the raw data directory named in the parameters file which
  # was loaded, rather than uploaded or found in another directory
  fileTables <- reactive({
    rv$data_tick
    d <- dirs()
    if (is.null(rv$base) || is.null(d) || uploadMode() == "script" ||
      !appIsBaseRawDir(d$indir, rv$base)) {
      return(character(0))
    }
    Filter(function(i) {
      f <- tableFile(i)
      !is.null(f) && !f$new
    }, names(app_tables))
  })
  hasTable <- function(i) {
    rv$data_tick
    uploadMode() == "script" || !is.null(tableFile(i))
  }

  lapply(names(app_tables), function(i) {
    observeEvent(input[[paste0("up_", i)]], {
      f <- input[[paste0("up_", i)]]
      rv$up[[i]] <- list(path = f$datapath, name = f$name)
      rv$rm[[i]] <- NULL
    })
    # Remove a table: an upload is forgotten, and a table saved before is
    # deleted from the raw data directory when the data are next saved
    observeEvent(input[[paste0("up_rm_", i)]], {
      if (!is.null(rv$up[[i]])) {
        rv$up[[i]] <- NULL
        session$sendCustomMessage("file_reset", paste0("up_", i))
        if (length(rv$up) == 0) {
          rv$example <- FALSE
        }
      } else {
        rv$rm[[i]] <- TRUE
      }
      rv$data_tick <- rv$data_tick + 1
    })
    observeEvent(input[[paste0("up_keep_", i)]], {
      rv$rm[[i]] <- NULL
      rv$data_tick <- rv$data_tick + 1
    })
    output[[paste0("up_status_", i)]] <- renderUI({
      rv$data_tick
      f <- tableFile(i)
      if (is.null(f) && isTRUE(rv$rm[[i]])) {
        return(div(class = "tab-status text-warning-emphasis",
          "The saved table ", code(app_tables[[i]]$file), " will be deleted from the raw ",
          "data directory when the data are saved. ",
          actionLink(paste0("up_keep_", i), "Keep it")))
      }
      req(f)
      x <- tryCatch(appReadCsv(f$path), error = function(e) conditionMessage(e))
      if (is.character(x)) {
        return(div(class = "tab-status text-danger", "Could not read the file: ", x))
      }
      r <- appColReport(x, app_cols[[i]])
      need <- intersect(app_tables[[i]]$need, r$missing)
      if (i == "pt" && !all(c("longitude", "latitude") %in% names(x))) {
        need <- union(need, setdiff(
          c("rover_easting_utm_m", "rover_northing_utm_m", "crs_epsg"), names(x)))
      }
      extra <- setdiff(r$extra, if (i == "pt") c("longitude", "latitude"))
      many <- if (i == "plot") Filter(function(j) length(rv$plot_ids[[j]]) > 1,
        c("site_id", "acquisition_id"))
      div(class = "tab-status",
        lapply(many, function(j) div(class = "alert alert-danger py-2 mb-2",
          idMany(j, rv$plot_ids[[j]]))),
        div(if (f$new) "To save: " else "Saved: ", code(basename(f$name), .noWS = "after"),
          ", ", format(nrow(x), big.mark = ","), if (nrow(x) == 1) " row" else " rows",
          if (i %in% fileTables()) span(class = "from-file", `data-table` = i,
            title = "Found in the raw data directory named in the parameters file which was uploaded",
            "param.yaml"),
          actionLink(paste0("up_rm_", i), "Remove", class = "btn btn-sm btn-outline-secondary ms-2 py-0",
            title = "Remove this table")),
        if (length(need) > 0) div(class = "text-danger",
          "Missing columns which are needed: ", paste(need, collapse = ", ")),
        if (length(extra) > 0) div(class = "text-warning-emphasis",
          "Not in the template, not used: ", paste(extra, collapse = ", ")),
        if (length(setdiff(r$missing, need)) > 0) div(class = "text-muted",
          length(setdiff(r$missing, need)), " template columns not in the file will be empty"))
    })
  })

  # Site and acquisition IDs are taken from the plot table, unless the user
  # has typed other IDs
  observe({
    rv$data_tick
    f <- rv$up$plot$path
    req(f)
    x <- tryCatch(appReadCsv(f, na.strings = c("", "NA")), error = function(e) NULL)
    found <- lapply(c(site_id = "site_id", acquisition_id = "acquisition_id"), function(i) {
      val <- unique(trimws(x[[i]]))
      val[!is.na(val) & nzchar(val)]
    })
    for (i in names(found)) {
      val <- found[[i]]
      now <- trimws(isolate(input[[i]]) %||% "")
      if (length(val) == 1 && appIdOk(val) &&
        (!nzchar(now) || identical(now, isolate(rv$auto_id[[i]])))) {
        updateTextInput(session, i, value = val)
        rv$auto_id[[i]] <- val
      }
    }
    rv$plot_ids <- found
  })
  # One site and one acquisition are processed at a time
  idMany <- function(i, val) {
    label <- c(site_id = "site", acquisition_id = "acquisition")[[i]]
    paste0("The plot table has ", length(val), " values of ", i, ": ",
      paste(utils::head(val, 5), collapse = ", "), if (length(val) > 5) ", ...",
      ". The app processes one ", label, " at a time. Upload tables which hold a single ",
      label, ", with one run of the app for each.")
  }
  idNote <- reactive({
    found <- rv$plot_ids
    if (is.null(found)) {
      return(NULL)
    }
    label <- c(site_id = "site ID", acquisition_id = "acquisition ID")
    lapply(names(found), function(i) {
      val <- found[[i]]
      now <- trimws(input[[i]] %||% "")
      if (length(val) == 0) {
        div(class = "text-warning-emphasis", "The plot table has no ", code(i, .noWS = "after"),
          if (nzchar(now)) tagList(": ", code(now), " is used.")
          else tagList(". Enter the ", label[[i]], " above."))
      } else if (length(val) > 1) {
        div(class = "alert alert-danger py-2", idMany(i, val))
      } else if (!appIdOk(val)) {
        div(class = "text-danger", "The ", code(i), " of the plot table, ", code(val, .noWS = "after"),
          ", has characters other than letters, numbers and hyphens.")
      } else if (identical(now, val)) {
        div(class = "text-success", "\u2713 The ", label[[i]], " is ", code(val, .noWS = "after"),
          ", as in the plot table.")
      } else {
        div(class = "text-warning-emphasis", "The plot table has ", code(i), " ",
          code(val, .noWS = "after"), ". You have entered ", code(now, .noWS = "after"), ". Check this value is correct.")
      }
    })
  })
  output$email_check <- renderUI({
    e <- trimws(input$author_email %||% "")
    if (nzchar(e) && !appEmailOk(e)) {
      div(class = "text-danger small mb-2",
        "The email is not an email address, e.g. name@institute.org")
    }
  })
  output$id_note <- renderUI(div(class = "small mb-3", idNote()))
  output$version_note <- renderUI({
    ver <- trimws(input$product_version %||% "")
    if (!nzchar(ver)) {
      div(class = "text-danger small mb-2", "Enter a name for this version of the outputs, e.g. v1.")
    } else if (!appVersionOk(ver)) {
      div(class = "text-danger small mb-2",
        "The output version has characters other than letters, numbers, hyphens and underscores.")
    }
  })

  # Tables formatted from raw tables are used as uploads are, see ./raw_ui.R
  observeEvent(input$raw_open, goPage("raw"))
  rawServer("raw",
    onDone = function(res) {
      for (i in names(res$tables)) {
        rv$up[[i]] <- list(path = res$tables[[i]], raw = TRUE,
          name = paste0(basename(res$tables[[i]]), ", formatted from the raw tables"))
        rv$rm[[i]] <- NULL
      }
      rv$raw_src <- res$source
      rv$raw_made <- names(res$tables)
      rv$example <- FALSE
      rv$data_tick <- rv$data_tick + 1
      goPage("data")
      showNotification(paste0("The formatted tables are listed on this page: ",
        paste(vapply(app_tables[names(res$tables)], `[[`, character(1), "label"),
          collapse = ", "), "."), type = "message", duration = 10)
    },
    onBack = function() goPage("data"), cols = app_cols)
  output$raw_note <- renderUI({
    req(rv$raw_src)
    div(class = "tab-status text-success mt-2", "Tables formatted from raw tables are ",
      "listed below. The raw tables, the mapping and the flags of the checks are saved ",
      "in the raw data directory, and the tables are formatted from them each time the ",
      "data are processed, into the folder ", code("fmt"), " of the outputs.")
  })

  observeEvent(input$example, {
    rv$raw_src <- NULL
    for (i in names(app_example)) {
      f <- file.path(app_example_dir, app_example[[i]])
      if (file.exists(f)) {
        rv$up[[i]] <- list(path = f, name = app_example[[i]])
      }
    }
    rv$example <- TRUE
    showNotification(paste("Example data: one 25 ha plot with 5000 stems.",
      "Every table is filled, with repeat diameter measurements of 250 stems",
      "and the bounds of the field subplots. Its taxonomic names are already",
      "matched to World Flora Online, so it runs without an internet connection."),
      type = "message", duration = 10)
  })

  output$templates <- downloadHandler(
    filename = "geo-trees_INV_L0_templates.zip",
    content = function(file) {
      tmp <- file.path(tempfile(), "templates")
      dir.create(tmp, recursive = TRUE)
      for (i in names(app_tables)) {
        # An empty table with the columns of the template, and the
        # description of each column
        x <- as.data.frame(setNames(
          replicate(nrow(app_cols[[i]]), character(0), simplify = FALSE),
          app_cols[[i]]$column_name))
        write.csv(x, file.path(tmp, app_tables[[i]]$file), row.names = FALSE)
        write.csv(app_cols[[i]], file.path(tmp, sub("\\.csv$", "_columns.csv",
          app_tables[[i]]$file)), row.names = FALSE)
      }
      file.copy(file.path(app_root, "templates", "stem_codes.csv"), tmp)
      zip::zipr(file, tmp)
    })

  # Save uploaded tables to the raw data directory, and write the format
  # script of the acquisition. TRUE if the data are ready to process
  saveData <- function(d, replace = FALSE) {
    if (uploadMode() == "script") {
      if (!dir.exists(d$indir)) {
        showNotification(paste("Raw data directory not found:", d$indir), type = "error")
        return(FALSE)
      }
      return(TRUE)
    }
    if (!is.null(rv$up$plot)) {
      for (i in names(rv$plot_ids)) {
        if (length(rv$plot_ids[[i]]) > 1) {
          showNotification(idMany(i, rv$plot_ids[[i]]), type = "error", duration = 12)
          goPage("data")
          return(FALSE)
        }
      }
    }
    need <- names(app_tables)[vapply(app_tables, `[[`, logical(1), "required")]
    need <- need[vapply(need, function(i) is.null(tableFile(i)), logical(1))]
    if (length(need) > 0) {
      showNotification(paste("Upload the tables which are needed first:",
        paste(vapply(app_tables[need], `[[`, character(1), "label"), collapse = ", ")),
        type = "error")
      goPage("data")
      return(FALSE)
    }
    new <- names(rv$up)
    # Tables formatted from raw tables are not saved: the raw tables and their
    # mapping are, and the format step makes the tables from them
    from_raw <- new[vapply(rv$up[new], function(u) isTRUE(u$raw), logical(1))]
    direct <- setdiff(new, from_raw)
    raw_files <- if (length(from_raw) > 0 && !is.null(rv$raw_src)) {
      list.files(rv$raw_src, full.names = TRUE)
    } else {
      character(0)
    }
    tabFile <- function(i) {
      file.path(d$indir, vapply(app_tables[i], `[[`, character(1), "file"))
    }
    dest <- c(tabFile(direct), file.path(d$indir, basename(raw_files)))
    src <- c(vapply(rv$up[direct], `[[`, character(1), "path"), raw_files)
    changed <- file.exists(dest) & tools::md5sum(dest) != tools::md5sum(src)
    # Saved tables which were removed on the Data page
    removed <- setdiff(names(rv$rm), new)
    gone <- tabFile(removed)
    gone <- gone[file.exists(gone)]
    # Saved tables in the GEO-TREES format which the raw tables now replace
    stale <- tabFile(from_raw)
    stale <- stale[file.exists(stale)]
    # Tables which the mapping makes, and which are not wanted
    skip <- c(setdiff(if (length(from_raw) > 0) rv$raw_made, new),
      intersect(removed, names(rawSaved(d$indir))))
    if (length(stale) > 0 && !replace) {
      changed <- c(changed, rep(TRUE, length(stale)))
      dest <- c(dest, stale)
    }
    if ((any(changed) || length(gone) > 0) && !replace) {
      # Ask before replacing or deleting tables of an earlier upload
      showModal(modalDialog(title = if (any(changed)) "Replace the saved tables?" else
          "Delete the saved tables?",
        if (any(changed)) tagList(
          p("These tables were saved in ", code(d$indir),
          " before, and the files uploaded now are different:"),
          tags$ul(lapply(basename(dest[changed]), tags$li))),
        if (length(gone) > 0) tagList(
          p("These tables were removed on the Data page, and will be deleted from ",
            code(d$indir, .noWS = "after"), ":"),
          tags$ul(lapply(basename(gone), tags$li))),
        p("This is fine while the data are still being prepared. If ",
          "outputs made from the earlier tables are in use, cancel, and set a ",
          "new raw data directory under Workspace and data folders on the Data page instead, e.g. L0/v2, so those outputs ",
          "can still be reproduced."),
        footer = tagList(modalButton("Cancel"),
          actionButton("replace_ok", if (any(changed)) "Replace them" else "Delete them",
            class = "btn-primary"))))
      return(NA)
    }
    dir.create(d$indir, showWarnings = FALSE, recursive = TRUE)
    # The example data come with their matches to World Flora Online, which
    # start the cache of the run, kept with its outputs, see ../01_taxa.R
    wfo <- appWfoPath(d$indir, d$ver_dir, seed = TRUE)
    # A cache without matches, e.g. left by a run without an internet
    # connection, is replaced
    wfo_empty <- !file.exists(wfo) || sum(nzchar(trimws(readLines(wfo, n = 5, warn = FALSE)))) < 2
    if (isTRUE(rv$example) && wfo_empty && file.exists(app_example_wfo)) {
      dir.create(dirname(wfo), showWarnings = FALSE, recursive = TRUE)
      file.copy(app_example_wfo, wfo, overwrite = TRUE)
    }
    if (length(c(gone, stale)) > 0) {
      file.remove(c(gone, stale))
    }
    rv$rm <- list()
    if (length(new) > 0 || length(gone) > 0 || length(skip) > 0) {
      file.copy(src, dest, overwrite = TRUE)
      if (length(from_raw) > 0) {
        rv$raw_src <- NULL
      }
      # Tables of the mapping which were removed on the Data page are no
      # longer made from the raw tables
      map_file <- file.path(d$indir, app_raw_map)
      if (length(skip) > 0 && file.exists(map_file)) {
        map <- rawMapRead(map_file)
        map$skip <- as.list(union(unlist(map$skip), skip))
        rawMapWrite(map, map_file)
      }
      rv$up <- list()
      # The data changed, so every step is run again
      rv$step_done <- NULL
      rv$full_done <- FALSE
    }
    dir.create(d$acq_dir, showWarnings = FALSE, recursive = TRUE)
    writeLines(app_fmt_script, d$fmt)
    rv$data_tick <- rv$data_tick + 1
    TRUE
  }

  # The stem table: the upload or the table saved in the raw data directory,
  # or, for an acquisition with its own format script, the formatted table
  stemFile <- function() {
    d <- dirs()
    if (uploadMode() == "app") {
      f <- tableFile("stem")
      return(if (is.null(f)) NULL else f$path)
    }
    f <- if (!is.null(d)) file.path(d$ver_dir, "fmt", "stem.csv")
    if (!is.null(f) && file.exists(f)) f else NULL
  }

  gf_pending <- NULL
  observeEvent(input$growth_form_exclude, {
    gf_pending <<- NULL
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # Values of growth_form and agb_allometry in the stem table
  observe({
    rv$data_tick
    rv$res_tick
    f <- tryCatch(stemFile(), error = function(e) NULL)
    x <- if (!is.null(f)) tryCatch(appReadCsv(f, na.strings = c("", "NA")),
      error = function(e) NULL)
    vals <- function(col) {
      y <- if (is.null(x)) NULL else trimws(x[[col]])
      y[!is.na(y) & nzchar(y)]
    }
    gf <- unique(vals("growth_form"))
    sel <- if (!is.null(gf_pending)) gf_pending[[1]] else isolate(input$growth_form_exclude)
    updateSelectizeInput(session, "growth_form_exclude",
      choices = growthChoices(gf, sel), selected = sel)
    rv$growth_forms <- gf
    rv$stem_known <- !is.null(x)
    al <- table(vals("agb_allometry"))
    rv$allom <- setNames(as.integer(al), names(al))
    rv$codes <- if (!is.null(x) && !is.null(x$code)) x$code
  })

  # The codes of the stem table, with what is done with their stems
  output$code_list <- renderUI({
    if (!isTRUE(rv$stem_known)) {
      return(hint(paste0("The codes of the stem table are listed here once it is uploaded",
        if (uploadMode() == "script") ", or the data are checked", ".")))
    }
    if (is.null(rv$codes)) {
      return(NULL)
    }
    x <- appStemCodes(rv$codes, isTRUE(input$include_broken))
    tagList(
      h6("Code combinations found in stem table"),
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th("code in the stem table"), tags$th("Stem records"),
          tags$th("What is done with them"))),
        tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(
          class = if (nzchar(x$unknown[i])) "table-warning",
          tags$td(if (nzchar(x$code[i])) code(x$code[i]) else em("empty")),
          tags$td(format(x$n_stem[i], big.mark = ",")),
          tags$td(x$use[i], if (nzchar(x$unknown[i])) tagList(br(), 
            span(class = "text-danger", "Not a code: ", x$unknown[i]))))))))
  })

  # Problems of the codes, shown below the panel, which is closed at first
  output$code_warn <- renderUI({
    if (!isTRUE(rv$stem_known)) {
      return(NULL)
    }
    if (is.null(rv$codes)) {
      return(div(class = "alert alert-danger py-2", "The stem table has no ", code("code"),
        " column, so no stem can be used."))
    }
    x <- appStemCodes(rv$codes, isTRUE(input$include_broken))
    bad <- x[nzchar(x$unknown), , drop = FALSE]
    tagList(
      if (nrow(bad) > 0) div(class = "alert alert-warning py-2",
        strong(format(sum(bad$n_stem), big.mark = ","), " stem records"), 
        " have letters which are not codes: ", 
        paste0(paste(unique(unlist(strsplit(bad$unknown, ", "))), collapse = ", "), 
        ". They are ignored, so check that these stems are coded as you mean, see "),
        "\"How stem codes are used\" above."),
      if (sum(x$n_stem[x$included]) == 0) div(class = "alert alert-danger py-2",
        "No stem has both ", code("A"), " and ", code("S", .noWS = "after"), 
        ", so no stem would count in AGB density."))
  })

  # Allometries of stems which are defined in the app: those the stem table
  # names which are not built in, and equations of the parameters file
  allomNeed <- reactive({
    base <- rv$base$stem_allometry_custom
    sort(union(names(base),
      appAllomMissing(names(rv$allom), names(app_builtin_allom), character(0))))
  })

  output$allom_list <- renderUI({
    al <- rv$allom
    if (!isTRUE(rv$stem_known)) {
      return(hint("The values of agb_allometry are listed here once the stem ",
        paste0("table is uploaded", if (uploadMode() == "script") ", or the data are checked", ".")))
    }
    if (length(al) == 0) {
      return(info("No stem in the stem table has a value in agb_allometry, ",
        "so this choice has no effect: every stem uses the allometry of the site."))
    }
    need <- allomNeed()
    base <- rv$base$stem_allometry_custom
    status <- vapply(names(al), function(i) {
      if (i == "chave2014") "Chave et al. (2014)"
      else if (i %in% names(app_builtin_allom)) paste("Built in:", app_builtin_allom[[i]])
      else if (i %in% need) "Defined below"
      else "Not defined"
    }, character(1))
    tagList(
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th("agb_allometry in the stem table"),
          tags$th("Stems"), tags$th("Allometry"))),
        tags$tbody(lapply(names(al), function(i) tags$tr(
          tags$td(code(i)), tags$td(format(al[[i]], big.mark = ",")),
          tags$td(status[[i]]))))),
      hint("Stems without a value use the allometry of the site."),
      if (!isTRUE(input$stem_allometry)) div(class = "alert alert-warning py-2",
        "These values are not used unless the box above is ticked."))
  })

  output$allom_inputs <- renderUI({
    need <- allomNeed()
    if (length(need) == 0) {
      return(NULL)
    }
    base <- isolate(rv$base$stem_allometry_custom)
    tagList(
      h6("Allometries the stem table names, which are not built in"),
      lapply(seq_along(need), function(k) {
        b <- base[[need[k]]]
        id <- paste0("sac", k)
        eqCheck(id, app_eq_vars$agb_custom)
        eqFile(id, function() allomNeed()[k])
        div(strong(code(need[k])),
          eqUI(id, app_eq_what$agb_custom,
            b$formula %||% "", appFormatNamed(b$parameters),
            sigma = b$sigma %||% NA, units = TRUE,
            sel_link = b$link %||% "log", sel_units = b$units %||% "kg",
            reference = b$reference %||% "", adv = c("vcov", "draws", "model"),
            vcov = appVcovFormat(b$vcov, names(b$parameters)), draws = b$draws %||% "",
            model = b$model %||% "", variables = appPairsFormat(b$variables, "; ")))
      }))
  })
  outputOptions(output, "allom_inputs", suspendWhenHidden = FALSE)

  ## Figures of the effect of choices ----

  # A table of the acquisition, to draw from: the upload or the table saved in
  # the raw data directory, or, for an acquisition with its own format script,
  # the formatted table
  pvTable <- function(i) {
    rv$data_tick
    rv$res_tick
    d <- dirs()
    f <- if (uploadMode() == "app") {
      tableFile(i)$path
    } else if (!is.null(d)) {
      file.path(d$ver_dir, "fmt", app_tables[[i]]$out)
    }
    if (is.null(f) || !file.exists(f)) {
      return(NULL)
    }
    tryCatch(appReadCsv(f, na.strings = c("", "NA")), error = function(e) NULL)
  }
  pvStem <- reactive(pvTable("stem"))
  pvDiamMax <- reactive({
    x <- pvStem()
    d <- if (!is.null(x)) suppressWarnings(as.numeric(x$diam_cm))
    if (is.null(d) || all(is.na(d))) NULL else max(d, na.rm = TRUE)
  })
  # A custom model as typed, or NULL if it is not valid
  pvEq <- function(id, vars) {
    formula <- input[[paste0(id, "_formula")]]
    par <- tryCatch(appParseNamed(input[[paste0(id, "_parameters")]]),
      error = function(e) NULL)
    # A fitted model, or a file of draws, is not read here
    other <- input[[paste0(id, "_draws")]] %||% ""
    if (is.null(formula) || is.null(par) || nzchar(trimws(other)) ||
      identical(input[[paste0(id, "_how")]], "model") ||
      length(appEqCheck(formula, par, names(vars))) > 0) {
      return(NULL)
    }
    list(formula = formula, parameters = par, sigma = input[[paste0(id, "_sigma")]],
      link = input[[paste0(id, "_link")]], units = input[[paste0(id, "_units")]])
  }
  pvNeedData <- function(x) {
    if (is.null(x)) {
      appPvEmpty("Upload the tables on the Data page to see this figure.")
    }
    !is.null(x)
  }

  # The minimum diameter can't be below the measurement threshold of a plot
  output$diam_min_note <- renderUI({
    plot <- pvTable("plot")
    d <- input$agbd_diam_min_cm
    req(plot, !is.null(d), !is.na(d))
    thr <- suppressWarnings(as.numeric(plot$meas_diam_min_cm))
    above <- !is.na(thr) & thr > d
    if (!any(above)) {
      return(NULL)
    }
    by_thr <- split(as.character(plot$plot_id[above]), thr[above])
    div(class = "alert alert-warning py-2",
      "This is smaller than the measurement threshold (meas_diam_min_cm) of ",
      if (all(above)) "every plot" else paste(sum(above), "of", length(thr), "plots"),
      " in the plot table: ",
      paste0(paste(vapply(names(by_thr), function(i) {
        ids <- by_thr[[i]]
        paste0(i, " cm in ", paste(utils::head(ids, 4), collapse = ", "),
          if (length(ids) > 4) paste0(" and ", length(ids) - 4, " more"))
      }, character(1)), collapse = "; "),
      ". Smaller stems were not measured there, so the threshold of the plot is used for ",
      if (sum(above) == 1) "that plot" else "those plots", "."))
  })

  output$pv_stems <- renderPlot({
    stem <- pvStem()
    if (pvNeedData(stem)) {
      appPreviewStems(stem, pvTable("plot"), input$agbd_diam_min_cm,
        input$include_broken, input$growth_form_exclude)
    }
  }, res = 96)

  pvHeightMeas <- reactive({
    h <- pvTable("height")
    stem <- pvStem()
    cols <- c("diam_cm", "height_m")
    rbind(if (!is.null(h) && all(cols %in% names(h))) h[cols],
      if (!is.null(stem) && all(cols %in% names(stem))) stem[cols])
  })
  output$pv_height <- renderPlot({
    eq <- if (input$height_method == "custom") pvEq("height_custom", app_eq_vars$height_custom)
    if (input$height_method == "custom" && is.null(eq) &&
      !identical(input$height_custom_how, "model") &&
      !nzchar(trimws(input$height_custom_draws %||% ""))) {
      return(appPvEmpty("The figure is drawn once the formula and its parameters are valid."))
    }
    if (input$height_method == "custom" && is.null(eq)) {
      return(appPvEmpty("A fitted model, or an equation with a file of draws, can't be drawn here."))
    }
    fits <- if (input$height_method == "field") pvHeightFits()
    appPreviewHeight(eq, pvHeightMeas(), pvDiamMax(), fits)
  }, res = 96)
  # Least-squares fits of the forms of model chosen, for the figure only
  pvHeightFits <- reactive({
    form <- input$height_field %||% "best"
    appHeightFits(pvHeightMeas(), if (form == "best") names(app_height_forms) else form)
  })
  output$pv_height_note <- renderUI({
    req(input$height_method == "field")
    appHeightFitsNote(pvHeightFits(), input$height_field %||% "best")
  })

  output$pv_agb <- renderPlot({
    models <- list()
    if (input$agb_method == "custom") {
      models[["Choose biomass allometry"]] <- pvEq("agb_custom", app_eq_vars$agb_custom)
    }
    if (isTRUE(input$stem_allometry)) {
      b <- app_builtin_allom_eq[intersect(names(rv$allom), names(app_builtin_allom_eq))]
      models <- c(models, b)
      need <- allomNeed()
      for (k in seq_along(need)) {
        models[[need[k]]] <- pvEq(paste0("sac", k), app_eq_vars$agb_custom)
      }
    }
    models <- Filter(Negate(is.null), models)
    if (length(models) == 0) {
      return(appPvEmpty("The figure is drawn once a formula and its parameters are valid."))
    }
    height <- if (input$height_method == "custom") pvEq("height_custom", app_eq_vars$height_custom)
    appPreviewAgb(models, height, diam_max = pvDiamMax())
  }, res = 96)

  pvQuad <- reactive({
    pt <- pvTable("pt")
    if (is.null(pt)) {
      return(NULL)
    }
    origin <- if (input$quad_origin == "offset") {
      c(input$quad_origin_x, input$quad_origin_y)
    } else {
      input$quad_origin
    }
    list(pt = pt, dim = c(input$quad_dim_x, input$quad_dim_y), origin = origin,
      tol = input$quad_grid_tol / 100)
  })
  # Figures with a panel for each plot draw a group of plots at a time, 
  # chosen in a list above the figure when there are more plots than one group
  pvGroups <- function(id, per) {
    groups <- reactive({
      pt <- pvTable("pt")
      if (is.null(pt) || is.null(pt$plot_id)) list() else appPlotGroups(pt$plot_id, per)
    })
    output[[paste0("pv_", id, "_group")]] <- renderUI({
      g <- groups()
      if (length(g) > 1) {
        selectInput(paste0("pv_", id, "_show"), "Plots shown", 
          setNames(seq_along(g), names(g)), width = "100%")
      }
    })
    # The plots to draw
    function() {
      g <- groups()
      k <- suppressWarnings(as.integer(input[[paste0("pv_", id, "_show")]] %||% 1))
      if (length(g) == 0) NULL else g[[if (is.na(k) || k > length(g)) 1 else k]]
    }
  }
  pvQuadShow <- pvGroups("quad", 6)
  pvPolyShow <- pvGroups("poly", 5)

  output$pv_quad <- renderPlot({
    q <- pvQuad()
    if (pvNeedData(q)) {
      req(!anyNA(q$dim), !anyNA(q$origin))
      appPreviewQuad(q$pt, q$dim, q$origin, if (is.na(q$tol)) 0 else q$tol, 
        show = pvQuadShow())
    }
  }, res = 96, height = function() appPanelHeight(max(1, length(pvQuadShow()))))

  pvPoly <- reactive({
    pt <- pvTable("pt")
    d <- input$corner_outlier_dist_m
    if (is.null(pt)) {
      return(NULL)
    }
    tryCatch(appPolyFit(pt, if (is.null(d) || is.na(d) || d <= 0) 10 else d),
      error = function(e) list(pt = data.frame(1), corner = NULL, error = conditionMessage(e)))
  })
  output$pv_poly <- renderPlot({
    fit <- pvPoly()
    if (pvNeedData(fit)) {
      appPreviewPoly(fit, input$polygon_method, show = pvPolyShow())
    }
  }, res = 96, height = function() appPanelHeight(length(pvPolyShow()) + 1))

  ## Figures of the stems of a step, with the IDs of the stem pointed at ----

  ptSel <- reactiveValues()
  lapply(names(app_stem_points_lab), function(id) {
    o <- paste0("pt_", id)
    dat <- reactive({
      rv$res_tick
      d <- dirs()
      if (is.null(d)) NULL else appStemPoints(d$ver_dir, id)
    })
    near <- function(e, n) {
      x <- dat()
      if (is.null(x) || is.null(e)) {
        return(NULL)
      }
      nearPoints(x, e, xvar = "diam_cm", yvar = "value", threshold = 8, maxpoints = n)
    }
    output[[o]] <- renderPlot({
      x <- dat()
      req(x, nrow(x) > 0)
      appPlotStemPoints(x, app_stem_points_lab[[id]], ptSel[[id]])
    }, res = 96)
    output[[paste0(o, "_tip")]] <- renderUI({
      e <- input[[paste0(o, "_hover")]]
      x <- near(e, 1)
      req(x, nrow(x) == 1)
      css <- e$coords_css
      div(class = "pt-tip", style = paste0("left:", round(css$x + 14), "px; top:",
        round(css$y + 14), "px;"),
        "Plot ", tags$b(x$plot_id), tags$br(),
        "Stem ", tags$b(x$stem_id, .noWS = "after"), if (!identical(x$tree_id, x$stem_id))
          tagList(", tree ", tags$b(x$tree_id)), tags$br(),
        if (!is.na(x$taxon_name)) tagList(tags$i(x$taxon_name), tags$br()),
        signif(x$diam_cm, 4), " cm, ", signif(x$value, 4),
        if (id == "agb") " kg" else " m")
    })
    observeEvent(input[[paste0(o, "_click")]], {
      x <- near(input[[paste0(o, "_click")]], 5)
      ptSel[[id]] <- if (is.null(x) || nrow(x) == 0) NULL else
        utils::head(unique(c(x$record_id, ptSel[[id]])), 20)
    })
    output[[paste0(o, "_sel")]] <- renderUI({
      x <- dat()
      sel <- ptSel[[id]]
      if (is.null(x) || length(sel) == 0) {
        return(hint("Click a stem to list it here. Click an empty part of the figure to clear the list."))
      }
      x <- x[match(sel, x$record_id), ]
      x <- x[!is.na(x$record_id), ]
      x$diam_cm <- signif(x$diam_cm, 4)
      x$value <- signif(x$value, 4)
      names(x)[names(x) == "value"] <- if (id == "agb") "agb_kg" else "height_m_pred"
      HTML(knitrTable(x))
    })
  })

  output$growth_note <- renderUI({
    rv$data_tick
    gf <- rv$growth_forms
    sel <- input$growth_form_exclude
    has_stem <- isTRUE(rv$stem_known)
    absent <- setdiff(sel, gf)
    tagList(
      hint("Stems where growth_form in the stems table matches the values listed",
        "above are not included in AGB density estimates."),
      if (has_stem && length(gf) == 0) info(
        "The stem table has no values in growth_form, so this choice has no effect."),
      if (has_stem && length(gf) > 0) hint("Growth forms in the stem table: ",
        paste0(paste(sort(gf), collapse = ", "), "."),
        if (length(absent) > 0) paste0(" Not in the stem table, so with no effect: ",
          paste(absent, collapse = ", "), ".")))
  })

  note <- function(...) div(class = "alert alert-warning py-2", ...)
  # Names to match, and how many are already matched in the cache of the
  # acquisition, see ../01_taxa.R
  output$taxa_note <- renderUI({
    rv$data_tick
    rv$res_tick
    d <- dirs()
    names_of <- function(i) {
      x <- pvTable(i)
      y <- if (!is.null(x)) trimws(x$taxon_name)
      y[!is.na(y) & nzchar(y)]
    }
    # As written, as ../01_taxa.R takes them, see also `taxonNames()`
    n <- unique(c(names_of("stem"), names_of("height"), names_of("wd")))
    if (length(n) == 0) {
      return(hint("Upload the tables on the Data page to see the names to match."))
    }
    wfo <- if (!is.null(d)) appWfoPath(d$indir, d$ver_dir)
    cached <- if (!is.null(wfo) && file.exists(wfo)) {
      tryCatch(nrow(utils::read.csv(wfo)), error = function(e) 0)
    } else {
      0
    }
    if (cached == 0 && isTRUE(rv$example)) {
      cached <- NA
    }
    div(class = "mb-3",
      strong(format(length(n), big.mark = ","), " taxonomic names"), " across all tables. ",
      if (is.na(cached)) "The example data come with their matches, so no internet connection is needed."
      else if (cached > 0) tagList(format(cached, big.mark = ","),
        " names matched in earlier runs are kept in ", code(wfo, .noWS = "after"), ".")
      else "None have been matched before, so this step needs an internet connection.")
  })

  ## Is World Flora Online answering? ----

  # Checked in a separate R session, so that the app is not held up while
  # World Flora Online does not answer
  # The endpoint of the World Flora Online API: the option of BIOMASS, which
  # the user can change for the session
  wfoUri <- function() {
    getOption("wfo.api_uri", app_wfo_uri)
  }
  observeEvent(input$wfo_uri_edit, {
    showModal(modalDialog(title = "World Flora Online API endpoint",
      p("Names are matched with the World Flora Online Plant List API. Another ",
        "endpoint of the same API can be used, e.g. a mirror, if this one can't ",
        "be reached. The change lasts until the app is closed."),
      textInput("wfo_uri", "API endpoint", wfoUri(), width = "100%"),
      hint("Default: ", code(app_wfo_uri)),
      footer = tagList(modalButton("Cancel"),
        actionButton("wfo_uri_reset", "Use the default"),
        actionButton("wfo_uri_ok", "Use this endpoint", class = "btn-primary"))))
  })
  wfoUriSet <- function(x) {
    x <- trimws(x %||% "")
    if (!grepl("^https?://[^[:space:]]+$", x)) {
      showNotification("The API endpoint is a web address, e.g. https://list.worldfloraonline.org/gql.php",
        type = "error")
      return()
    }
    options(wfo.api_uri = x)
    rv$wfo_uri <- x
    removeModal()
    wfoCheck()
  }
  observeEvent(input$wfo_uri_ok, wfoUriSet(input$wfo_uri))
  observeEvent(input$wfo_uri_reset, wfoUriSet(app_wfo_uri))
  wfoCheck <- function() {
    if (identical(rv$wfo$state, "checking")) {
      return()
    }
    rv$wfo <- list(state = "checking")
    if (is.function(getOption("inv.wfo_mock"))) {
      rv$wfo <- appWfoStatus()
      return()
    }
    rv$wfo_proc <- callr::r_bg(function(uri) {
      options(wfo.api_uri = uri)
      source("./app/taxa.R")
      appWfoStatus()
    }, args = list(uri = wfoUri()), wd = app_root, user_profile = FALSE, system_profile = FALSE, libpath = .libPaths())
  }
  observe({
    req(identical(rv$wfo$state, "checking"), rv$wfo_proc)
    invalidateLater(400)
    proc <- isolate(rv$wfo_proc)
    if (!proc$is_alive()) {
      rv$wfo <- tryCatch(proc$get_result(), error = function(e) list(state = "down",
        secs = NA, error = conditionMessage(e)))
      rv$wfo_proc <- NULL
    }
  })
  # Checked when the Taxonomy page is opened
  observeEvent(rv$page, {
    if (identical(rv$page, "taxa")) wfoCheck()
  })
  observeEvent(input$wfo_check, wfoCheck())
  # The names matched before are set aside by the next run each time
  # "Match every name again" is chosen
  observeEvent(input$wfo_mode, {
    rv$wfo_fresh_done <- FALSE
  })
  output$wfo_light <- renderUI({
    w <- rv$wfo
    if (is.null(w)) {
      return(NULL)
    }
    col <- c(checking = "#b8b7b2", ok = "#1baf7a", slow = "#e0a100", down = "#d03b3b")[[w$state]]
    rv$wfo_uri
    div(class = "mb-3",
      tooltip(span(class = "wfo-dot", tabindex = "0", style = paste0("background:", col, ";")),
        paste("API endpoint:", wfoUri()), placement = "right"),
      switch(w$state,
        checking = "Checking whether World Flora Online can be reached ...",
        ok = paste0("World Flora Online API connected (", format(round(w$secs, 1), nsmall = 1), " s)."),
        slow = paste0("World Flora Online API connected, but slow (", round(w$secs), " s). ",
          "Matching new names may take a long time."),
        down = tagList("World Flora Online can't be reached. New names can't be matched now: ",
          "choose \"Reuse earlier matches only\" below, or try again later.")),
      if (w$state != "checking") actionLink("wfo_check", "Check again", class = "ms-2"),
      if (w$state != "checking") actionLink("wfo_uri_edit", "Change API endpoint", class = "ms-2"),
      hint("API endpoint: ", code(wfoUri())),
      if (identical(w$state, "down") && !is.null(w$error)) hint(w$error))
  })

  ## Names without a match: choose among the candidates of World Flora Online ----

  wfoPath <- function() {
    d <- dirs()
    if (is.null(d)) NULL else appWfoPath(d$indir, d$ver_dir, seed = TRUE)
  }
  taxaUn <- reactive({
    rv$res_tick
    d <- dirs()
    # Shown once the step has run, also while choices wait to be applied
    if (is.null(d) || !isTRUE(rv$taxa_ran) || rv$state == "running") {
      return(NULL)
    }
    tryCatch(appTaxaUnmatched(d$ver_dir), error = function(e) NULL)
  })
  # Choices made since the step was run, by the name submitted
  taxaChosen <- reactive({
    un <- taxaUn()
    ch <- rv$taxa_chosen
    ch[intersect(names(ch), un$key)]
  })
  output$taxa_pick <- renderUI({
    un <- taxaUn()
    if (is.null(un)) {
      return(NULL)
    }
    if (nrow(un) == 0) {
      return(card(card_header("Names without a match"),
        div(class = "text-success", "Every name was matched.")))
    }
    if (!isTRUE(input$taxa_manual)) {
      return(card(card_header("Names without a match"),
        p(strong(nrow(un)), if (nrow(un) == 1) " name was" else " names were",
          " not matched, used by ", strong(format(sum(un$n_stem), big.mark = ",")),
          " stems. They are listed in ", code("taxa_review.csv"), " in the results of ",
          "this step. Tick \"Match names interactively\" above to choose their matches.")))
    }
    ch <- taxaChosen()
    # Names without stems are names of the wood density or height table
    lab <- paste0(un$name, " (", ifelse(un$n_stem == 0, "no stems, other tables only",
      paste0(un$n_stem, " stem", ifelse(un$n_stem == 1, "", "s"))),
      ifelse(is.na(un$family), "", paste0(", ", un$family)), ")",
      ifelse(un$key %in% names(ch), " \u2713", ""))
    sel <- isolate(input$taxa_name)
    card(card_header("Names without a match"),
      p(strong(nrow(un)), if (nrow(un) == 1) " name was" else " names were",
        " not matched, used by ", strong(format(sum(un$n_stem), big.mark = ",")),
        " stems, most stems first. Stems of a name without a match take the wood",
        " density of their family if it is known, or a mean of the other stems. Choose a",
        " name to see what World Flora Online offers for it.",
        if (any(un$n_stem == 0)) paste(" Names with no stems are not in the stem",
          "table, only in the wood density or height table. A match lets their",
          "measurements be used for stems of the same accepted name.")),
      layout_columns(col_widths = c(5, 7),
        div(
          selectInput("taxa_name", "Name in the data", selectize = FALSE, size = 10,
            choices = setNames(seq_len(nrow(un)), lab),
            selected = if (!is.null(sel) && sel %in% seq_len(nrow(un))) sel else 1,
            width = "100%"),
          actionButton("taxa_find", "Find candidates", class = "btn-outline-primary"),
          if (identical(input$wfo_mode, "offline")) hint("Finding candidates needs an internet",
            "connection, also when only earlier matches are reused.")),
        uiOutput("taxa_cand")),
      uiOutput("taxa_apply"))
  })
  observeEvent(input$taxa_find, {
    un <- taxaUn()
    i <- suppressWarnings(as.integer(input$taxa_name))
    req(un, !is.na(i), i <= nrow(un))
    res <- withProgress(message = "Asking World Flora Online", value = 0.5,
      appWfoCandidates(un$key[i]))
    rv$taxa_cand <- c(list(key = un$key[i], name = un$name[i]), res)
  })
  # The candidates shown are those of the name which is selected
  observeEvent(input$taxa_name, {
    un <- taxaUn()
    i <- suppressWarnings(as.integer(input$taxa_name))
    if (!is.null(rv$taxa_cand) && !is.null(un) && !is.na(i) && i <= nrow(un) &&
      !identical(un$key[i], rv$taxa_cand$key)) {
      rv$taxa_cand <- NULL
    }
  })
  output$taxa_cand <- renderUI({
    x <- rv$taxa_cand
    if (is.null(x)) {
      return(hint("Select a name and press \"Find candidates\"."))
    }
    n <- length(x$candidates)
    tagList(
      if (!is.null(x$error)) div(class = "alert alert-danger py-2", x$error),
      if (is.null(x$error) && n == 0) note("World Flora Online has no candidates for ",
        code(x$key, .noWS = "after"), ". If you know the name it should be, look it up at ",
        a("list.worldfloraonline.org", href = "https://list.worldfloraonline.org",
          target = "_blank"), " and enter its WFO ID."),
      if (n > 0) radioButtons("taxa_choice", paste0("Candidates for \"", x$key, "\", closest first"),
        choices = setNames(seq_len(n), vapply(x$candidates, appWfoLabel, character(1))),
        selected = 1, width = "100%"),
      if (is.null(x$error)) tagList(
        textInput("taxa_id", "Or the WFO ID of another name", placeholder = "wfo-0000000000"),
        actionButton("taxa_use", "Use this name", class = "btn-primary")))
  })
  observeEvent(input$taxa_use, {
    x <- rv$taxa_cand
    req(x)
    id <- trimws(input$taxa_id %||% "")
    res <- tryCatch(withProgress(message = "Asking World Flora Online", value = 0.5, {
      m <- if (nzchar(id)) {
        appWfoById(id)
      } else {
        i <- suppressWarnings(as.integer(input$taxa_choice))
        if (length(i) == 1 && !is.na(i)) x$candidates[[i]]
      }
      if (is.null(m)) {
        stop(if (nzchar(id)) "World Flora Online has no name with this WFO ID." else
          "Choose a candidate, or enter a WFO ID.")
      }
      entry <- appWfoEntry(x$key, m)
      appWfoCacheAdd(wfoPath(), entry, app_wfo$read, app_wfo$write)
      m
    }), error = function(e) conditionMessage(e))
    if (is.character(res)) {
      showNotification(res, type = "error", duration = 10)
      return()
    }
    ch <- rv$taxa_chosen %||% list()
    ch[[x$key]] <- appWfoLabel(res)
    rv$taxa_chosen <- ch
    rv$taxa_cand <- NULL
    # The step is run again with the choice
    if (!is.null(rv$step_done) &&
      match(rv$step_done, app_step_order) >= match("01_taxa", app_step_order)) {
      rv$step_done <- app_step_order[match("01_taxa", app_step_order) - 1]
    }
    showNotification(paste0("Saved for \"", x$name, "\"."), type = "message")
  })
  output$taxa_apply <- renderUI({
    ch <- taxaChosen()
    if (length(ch) == 0) {
      return(NULL)
    }
    un <- taxaUn()
    div(class = "alert alert-info mb-0",
      strong(length(ch)), if (length(ch) == 1) " choice is" else " choices are",
      " saved in ", code(wfoPath(), .noWS = "after"), ", and used when the step is run again:",
      tags$ul(lapply(names(ch), function(k) tags$li(
        paste0(paste(unique(un$name[un$key == k]), collapse = ", "), ": ", ch[[k]]),
        actionLink(paste0("taxa_undo_", match(k, names(ch))), "undo", class = "ms-2")))),
      actionButton("taxa_rerun", "Match taxonomic names again", class = "btn-primary"))
  })
  observeEvent(input$taxa_rerun, startRun("01_taxa", "taxa"))
  lapply(seq_len(50), function(j) {
    observeEvent(input[[paste0("taxa_undo_", j)]], {
      ch <- isolate(taxaChosen())
      req(j <= length(ch))
      k <- names(ch)[j]
      tryCatch(appWfoCacheDrop(wfoPath(), k, app_wfo$read, app_wfo$write),
        error = function(e) showNotification(conditionMessage(e), type = "error"))
      rv$taxa_chosen[[k]] <- NULL
    })
  })

  # How many names the taxonomy table resolves
  # The choice of how names of the taxonomy table are used is only shown
  # when there is a taxonomy table
  output$has_taxon <- reactive({
    uploadMode() == "script" || !is.null(pvTable("taxon"))
  })
  outputOptions(output, "has_taxon", suspendWhenHidden = FALSE)
  # Names of the tables, and whether the taxonomy table resolves each one,
  # as ../01_taxa.R does
  taxonNames <- reactive({
    n <- unique(unlist(lapply(c("stem", "height", "wd"), function(i) {
      trimws(as.character(pvTable(i)$taxon_name))
    })))
    n <- n[!is.na(n) & nzchar(n)]
    tx <- pvTable("taxon")
    genus <- if (!is.null(tx) && !is.null(tx$taxon_genus) && !is.null(tx$taxon_name))
      trimws(as.character(tx$taxon_genus))[match(n, trimws(as.character(tx$taxon_name)))]
      else rep(NA_character_, length(n))
    list(n = length(n), n_res = sum(!is.na(genus) & nzchar(genus)), table = !is.null(tx))
  })
  output$taxon_note <- renderUI({
    x <- taxonNames()
    if (uploadMode() == "script" && !x$table) {
      return(NULL)
    }
    req(x$table)
    p(class = "mb-2", strong(format(x$n_res, big.mark = ",")), " of the ",
      format(x$n, big.mark = ","), " taxonomic names in the tables are resolved in the ",
      "taxonomy table: it gives their genus.")
  })
  output$taxon_method_info <- renderUI({
    x <- taxonNames()
    req(x$table, x$n > 0)
    if (x$n_res == 0) {
      return(info("The taxonomy table resolves none of the names in the tables, so this choice ",
        "has no effect."))
    }
    if (input$taxon_method == "table" && x$n_res == x$n) {
      return(info("Every name is resolved in the taxonomy table, so World Flora Online is not ",
        "used and the choices below have no effect."))
    }
    if (input$taxon_method == "table") {
      return(info(format(x$n_res, big.mark = ","), " names are used as they are in the taxonomy ",
        "table. The other ", format(x$n - x$n_res, big.mark = ","),
        " are matched to World Flora Online."))
    }
    NULL
  })

  output$wd_note <- renderUI({
    if (input$wd_method != "regional" && !hasTable("wd")) {
      note("No wood density table has been uploaded, so this choice will fail.")
    }
  })
  output$height_note <- renderUI({
    tagList(
      if (input$height_method == "field" && !hasTable("height")) {
        note("No height-diameter table has been uploaded, so this choice will fail.")
      },
      if (input$height_method == "field" && !appToolchain()) {
        note("No working C++ toolchain was found on this computer, so this choice will ",
          "fail: the model is fitted with brms, which compiles it. On macOS this is the ",
          "Xcode command line tools (xcode-select --install), for the same architecture ",
          "as R, i.e. arm64 on Apple Silicon; on Windows, Rtools; on Linux, a C++ ",
          "compiler and make. The app needs to be restarted after the toolchain is installed. ",
          "The other choices of stem height need no compilation.")
      })
  })
  output$diam_note <- renderUI({
    if (input$diam_error == "field" && !hasTable("stem_dup")) {
      note("No table of repeat diameter measurements has been uploaded, so this choice will fail.")
    }
  })

  ## Detail on the effect of choices, from the uploaded tables ----

  num0 <- function(x) format(x, big.mark = ",")
  pct <- function(x, of) if (of > 0) paste0(" (", format(round(100 * x / of, 1), nsmall = 1), "%)") else ""
  infoMissing <- reactive({
    stem <- pvStem()
    if (!is.null(stem)) tryCatch(appInfoMissing(stem), error = function(e) NULL)
  })
  output$missing_diam_info <- renderUI({
    x <- infoMissing()
    req(x)
    if (x$diam$n == 0) {
      return(info("Every live standing stem in the stem table has a diameter, so this choice has no effect."))
    }
    info(strong(num0(x$diam$n)), " of ", num0(x$n_live), " live standing stems",
      pct(x$diam$n, x$n_live), paste0(" have no diameter: ", x$diam$plots, ". "))
  })
  output$unmapped_info <- renderUI({
    x <- infoMissing()
    req(x)
    if (x$xy$n == 0) {
      return(info("Every live standing stem in the stem table has coordinates, so this choice has no effect."))
    }
    info(strong(num0(x$xy$n)), " of ", num0(x$n_live), " live standing stems",
      paste0(pct(x$xy$n, x$n_live), ", of ", num0(x$xy$n_tree), " trees, have no coordinates: ", 
      x$xy$plots, ". "), num0(x$xy$n_subplot), " of them have a subplot. ",
      if (input$unmapped_method == "random") 
        "They are placed at random in their subplot, or their plot, in every simulation." else
        "They are not included in AGB density estimation.")
  })
  output$broken_info <- renderUI({
    stem <- pvStem()
    req(stem)
    x <- tryCatch(appInfoBroken(stem), error = function(e) NULL)
    req(x)
    if (x$n == 0) {
      return(info("No live standing stem in the stem table has the code B, broken above ",
        "the point of measurement, so this choice has no effect."))
    }
    info(strong(num0(x$n)), " of ", num0(x$n_live), " live standing stems", pct(x$n, x$n_live),
      paste0(" are broken above the point of measurement: ", x$plots, ". "),
      if (isTRUE(input$include_broken)) "They are part of AGB density." else
        "They have AGB estimates, but are left out of AGB density.")
  })
  # Names matched before, in the cache of the acquisition
  output$cache_info <- renderUI({
    rv$data_tick
    rv$res_tick
    f <- wfoPath()
    req(f, !isTRUE(rv$example), pvStem())
    n <- if (file.exists(f)) tryCatch(nrow(utils::read.csv(f)), error = function(e) 0) else 0
    if (n > 0) {
      return(NULL)
    }
    if (identical(input$wfo_mode, "offline")) {
      return(note("No names have been matched in an earlier run of this acquisition, ",
        "so with this choice no name would be matched."))
    }
    info("No names have been matched in an earlier run of this acquisition, so every name ",
      "is looked up: the first and last choices do the same.")
  })
  # A height model which the allometry does not use
  output$height_use_info <- renderUI({
    req(input$height_method != "regional", input$agb_method == "custom")
    eq <- pvEq("agb_custom", app_eq_vars$agb_custom)
    req(eq)
    uses_h <- tryCatch("H" %in% all.vars(str2lang(eq$formula)), error = function(e) TRUE)
    by_stem <- isTRUE(input$stem_allometry) && length(rv$allom) > 0
    req(!uses_h, !by_stem)
    info("The biomass allometry of the site, chosen on the Biomass allometry page, does not ",
      "use H, so this choice has no effect on AGB. Heights are still estimated.")
  })
  # Quadrats which fill every plot
  output$quad_fit_info <- renderUI({
    q <- pvQuad()
    req(q, !anyNA(q$dim), all(q$dim > 0), input$quad_origin != "offset")
    x <- tryCatch(appInfoQuadFit(q$pt, q$dim), error = function(e) NULL)
    req(x)
    if (x$n_exact == x$n) {
      return(info("Quadrats of this size fill ", if (x$n == 1) "the plot" else
        paste0("each of the ", x$n, " plots"), " exactly, so the alignment of the grid and ",
        "the largest share of a plot left outside the grid have no effect."))
    }
    NULL
  })
  # GNSS points which are outliers of the fit which is chosen
  output$outlier_info <- renderUI({
    fit <- pvPoly()
    m <- input$polygon_method
    req(fit, !is.null(fit$corner), m %in% fit$corner$method)
    d <- input$corner_outlier_dist_m
    req(!is.null(d), !is.na(d), d > 0)
    o <- fit$outlier[fit$outlier$method == m, , drop = FALSE]
    if (is.null(o) || nrow(o) == 0) {
      return(info("No GNSS point is further than ", d, " m from its fitted position with the ",
        app_poly_label[[m]], " fit, so this distance has no effect."))
    }
    info(strong(num0(nrow(o))), if (nrow(o) == 1) " GNSS point " else " GNSS points ",
      if (nrow(o) == 1) "is an outlier" else "are outliers", " of the ", app_poly_label[[m]],
      " fit, and ", if (nrow(o) == 1) "is" else "are", " left out of it: ",
      paste0(appByPlot(o$plot_id), "."))
  })
  output$outside_info <- renderUI({
    stem <- pvStem()
    pt <- pvTable("pt")
    req(stem, pt)
    x <- tryCatch(appInfoOutside(stem, pt, input$outside_max_dist_m), error = function(e) NULL)
    req(x)
    if (x$n_out == 0) {
      return(info("None of the ", num0(x$n), " live standing stems with coordinates is outside its plot, ",
        "so this distance has no effect."))
    }
    info(strong(num0(x$n_out)), " of ", num0(x$n), " live standing stems with coordinates",
      pct(x$n_out, x$n), paste0(" are outside their plot, by up to ", round(x$max_m, 1), " m: ", 
      x$plots, ". With this distance "), strong(num0(x$n_keep)), " are kept, in the nearest quadrat, and ",
      strong(num0(x$n_drop)), " are left out. Distances are to the edge of the plot: ",
      "stems in a strip which the quadrat grid leaves out are counted when the step is run.")
  })
  output$corner_error_info <- renderUI({
    fit <- pvPoly()
    how <- input$corner_error
    req(fit, how %in% c("residual", "rms"))
    m <- input$polygon_method
    x <- tryCatch(appCornerError(fit, m, app_fn$cornerErrorSD, app_fn$cornerRmsSD),
      error = function(e) NULL)
    req(x)
    r <- x$resid
    df <- sum(r$plots$df[!is.na(r$plots$df) & r$plots$df > 0])
    sd_txt <- function(v) paste0(format(signif(v, 3), scientific = FALSE), " m")
    tab <- function(cols, rows) tags$table(class = "table table-sm",
      tags$thead(tags$tr(lapply(cols, tags$th))),
      tags$tbody(lapply(rows, function(i) tags$tr(lapply(i, tags$td)))))
    if (how == "residual") {
      if (is.na(r$sd)) {
        return(div(class = "alert alert-warning py-2",
          "The error can't be estimated from the fit: no plot has more GNSS points than the ",
          app_poly_label[[m]], " fit uses, so this choice would stop the step. ",
          "Choose another fit, the RMS errors, or a standard deviation."))
      }
      return(info("Standard deviation of a GNSS point, in each of easting and northing: ",
        strong(sd_txt(r$sd), .noWS = "after"), paste0(", from the distances of the points to the ", app_poly_label[[m]], 
        " fit, pooled over the plots (", df, " degrees of freedom). It is used for every corner of the fitted plots."),
        if (m == "procrustes") paste(" With Procrustes this includes departures of a plot",
          "from its field dimensions, so it overestimates the error."),
        tab(c("Plot", "GNSS points used", "Root mean square distance to the fit (m)"),
          lapply(seq_len(nrow(r$plots)), function(i) list(r$plots$plot_id[i], r$plots$n_point[i],
            if (is.na(r$plots$ssr_m2[i]) || r$plots$n_point[i] == 0) "" else
              format(signif(sqrt(r$plots$ssr_m2[i] / r$plots$n_point[i]), 3), scientific = FALSE))))))
    }
    if (is.null(x$rms) || is.na(x$rms$sd)) {
      return(div(class = "alert alert-warning py-2",
        "No GNSS point used in the fit has ", code("rover_easting_rms_m"), " and ",
        code("rover_northing_rms_m", .noWS = "after"), ", so this choice would stop the step."))
    }
    p <- x$rms$plots
    info("Standard deviation of a GNSS point in each plot, from the RMS errors of its points. ",
      "Over all points: ", strong(paste0(sd_txt(x$rms$sd), ".")),
      if (any(p$n_rms == 0)) paste0(" Plots without RMS errors use the value over all points."),
      tab(c("Plot", "Points with RMS errors", "Standard deviation used (m)"),
        lapply(seq_len(nrow(p)), function(i) list(p$plot_id[i], p$n_rms[i],
          format(signif(p$corner_sd_m[i], 3), scientific = FALSE)))))
  })
  output$wd_info <- renderUI({
    stem <- pvStem()
    wd <- pvTable("wd")
    req(stem, wd, !is.null(wd$taxon_name), input$wd_method != "regional")
    x <- tryCatch(appInfoWd(stem, wd), error = function(e) NULL)
    req(x)
    rest <- x$n - x$n_sp - x$n_gen
    info("Of the ", num0(x$n), " live standing stems in the stem table, compared with the ",
      num0(x$n_wd), " taxonomic names in the wood density table (percentages are of the ",
      "live standing stems):",
      tags$ul(class = "mb-1",
        tags$li(strong(num0(x$n_sp)), pct(x$n_sp, x$n), paste0(" have a taxonomic name",
          "in the wood density table. These stems have ", num0(x$taxa_sp), " different names.")),
        tags$li(strong(num0(x$n_gen)), pct(x$n_gen, x$n), 
          paste0(" have a name not in the wood density table, but whose genus is. ",
            "These stems have ", num0(x$taxa_gen), " different names",
            if (input$wd_method == "local") paste(", and take the mean of the species of",
              "their genus in the wood density table, if it has at least two measurements"), ".")),
        tags$li(strong(num0(rest)), pct(rest, x$n), paste0(" have no name, or a name where neither ",
          "genus nor species are in the wood density table, and take ",
          if (input$wd_method == "local") "the mean of their family, or of all species, in the wood density table" else
            "their value from the Global Wood Density Database", "."))))
  })
  output$height_info <- renderUI({
    stem <- pvStem()
    req(stem, input$height_method == "field")
    x <- tryCatch(appInfoHeight(pvHeightMeas(), stem), error = function(e) NULL)
    req(x)
    if (x$n == 0) {
      return(div(class = "alert alert-warning py-2", 
        "The tables have no height measurements with a diameter, so a model can't be fitted."))
    }
    tagList(
      info(strong(num0(x$n)), " height measurements, of stems of ", 
        paste(round(x$d_range, 1), collapse = " to "), " cm. ",
        num0(x$n_above), " of ", num0(x$n_stem), " live standing stems", pct(x$n_above, x$n_stem),
        " are larger than every measured stem, and ", num0(x$n_below), " are smaller."),
      if (x$n < 30) div(class = "alert alert-warning py-2", 
        "With so few measurements the model is poorly constrained."),
      if (x$n_above > 0) div(class = "alert alert-warning py-2",
        "The height of stems above ", round(x$d_range[2], 1), " cm diameter, up to ", 
        round(x$d_max_stem, 1), " cm, is extrapolated from the model."))
  })
  output$multi_info <- renderUI({
    stem <- pvStem()
    req(stem)
    x <- tryCatch(appInfoMulti(stem, input$agbd_diam_min_cm), error = function(e) NULL)
    req(x)
    if (x$n_multi == 0) {
      return(info("No tree in the stem table has more than one live standing stem above the ",
        "minimum diameter, so this choice has no effect."))
    }
    info(strong(num0(x$n_multi)), " of ", num0(x$n_tree), " trees", pct(x$n_multi, x$n_tree),
      " have more than one stem above the minimum diameter: ", num0(x$n_stem_multi), 
      paste0(" stems, with ", format(round(100 * x$ba_share, 1), nsmall = 1), "% of the basal area. "),
      "From its equivalent diameter, a tree of these has about ", 
      strong(paste0(if (x$ratio >= 1) "+" else "", format(round(100 * (x$ratio - 1), 1), nsmall = 1), "%")), 
      " AGB compared with the sum of its stems, overall. ",
      span(class = "text-muted", "A rough guide, from the diameter terms of Chave et al. ",
        "(2014), Eq. 7, without the allometry, wood density and heights of the site."))
  })
  infoTaper <- reactive({
    stem <- pvStem()
    if (is.null(stem)) {
      return(NULL)
    }
    m <- input$taper_method
    custom <- NULL
    if (m == "custom") {
      eq <- pvEq("taper_custom", app_eq_vars$taper_custom)
      custom <- if (!is.null(eq)) tryCatch(app_fn$taperCustom(list(formula = eq$formula,
        parameters = as.list(eq$parameters))), error = function(e) NULL)
      if (is.null(custom)) {
        m <- "none"
      }
    }
    sp <- if (m %in% c("cushman2014", "custom")) 
      tryCatch(appPairsParse(input$taper_species, numeric = TRUE), error = function(e) NULL)
    wd <- pvTable("wd")
    wd_mean <- if (!is.null(wd)) mean(appNum(wd$wood_density_gcm3), na.rm = TRUE) else NA
    wd_own <- !is.na(wd_mean) && is.finite(wd_mean)
    x <- tryCatch(appInfoTaper(stem, pvTable("plot"), m, app_fn$taperB, sp, custom,
      wd = if (wd_own) wd_mean else 0.6), error = function(e) list(msg = conditionMessage(e)))
    x$wd <- if (wd_own) wd_mean else 0.6
    x$wd_own <- wd_own
    x$custom_bad <- input$taper_method == "custom" && is.null(custom)
    x
  })
  output$taper_info <- renderUI({
    x <- infoTaper()
    req(x, is.null(x$msg))
    if (x$n_high == 0) {
      return(info("No live standing stem in the stem table was measured above 1.3 m, ",
        "so this choice has no effect."))
    }
    head <- tagList(strong(num0(x$n_high)), " of ", num0(x$n), " live standing stems", 
      pct(x$n_high, x$n), " were measured above 1.3 m, at ",
      paste(round(x$pom_range, 2), collapse = " to "), " m. ")
    if (isTRUE(x$custom_bad)) {
      return(info(head, "The correction is shown once the taper model is valid, ",
        "or after the step is run if it is a fitted model."))
    }
    if (is.null(x$diam_corr)) {
      return(info(head, "Their diameters are used as they were measured, which underestimates ",
        "the diameter at 1.3 m of a stem which tapers."))
    }
    inc <- 100 * (x$diam_corr / x$diam - 1)
    sp_none <- input$taper_method %in% c("cushman2014", "custom") &&
      nzchar(trimws(input$taper_species %||% "")) && isTRUE(x$n_sp == 0)
    info(head,
      if (sp_none) tagList("None of these stems has a name listed in the species terms, ",
        "so the species terms have no effect. "), "Their diameters increase by ", strong(paste0(format(round(stats::median(inc, na.rm = TRUE), 1), nsmall = 1), "%")),
      paste0(" at the median, and up to ", format(round(max(inc, na.rm = TRUE), 1), nsmall = 1), "%. "),
      span(class = "text-muted", 
        if (input$taper_method %in% c("cushman2021", "custom")) paste0("Drawn with a wood density of ",
          format(round(x$wd, 2), nsmall = 2), " g cm-3 for every stem, ", 
          if (x$wd_own) "the mean of the wood density table" else "a typical value",
          ": the step uses the wood density of each stem. "),
        "Palms are not corrected: here those with the growth form \"palm\", in the step ",
        "those of the family Arecaceae."))
  })
  output$pv_taper <- renderPlot({
    x <- infoTaper()
    if (is.null(x) || !is.null(x$msg)) {
      return(appPvEmpty("Upload the tables on the Data page to see this figure."))
    }
    appPreviewTaper(x)
  }, res = 96)

  # Diameter measurement error estimated from the repeat measurements
  diamFit <- reactive({
    dup <- pvTable("stem_dup")
    stem <- pvStem()
    if (is.null(dup) || is.null(stem)) {
      return(NULL)
    }
    tryCatch(appDiamError(dup, stem, app_dup$pairs, app_dup$decDate),
      error = function(e) list(msg = paste("The error could not be estimated:", conditionMessage(e))))
  })
  output$diam_fit <- renderUI({
    x <- diamFit()
    if (is.null(x)) {
      return(hint("Upload the stem table and the table of repeat diameter ",
        "measurements on the Data page to see the error estimated from them."))
    }
    ex <- x$excluded
    used <- if (!is.null(x$n_used)) div(
      strong(format(x$n_used, big.mark = ",")), " of ", 
      format(nrow(x$pairs), big.mark = ","), " repeat measurements are used.",
      if (length(ex) > 0) paste0(" Not used: ", 
        paste0(ex, " ", names(ex), collapse = ", "), "."))
    if (is.null(x$fit)) {
      return(tagList(used, div(class = "alert alert-warning py-2 mt-2", x$msg)))
    }
    fit <- x$fit
    sd_at <- function(d) format(signif(fit$a + fit$b * d, 2), scientific = FALSE)
    d_eg <- unique(pmin(pmax(c(10, 50), ceiling(fit$D_range[1])), floor(fit$D_range[2])))
    bias <- !is.na(fit$bias_se) && abs(fit$bias) > 2 * fit$bias_se
    tagList(used,
      tags$table(class = "table table-sm mt-2 mb-2",
        tags$tbody(
          tags$tr(tags$td("Standard deviation of one measurement"),
            tags$td(strong(format(signif(fit$a, 3), scientific = FALSE), " + ", 
              format(signif(fit$b, 3), scientific = FALSE), " \u00d7 D cm", .noWS = "after"), ": ",
              paste0(sd_at(d_eg), " cm for a stem of ", d_eg, " cm", collapse = ", "))),
          tags$tr(tags$td("Large errors"),
            tags$td(paste0(format(signif(100 * fit$p_large, 2)), "% of measurements, with a "),
              "standard deviation of ", format(signif(fit$sd_large, 3)), " cm",
              if (fit$large) " (estimated from the measurements)" else 
                " (from Chave et al. 2004, as fewer than 200 pairs can be used)")),
          tags$tr(tags$td("Mean difference between the two measurements"),
            tags$td(format(signif(fit$bias, 2), scientific = FALSE), " cm",
              if (!is.na(fit$bias_se)) paste0(" (standard error ", 
                format(signif(fit$bias_se, 2), scientific = FALSE), " cm)"))),
          tags$tr(tags$td("Diameters of the stems measured twice"),
            tags$td(paste(round(fit$D_range, 1), collapse = " to "), " cm")))),
      if (bias) div(class = "alert alert-warning py-2",
        "The two measurements differ systematically, by ", signif(fit$bias, 2), 
        " cm on average. This is not propagated to AGB, so check the repeat measurements."),
      {
        dmax <- pvDiamMax()
        if (!is.null(dmax) && dmax > fit$D_range[2]) div(class = "alert alert-warning py-2",
          paste0("The largest stem (", round(dmax, 1), " cm) is larger than the largest stem "),
          "measured twice, so the error is extrapolated for large stems.")
      })
  })
  output$pv_diam_error <- renderPlot({
    x <- diamFit()
    if (is.null(x)) {
      return(appPvEmpty("Upload the tables on the Data page to see this figure."))
    }
    appPreviewDiamError(x)
  }, res = 96)

  ## Runs ----

  paramHeader <- c(
    "Parameters of a GEO-TREES tree inventory product",
    "Written by the Shiny app, ./app/app.R. To repeat the run:",
    "  Rscript run.R <this file> --clean")

  # Save the data and the parameters file. Returns the parameters and
  # directories, or NULL
  saveAll <- function(pending, replace = FALSE) {
    p <- paramNow(notify = TRUE)
    if (is.null(p)) {
      return(NULL)
    }
    d <- isolate(dirs())
    if (!overwriteOk(p, d, pending)) {
      # Waiting for the user to confirm, see `input$overwrite_ok`
      rv$pending <- pending
      return(NULL)
    }
    saved <- saveData(d, replace)
    if (is.na(saved)) {
      # Waiting for the user to confirm, see `input$replace_ok`
      rv$pending <- pending
      return(NULL)
    }
    if (!saved) {
      return(NULL)
    }
    ok <- tryCatch({
      appParamWrite(p, d$p_file, paramHeader)
      TRUE
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error")
      FALSE
    })
    if (!ok) {
      return(NULL)
    }
    # Files written from now on are those of this session
    rv$own <- union(rv$own, c(d$p_file, if (!isTRUE(pending$save)) d$ver_dir))
    list(p = p, d = d)
  }

  # Ask before files which were not made in this session of the app are
  # overwritten: the parameters file, and, for a run, the outputs of earlier
  # runs. Asked once for each. FALSE while the answer is awaited
  overwriteOk <- function(p, d, pending) {
    what <- list()
    if (!d$p_file %in% rv$own) {
      tmp <- tempfile(fileext = ".yaml")
      on.exit(unlink(tmp))
      differs <- tryCatch({
        appParamWrite(p, tmp, paramHeader)
        appParamDiffers(d$p_file, tmp)
      }, error = function(e) file.exists(d$p_file))
      if (differs) {
        what <- c(what, list(tags$li("The parameters file ", code(d$p_file, .noWS = "after"), ".")))
      }
    }
    n_out <- if (isTRUE(pending$save) || d$ver_dir %in% rv$own) 0 else
      appOutputsExisting(d$ver_dir)
    if (n_out > 0) {
      what <- c(what, list(tags$li("Outputs of an earlier run, ", n_out,
        if (n_out == 1) " file" else " files", " in ", code(d$ver_dir, .noWS = "after"), ". ",
        if (isTRUE(pending$full)) "A full run deletes all of them first." else
          "Each step which is run replaces its outputs.")))
    }
    if (length(what) == 0) {
      return(TRUE)
    }
    rv$own_ask <- c(d$p_file, if (n_out > 0) d$ver_dir)
    showModal(modalDialog(title = "Overwrite existing files?",
      p("These files already exist, and were not made in this session of the app:"),
      tags$ul(what),
      p("To keep them, cancel, and set another output directory under Where ",
        "files are kept on the Data page, e.g. v2, so that the files of this session are written ",
        "elsewhere."),
      footer = tagList(modalButton("Cancel"),
        actionButton("overwrite_ok", "Overwrite them", class = "btn-danger"))))
    FALSE
  }

  # Run the steps up to `to` which have not been run with these parameters.
  # A full run deletes previous outputs and runs every step, as from the
  # command line
  startRun <- function(to, page, full = FALSE, replace = FALSE) {
    if (rv$state == "running") {
      showNotification("A run is in progress.", type = "warning")
      return()
    }
    s <- saveAll(list(to = to, page = page, full = full), replace)
    if (is.null(s)) {
      return()
    }
    from <- if (full) app_step_order[1] else
      appStepFrom(s$p, rv$p_done, rv$step_done, app_step_order)
    nsim <- if (!full && isTRUE(input$preview_nsim)) 50 else NULL
    # A preview with fewer simulations is not a result of the full run. The
    # quadrat step simulates quadrat areas, as many as the simulations of AGB,
    # so it is run again too
    if (!identical(nsim, rv$nsim_done) && !is.null(rv$step_done) &&
      match(rv$step_done, app_step_order) >= match("06_quad", app_step_order)) {
      from <- app_step_order[min(match(from, app_step_order), match("06_quad", app_step_order))]
    }
    # Without the names matched before, every name is matched again, once:
    # later runs use the matches and choices made since, until the box is
    # ticked and unticked again
    offline <- identical(input$wfo_mode, "offline") || is.function(getOption("inv.wfo_mock"))
    taxa_i <- match("01_taxa", app_step_order)
    fresh <- identical(input$wfo_mode, "fresh") && !isTRUE(rv$wfo_fresh_done) &&
      match(to, app_step_order) >= taxa_i
    if (fresh && !offline && identical(rv$wfo$state, "down")) {
      showNotification(paste("World Flora Online can't be reached, so names can't be",
        "matched again now. The names matched before are left as they are."),
        type = "error", duration = 12)
      return()
    }
    if (fresh && offline) {
      showNotification(paste("Names can't be matched again without World Flora Online.",
        "Choose to reuse earlier matches."),
        type = "error", duration = 12)
      return()
    }
    if (fresh) {
      from <- app_step_order[min(match(from, app_step_order), taxa_i)]
      rv$wfo_fresh_done <- TRUE
    }
    if (!full && match(from, app_step_order) > match(to, app_step_order)) {
      rv$state <- "ok"
      rv$run <- list(page = page, from = NULL, to = to, full = FALSE)
      rv$res_tick <- rv$res_tick + 1
      showNotification("This step is up to date with the choices.", type = "message")
      return()
    }
    rv$log_file <- tempfile("inv_run_", fileext = ".log")
    rv$run <- list(page = page, from = from, to = to, full = full, p = s$p, nsim = nsim)
    rv$log <- character(0)
    rv$proc <- callr::r_bg(
      function(p_file, from, to, full, nsim, offline, uri, fresh, code) {
        options(wfo.api_uri = uri, inv.wfo_fresh = fresh, inv.nsim = nsim, inv.offline = offline, inv.wfo_fail = "skip", warn = 1)
        # The run is done in the workspace, the working directory
        suppressPackageStartupMessages(source(file.path(code, "run.R")))
        if (full) {
          runSite(p_file, clean = TRUE, batch = TRUE)
        } else {
          runSite(p_file, batch = TRUE, from = from, to = to)
        }
      },
      args = list(p_file = s$d$p_file, from = from, to = to, full = full, nsim = nsim,
        uri = wfoUri(), fresh = fresh, code = app_root,
        # With a stand-in for World Flora Online, see ./taxa.R, the run does
        # not contact the real one
        offline = offline),
      stdout = rv$log_file, stderr = "2>&1", wd = app_ws,
      # Start-up files can fail or prompt in a background process, e.g. the
      # .Rprofile of the repository. Packages come from the library of the app
      user_profile = FALSE, system_profile = FALSE, libpath = .libPaths())
    rv$state <- "running"
  }

  # Follow the run
  observe({
    req(rv$state == "running")
    invalidateLater(700)
    proc <- isolate(rv$proc)
    log <- tryCatch(readLines(isolate(rv$log_file), warn = FALSE),
      error = function(e) character(0))
    rv$log <- log
    if (!proc$is_alive()) {
      # An error in the run is the error of its result
      ok <- tryCatch({
        proc$get_result()
        TRUE
      }, error = function(e) FALSE)
      run <- isolate(rv$run)
      done <- appStepDone(log, ok)
      before <- match(run$from, app_step_order) - 1
      rv$step_done <- if (!is.null(done)) done else
        if (before >= 1) app_step_order[before] else NULL
      rv$taxa_ran <- !is.null(rv$step_done) &&
        match(rv$step_done, app_step_order) >= match("01_taxa", app_step_order)
      rv$p_done <- run$p
      rv$nsim_done <- run$nsim
      rv$full_done <- ok && run$full
      rv$state <- if (ok) "ok" else if (isTRUE(isolate(rv$cancel))) "cancelled" else "error"
      rv$cancel <- FALSE
      rv$res_tick <- isolate(rv$res_tick) + 1
      if (ok && run$full) {
        goPage("results")
      }
    }
  })

  # The button is not part of the status, which is drawn again as the run
  # goes on
  output$cancel_ui <- renderUI({
    if (rv$state == "running") {
      div(actionButton("cancel_run", "Cancel run", class = "btn-outline-danger"))
    }
  })
  # Stop a run. The process of the run is ended, with any it started, e.g. to
  # compile a model. The step which was running is run again next time
  observeEvent(input$cancel_run, {
    req(rv$state == "running")
    proc <- rv$proc
    rv$cancel <- TRUE
    tryCatch(proc$kill_tree(), error = function(e) proc$kill())
  })

  lapply(setdiff(names(app_pages), c("data", "run", "results")), function(id) {
    observeEvent(input[[paste0("go_", id)]], startRun(app_pages[[id]]$step, id))
  })
  observeEvent(input$go_run, startRun("11_report", "run", full = TRUE))
  saveOnly <- function(replace = FALSE) {
    s <- saveAll(list(save = TRUE), replace)
    if (!is.null(s)) {
      showNotification(paste("Saved", s$d$p_file), type = "message")
    }
  }
  observeEvent(input$save_yaml, saveOnly())
  # The user confirmed that existing files are overwritten: carry on
  observeEvent(input$overwrite_ok, {
    removeModal()
    rv$own <- union(rv$own, rv$own_ask)
    rv$own_ask <- NULL
    pending <- rv$pending
    rv$pending <- NULL
    req(pending)
    if (isTRUE(pending$save)) {
      saveOnly()
    } else {
      startRun(pending$to, pending$page, pending$full)
    }
  })
  # The user confirmed that saved tables are replaced: carry on
  observeEvent(input$replace_ok, {
    removeModal()
    pending <- rv$pending
    rv$pending <- NULL
    req(pending)
    if (isTRUE(pending$save)) {
      saveOnly(replace = TRUE)
    } else {
      startRun(pending$to, pending$page, pending$full, replace = TRUE)
    }
  })

  output$status <- renderUI({
    run <- rv$run
    switch(rv$state,
      idle = hint("Nothing has been run yet."),
      running = {
        pr <- appRunProgress(rv$log, run$from, run$to)
        div(class = "text-primary",
          span(class = "spinner-border spinner-border-sm"), " Running ",
          if (run$full) "the full pipeline" else app_pages[[run$page]]$title,
          div(class = "progress my-2", style = "height: 10px;", role = "progressbar",
            `aria-valuenow` = round(100 * pr$frac), `aria-valuemin` = 0, `aria-valuemax` = 100,
            div(class = "progress-bar progress-bar-striped progress-bar-animated",
              style = paste0("width: ", max(3, round(100 * pr$frac)), "%;"))),
          tags$small(if (pr$i == 0) "Starting" else paste0("Step ", pr$i, " of ", pr$n, ": ",
            pr$label, if (!is.null(pr$detail)) paste0(", ", pr$detail))))
      },
      cancelled = div(class = "text-muted", "Run cancelled. Steps which had finished are kept."),
      ok = div(class = "text-success", "✓ ",
        if (run$full) "Full run finished" else paste(app_pages[[run$page]]$title, "finished")),
      error = div(class = "text-danger", "✗ The run stopped with an error, see the run log"))
  })
  lastStep <- reactive({
    s <- sub("\\.R$", "", rv$log[grepl("^([0-9]{2}_)?[a-z_]+\\.R$", rv$log)])
    if (length(s) == 0) "Starting" else appStepNames(s[length(s)], s[length(s)])
  })

  output$run_msg <- renderUI({
    if (rv$state == "idle") {
      return(hint("Messages from each run are shown here."))
    }
    s <- appLogSummary(rv$log)
    tagList(
      if (rv$state == "running") div(class = "text-primary", lastStep(), " ..."),
      if (rv$state == "cancelled") hint(paste0("The run was cancelled",
        if (!is.null(rv$step_done)) paste0(" after ", appStepNames(rv$step_done, rv$step_done)),
        ". The step which was running will be run again next time.")),
      if (!is.null(s$error)) div(class = "alert alert-danger",
        strong("Error: "), tags$span(style = "white-space: pre-wrap;", s$error)),
      if (rv$state == "ok" && is.null(rv$run$from)) hint("Nothing needed to run."),
      if (rv$state == "ok" && !is.null(rv$run$from)) div(class = "text-success",
        "Finished: ", paste0(paste(appStepNames(rv$run$from, rv$run$to), collapse = ", "), ".")),
      if (length(s$warnings) > 0) div(class = "alert alert-warning",
        strong(length(s$warnings), " warning(s):"),
        tags$ul(lapply(utils::head(s$warnings, 20), tags$li))))
  })
  output$log <- renderText(paste(rv$log, collapse = "\n"))

  ## Results of each step ----

  # Figures are served from the report directory of the run
  figSrc <- function(file) {
    d <- isolate(dirs())
    addResourcePath("report", normalizePath(d$report_dir))
    paste0("report/", basename(file), "?t=", as.integer(Sys.time()))
  }
  tableUI <- function(file, max_rows = 15) {
    if (!file.exists(file)) {
      return(NULL)
    }
    x <- tryCatch(read.csv(file, check.names = FALSE), error = function(e) NULL)
    if (is.null(x) || nrow(x) == 0) {
      return(NULL)
    }
    num <- vapply(x, is.numeric, logical(1))
    x[num] <- lapply(x[num], signif, 4)
    tagList(
      h6(basename(file), if (nrow(x) > max_rows)
        tags$small(class = "text-muted", " first ", max_rows, " of ", nrow(x), " rows")),
      div(style = "overflow-x: auto;",
        HTML(knitrTable(utils::head(x, max_rows)))))
  }
  # How many wood density estimates are at each taxonomic level
  wdLevelUI <- function(file) {
    x <- tryCatch(appWdLevels(file), error = function(e) NULL)
    if (is.null(x)) {
      return(NULL)
    }
    x <- x[c("level", "n_stem", "pct_stem", "n_taxon")]
    names(x) <- c("Level of the estimate", "Stem records", "% of stem records", "Taxa")
    x[["Stem records"]] <- format(x[["Stem records"]], big.mark = ",")
    x[["% of stem records"]] <- format(x[["% of stem records"]], nsmall = 1)
    x[["Taxa"]] <- ifelse(is.na(x[["Taxa"]]), "", format(x[["Taxa"]], big.mark = ","))
    tagList(
      h6("Wood density estimates by taxonomic level"),
      div(style = "overflow-x: auto;", HTML(knitrTable(x))),
      hint("Each stem takes the estimate of its species if there is one, otherwise ",
        "of its genus, then its family. Stems with none of these take the mean of ",
        "their plot. Counts are of every stem record, from ", code("stem_wd.csv", .noWS = "after"), "."))
  }
  knitrTable <- function(x) {
    x[] <- lapply(x, function(y) ifelse(is.na(y), "", htmltools::htmlEscape(as.character(y))))
    paste0("<table class='table table-sm table-striped'><thead><tr>",
      paste0("<th>", htmltools::htmlEscape(names(x)), "</th>", collapse = ""),
      "</tr></thead><tbody>",
      paste0("<tr>", apply(x, 1, function(r) paste0("<td>", r, "</td>", collapse = "")),
        "</tr>", collapse = ""),
      "</tbody></table>")
  }

  lapply(names(app_pages), function(id) {
    pg <- app_pages[[id]]
    if (is.null(pg$figs) && is.null(pg$tables)) {
      return()
    }
    output[[paste0("res_", id)]] <- renderUI({
      rv$res_tick
      if (!pageDone(id) || rv$state == "running") {
        return(NULL)
      }
      d <- isolate(dirs())
      req(d)
      figs <- if (!is.null(pg$figs)) list.files(d$report_dir, pg$figs, full.names = TRUE)
      figs <- figs[grepl("\\.png$", figs)]
      card(card_header("Results of this step"),
        lapply(pg$tables, function(i) tableUI(file.path(d$ver_dir, i))),
        if (id == "wd") wdLevelUI(file.path(d$ver_dir, "02_wd", "stem_wd.csv")),
        if (id %in% names(app_stem_points_lab)) ptUI(id),
        lapply(figs, function(f) tagList(
          tags$img(class = "res-fig", src = figSrc(f)),
          hint(basename(f)))),
        hint("Files to check the results are in ", code(d$report_dir)))
    })
  })

  ## Review and run ----

  yamlLines <- reactive({
    p <- param()
    if (is.null(p)) {
      return(NULL)
    }
    appParamYaml(p, paramHeader)
  })
  output$yaml <- renderText({
    y <- yamlLines()
    if (is.null(y)) {
      tryCatch({
        appParamBuild(inputValues(), rv$base)
        ""
      }, error = function(e) paste("Not ready:", appUserMsg(conditionMessage(e))))
    } else {
      paste(y, collapse = "\n")
    }
  })
  output$yaml_path <- renderUI({
    d <- dirs()
    req(d)
    hint("Saved to ", code(d$p_file))
  })
  output$dl_yaml <- downloadHandler(
    filename = "param.yaml",
    content = function(file) writeLines(req(yamlLines()), file))
  output$repro <- renderUI({
    d <- dirs()
    req(d)
    rv$ws
    card(card_header("To repeat this run without the app"),
      if (app_ws == app_root) tagList(
        p("From the repository root, on the command line:"),
        tags$pre(paste("Rscript run.R", d$p_file, "--clean")),
        p("Or in an R session:"),
        tags$pre(paste0("source(\"./run.R\")\nrunSite(\"", d$p_file, "\", clean = TRUE)")))
      else tagList(
        p("On the command line:"),
        tags$pre(paste0("Rscript \"", file.path(app_root, "run.R"), "\" --workspace=\"",
          app_ws, "\" ", d$p_file, " --clean")),
        p("Or in an R session:"),
        tags$pre(paste0("source(\"", file.path(app_root, "run.R"), "\")\nrunSite(\"",
          d$p_file, "\", clean = TRUE,\n  workspace = \"", app_ws, "\")"))),
      hint("The parameters file, the format script ", code(d$fmt),
        " and the raw data in ", code(d$indir), " are all the run needs."))
  })

  ## Results ----

  output$results <- renderUI({
    rv$res_tick
    if (!isTRUE(rv$full_done)) {
      return(div(class = "alert alert-info",
        "Results are shown here after the full run, on the page Review and run."))
    }
    d <- isolate(dirs())
    figs <- tryCatch(read.csv(file.path(d$report_dir, "figures.csv")),
      error = function(e) NULL)
    choices <- file.path(d$report_dir, "processing_choices.md")
    tagList(
      div(class = "page-foot",
        downloadButton("dl_out", "Download the outputs (.zip)", class = "btn-primary")),
      hint("Outputs: ", code(d$ver_dir, .noWS = "after"), ". GEO-TREES datasets are in L1, L2 and L3."),
      navset_card_tab(
        nav_panel("Site summary", tableUI(file.path(d$report_dir, "site_summary.csv"), 200)),
        nav_panel("Plots", tableUI(file.path(d$report_dir, "plot_summary.csv"), 200),
          tableUI(file.path(d$ver_dir, "07_agb_mc/plot_agb.csv"), 200)),
        nav_panel("Figures", if (!is.null(figs)) lapply(seq_len(nrow(figs)), function(i) {
          f <- file.path(d$report_dir, figs$file[i])
          if (file.exists(f)) tagList(tags$img(class = "res-fig", src = figSrc(f)),
            p(class = "small", figs$caption[i]))
        })),
        nav_panel("Processing choices", if (file.exists(choices))
          markdown(readLines(choices, warn = FALSE)))))
  })
  output$dl_out <- downloadHandler(
    filename = function() {
      appZipName(param(), dirs()$ver_dir, app_software_version)
    },
    content = function(file) {
      d <- dirs()
      zip::zipr(file, file.path(d$ver_dir, c("L1", "L2", "L3", "report")))
    })
}

shinyApp(ui, server)
