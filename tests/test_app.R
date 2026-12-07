# Tests for the Shiny app, ./app/
# Run from the repository root: testthat::test_file("./tests/test_app.R")

# The app itself is not started. The tests check the functions which build
# and write param.yaml, see ./app/param.R, and format uploaded tables, see 
# ./app/fmt.R, and that a parameters file written by the app is accepted by 
# ./00_param.R and runs with `runSite()`

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")
old_wd <- setwd(root)
suppressPackageStartupMessages(source("./run.R"))
source("./func.R")
source("./app/param.R")
source("./app/fmt.R")

# Values of the inputs of the app with the defaults of ./templates/param.yaml
appValues <- function(...) {
  v <- appParamValues(yaml::read_yaml("./templates/param.yaml"))
  v$site_id <- "Site1"
  v$acquisition_id <- "2024"
  v$raw_dir <- ""
  v$out_dir <- ""
  utils::modifyList(v, list(...))
}

# Parameters as ./00_param.R reads them from a file written by the app
paramCheck <- function(p, dir = tempfile()) {
  p_file <- file.path(dir, "site_config", p$site_id, p$acquisition_id, 
    appOutLabel(p), "param.yaml")
  appParamWrite(p, p_file)
  e <- new.env(parent = globalenv())
  source("./func.R", local = e)
  e$p_file <- p_file
  source("./00_param.R", local = e)
  e$param
}

test_that("the steps of the app are the steps of runSite()", {
  expect_identical(app_step_order, step_order)
  expect_true(all(app_param_step %in% step_order))
})

test_that("default choices give the parameters of the template", {
  tmpl <- yaml::read_yaml("./templates/param.yaml")
  p <- appParamBuild(appParamValues(tmpl), base = tmpl)
  expect_true(appParamSame(p, tmpl))
  # Every parameter the template sets is one the app knows
  expect_setequal(names(appParamDefault()), 
    setdiff(names(tmpl), "s3_dir"))
})

test_that("the output version names the parameters file and the default output directory", {
  d <- appDirs("Site1", "2024", "v2")
  expect_equal(d$out_dir, "./dat/sites/Site1/INV/2024/v2")
  expect_equal(d$p_file, "./site_config/Site1/2024/v2/param.yaml")
  expect_equal(d$raw_dir, "./dat/sites/Site1/INV/2024/L0/v1")
  expect_equal(appDirs("Site1", "2024")$out_dir, "./dat/sites/Site1/INV/2024/v1")

  p <- appParamBuild(appValues(product_version = "v2"))
  expect_equal(p$product_version, "v2")
  expect_equal(p$out_dir, "./dat/sites/Site1/INV/2024/v2")
  expect_equal(paramCheck(p)$product_version, "v2")
  # The output directory can have another name
  p <- appParamBuild(appValues(product_version = "v2", out_dir = "./somewhere/else"))
  expect_equal(p$out_dir, "./somewhere/else")
  expect_message(e <- paramCheck(p), "is not named as `product_version`")
  expect_equal(e$product_version, "v2")
  expect_equal(e$out_dir, "./somewhere/else")
  expect_error(appParamBuild(appValues(product_version = "v1.2")), "product_version")
  # Underscores are allowed in the output version, not in the IDs
  p <- appParamBuild(appValues(product_version = "v1_test"))
  expect_equal(p$out_dir, "./dat/sites/Site1/INV/2024/v1_test")
  expect_equal(paramCheck(p)$product_version, "v1_test")
  expect_length(appParamFileCheck(p)$ignored, 0)
  expect_error(appParamBuild(appValues(site_id = "Site_1")), "site_id")
  expect_error(appParamBuild(appValues(product_version = "")), "product_version")

  # A file written before `product_version` was added is named by its 
  # output directory, as in ./00_param.R
  old <- list(site_id = "Site1", acquisition_id = "2024", 
    out_dir = "./dat/sites/Site1/INV/2024/big-quads")
  v <- appParamValues(old)
  expect_equal(v$product_version, "big-quads")
  expect_equal(v$out_dir, "")
  expect_equal(appOutLabel(list(product_version = "v3", out_dir = "./a/b")), "v3")
  expect_equal(appOutLabel(list()), "v1")
})

test_that("parameters are written so that they read back the same", {
  p <- appParamBuild(appValues(
    growth_form_exclude = character(0), quad_origin = "offset", quad_origin_x = 10, 
    quad_origin_y = 5, corner_error = "sd", corner_error_sd = 1.5, 
    diam_error = "sd", diam_error_sd = 0.25,
    author_name = "Zoë \"Zed\" O'Neil: #1"))
  p$taper_species <- list("Ceiba pentandra" = 0.0495)
  f <- tempfile(fileext = ".yaml")
  appParamWrite(p, f, header = c("A comment", "  with: a colon"))
  back <- yaml::read_yaml(f)
  expect_true(appParamSame(p, back))
  expect_identical(back$acquisition_id, "2024")
  expect_identical(back$opt_s3, FALSE)
  expect_identical(back$quad_origin, c(10L, 5L))
  expect_equal(back$corner_error, 1.5)
  expect_equal(back$taper_species[["Ceiba pentandra"]], 0.0495)
  expect_match(readLines(f)[1], "^# A comment")
  # Written the same each time
  expect_identical(appParamYaml(p), appParamYaml(back[names(p)]))
})

test_that("parameters files written by the app are accepted by 00_param.R", {
  choices <- list(
    list(),
    list(wd_method = "field", polygon_method = "affine", multi_stem_method = "stem",
      unmapped_method = "exclude", missing_diam_method = "exclude", 
      include_broken = FALSE, growth_form_exclude = "liana"),
    list(quad_origin = "corner", corner_error = "residual", diam_error = "none",
      taper_method = "cushman2021", stem_allometry = TRUE),
    list(quad_origin = "offset", quad_origin_x = 10, quad_origin_y = 10, 
      corner_error = "sd", corner_error_sd = 2, diam_error = "sd", diam_error_sd = 0.3),
    list(crown_method = "custom", crown_custom = list(formula = "a * D^b", 
      parameters = "a = 0.57, b = 1.34", sigma = 0.549, link = "log", reference = "x")),
    list(agb_method = "custom", agb_custom = list(formula = "a * (WD * D^2)^b", 
      parameters = "a = 0.0632, b = 0.976", sigma = 0.357, link = "log", units = "kg",
      reference = "Chave et al. (2014) Eq. 4")),
    list(taper_method = "custom", taper_custom = list(
      formula = "a + b1 * log(D)", parameters = "a = 0.151; b1 = -0.025", reference = "")))
  for (i in choices) {
    p <- appParamBuild(do.call(appValues, i))
    param <- suppressMessages(paramCheck(p))
    expect_identical(param$site_id, "Site1")
    for (j in setdiff(names(i), c("quad_origin_x", "quad_origin_y", "corner_error_sd", 
      "diam_error_sd", app_eq <- c("crown_custom", "agb_custom", "taper_custom")))) {
      if (!i[[j]] %in% c("offset", "sd")) {
        expect_equal(unlist(param[[j]]), i[[j]], info = j)
      }
    }
  }
  # Choices which are not valid stop with the name of the parameter
  expect_error(appParamBuild(appValues(site_id = "My site")), "site_id")
  expect_error(appParamBuild(appValues(quad_dim_x = NA_real_)), "quad_dim")
  expect_error(appParamBuild(appValues(quad_grid_tol = 1.1)), "quad_grid_tol")
  expect_equal(appParamBuild(appValues(quad_grid_tol = 1))$quad_grid_tol, 1)
  # Messages for the user name the inputs as they are shown
  msg <- function(...) tryCatch(appParamBuild(appValues(...)), error = conditionMessage)
  expect_equal(appUserMsg(msg(author_name = "")),
    "Author name is needed for the meta-data of the outputs")
  expect_match(appUserMsg(msg(quad_grid_tol = 2)), "^Largest share of a plot left outside the quadrat grid must be")
  expect_match(appUserMsg(msg(site_id = "My site")), "^Site ID must only contain")
  expect_equal(appUserMsg("`not_an_input` is kept"), "`not_an_input` is kept")
  expect_match(appUserMsg(msg(author_email = "me at home")), "^Author email must be an email address")
  expect_true(all(vapply(c("a@b.org", " first.last@uni.ac.uk ", "a+b@x-y.io"), appEmailOk, logical(1))))
  expect_false(any(vapply(c("a@b", "a b@c.org", "@b.org", "a@b.", "a@@b.org", ""), appEmailOk, logical(1))))
  # Every parameter named in a message of appParamBuild() has a label
  src <- paste(readLines("./app/param.R"), collapse = "\n")
  named <- unique(sub(".*\"", "", unlist(regmatches(src, 
    gregexpr("num\\(v\\$[a-z_]+, \"[a-z_]+", src)))))
  expect_true(length(named) > 5)
  expect_true(all(named %in% names(app_labels)))
  expect_equal(appParamDefault()$multi_stem_method, "stem")
  expect_equal(appParamBuild(appValues())$taxon_method, "wfo")
  expect_equal(appParamBuild(appValues(taxon_method = "table"))$taxon_method, "table")
  expect_equal(appParamValues(list(taxon_method = "table"))$taxon_method, "table")
  # Steps are named for the user, in the order they run
  expect_equal(appStepNames("01_taxa", "02_wd"), c("Taxonomy", "Wood density"))
  expect_equal(appStepNames("fmt", "01_taxa"), c("Check the data", "Stem selection", "Taxonomy"))
  expect_true(all(app_step_order %in% names(app_step_labels)))
  expect_error(appParamBuild(appValues(author_name = "")), "author_name")
  # The licence is not an input of the app: it is kept from a parameters
  # file, or left at its default
  v <- appValues()
  v$license <- NULL
  expect_equal(appParamBuild(v)$rocrate$license, "TERMS.md")
  kept <- appParamBuild(v, list(rocrate = list(license = "CC-BY.md")))
  expect_equal(kept$rocrate$license, "CC-BY.md")
  expect_error(appParamBuild(appValues(crown_method = "custom", crown_custom = list(
    formula = "a * D^", parameters = "a = 1", sigma = 1, link = "log"))), "formula")
  expect_error(appParamBuild(appValues(crown_method = "custom", crown_custom = list(
    formula = "a * D", parameters = "a 1", sigma = 1, link = "log"))), "name = value")
  # A crown area model fitted with brms takes the place of the equation
  p <- appParamBuild(appValues(crown_method = "custom", crown_custom = list(
    how = "model", model = "raw/crown_custom_model.rds",
    variables = "ca = CA; dbh = D", reference = "Test")))
  expect_equal(p$crown_custom, list(model = "raw/crown_custom_model.rds",
    variables = list(ca = "CA", dbh = "D"), reference = "Test"))
  expect_error(appParamBuild(appValues(crown_method = "custom", crown_custom = list(
    how = "model", model = ""))), "fitted with brms")
})

test_that("a parameters file which is loaded is kept", {
  # Parameters the app doesn't edit, and models which are not equations
  base <- yaml::read_yaml("./templates/param.yaml")
  base$s3_dir <- "bucket/dir"
  base$taper_method <- "cushman2014"
  base$taper_species <- list("Ceiba pentandra" = 0.0495)
  base$height_method <- "custom"
  base$height_custom <- list(model = "./hd_model.rds", 
    variables = list(height_m = "H", dbh_cm = "D"), reference = "Local model")
  base$out_dir <- "./somewhere/else"
  p <- appParamBuild(appParamValues(base), base)
  expect_true(appParamSame(p, base))

  # Every parameters file of the sites
  for (f in list.files("./site_config", "^param\\.yaml$", recursive = TRUE, full.names = TRUE)) {
    base <- yaml::read_yaml(f)
    chk <- appParamFileCheck(base)
    expect_length(chk$ignored, 0)
    if (length(chk$ignored) > 0) message(f, ": ", paste(names(chk$ignored), collapse = ", "))
    base <- chk$p
    p <- appParamBuild(appParamValues(base), base)
    # The app writes the defaults of optional parameters
    expect_true(appParamSame(p[names(base)], base), info = f)
  }
})

test_that("custom models take a covariance matrix, a file of draws or a fitted model", {
  vc <- appVcovParse("0.0004, -0.00004\n-0.00004 0.000005", c("la", "b"))
  expect_equal(vc$la$b, -0.00004)
  expect_equal(vc$b$b, 0.000005)
  expect_equal(appVcovParse(appVcovFormat(vc), c("la", "b")), vc)
  expect_equal(appVcovFormat(NULL), "")
  expect_error(appVcovParse("1, 2", c("a", "b")), "2 rows of 2 numbers")
  expect_error(appVcovParse("1, 2\n3, 4", c("a", "b")), "symmetric")
  expect_error(appVcovParse("1, x\nx, 4", c("a", "b")), "numbers")
  pr <- appPairsParse("agb_kg = AGB; log_d = log(D)")
  expect_equal(pr, list(agb_kg = "AGB", log_d = "log(D)"))
  expect_equal(appPairsParse(appPairsFormat(pr, "; ")), pr)
  expect_equal(appPairsParse("Ceiba pentandra = 0.0495\nInga sp. = -0.01", numeric = TRUE),
    list("Ceiba pentandra" = 0.0495, "Inga sp." = -0.01))
  expect_null(appPairsParse("  "))
  expect_error(appPairsParse("Ceiba pentandra", numeric = TRUE), "name = value")
  expect_error(appPairsParse("a = x", numeric = TRUE), "numbers")

  f <- c("formula", "parameters", "sigma", "link", "units", "reference")
  adv <- c("vcov", "draws", "model")
  v <- list(formula = "exp(la) * (WD * D^2 * H)^b", parameters = "la = -2.762, b = 0.976",
    sigma = 0.357, link = "log", units = "kg", reference = "", 
    vcov = "0.0004, -0.00004\n-0.00004, 0.000005", draws = "", model = "", variables = "")
  eq <- appEqBuild(v, "agb_custom", f, adv = adv)
  expect_equal(eq$vcov$la$la, 0.0004)
  expect_error(appEqBuild(utils::modifyList(v, list(vcov = "1")), "agb_custom", f, adv = adv), 
    "covariance matrix")
  # Draws take the place of the parameters, and sigma can be a column of the file
  eq <- appEqBuild(utils::modifyList(v, list(draws = "./draws.csv", parameters = "", sigma = NA)), 
    "agb_custom", f, adv = adv)
  expect_equal(eq$draws, "./draws.csv")
  expect_null(eq$parameters)
  expect_null(eq$sigma)
  expect_null(eq$vcov)
  # A fitted model takes the place of the equation
  eq <- appEqBuild(utils::modifyList(v, list(model = "./m.rds", 
    variables = "agb_kg = AGB; dbh_cm = D")), "agb_custom", f, adv = adv)
  expect_equal(eq, list(model = "./m.rds", variables = list(agb_kg = "AGB", dbh_cm = "D"), 
    units = "kg"))
  # Not offered for models which don't take them
  expect_null(appEqBuild(utils::modifyList(v, list(model = "./m.rds")), "agb_custom", f)$model)

  # They are read from a parameters file, and written back the same
  base <- yaml::read_yaml("./templates/param.yaml")
  base$height_method <- "custom"
  base$height_custom <- list(formula = "a * D^b / (k + D^b)", 
    parameters = list(a = 57.1, b = 0.73, k = 21.79),
    vcov = list(a = list(a = 4, b = 0.001, k = 0.1), b = list(a = 0.001, b = 0.0004, k = 0.002),
      k = list(a = 0.1, b = 0.002, k = 1)), sigma = 0.181, link = "log")
  base$agb_method <- "custom"
  base$agb_custom <- list(formula = "a * (WD * D^2 * H)^b", draws = "./agb_draws.csv",
    sigma = 0.357, link = "log", units = "kg")
  base$taper_method <- "custom"
  base$taper_custom <- list(model = "./taper.rds", 
    variables = list(b = "B", dbh = "D"), reference = "Local taper model")
  base$taper_species <- list("Ceiba pentandra" = 0.0495)
  base$stem_allometry <- TRUE
  base$stem_allometry_custom <- list(palm = list(model = "./palm.rds", 
    variables = list(agb = "AGB", d = "D"), units = "Mg"))
  v <- appParamValues(base)
  v$stem_allometry_custom <- list(palm = list(model = "./palm.rds", variables = "agb = AGB; d = D",
    units = "Mg", formula = "", parameters = "", sigma = NA, link = "log", reference = ""))
  expect_true(appParamSame(appParamBuild(v, base), base))
  # Species terms are not kept without a taper model which uses them
  v$taper_method <- "cushman2021"
  expect_null(appParamBuild(v, base)$taper_species)
})

test_that("figures with a panel for each plot are drawn a group of plots at a time", {
  source("./app/preview.R", local = TRUE)
  g <- appPlotGroups(sprintf("P%02d", 1:12), 5)
  expect_equal(unname(lengths(g)), c(5L, 5L, 2L))
  expect_equal(names(g)[1], "Plots 1 to 5 of 12: P01 to P05")
  expect_equal(names(g)[3], "Plots 11 to 12 of 12: P11 to P12")
  expect_equal(names(appPlotGroups(c("a", "b", "c"), 2))[2], "Plot 3 of 3: c")
  expect_length(appPlotGroups(character(0)), 0)
  expect_equal(appPanelHeight(1), 320)
  expect_equal(appPanelHeight(6), 640)
  pt <- data.frame(plot_id = rep(sprintf("P%02d", 1:8), each = 4), corner = TRUE,
    x_rel_m = rep(c(0, 100, 100, 0), 8), y_rel_m = rep(c(0, 0, 100, 100), 8))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  res <- appPreviewQuad(pt, c(50, 50), show = c("P07", "P08"))
  # Every plot is checked, also those which are not drawn
  expect_equal(nrow(res), 8)
  expect_equal(graphics::par("mfrow"), c(1, 1))
})

test_that("the codes of the stem table say what is done with its stems", {
  x <- appStemCodes(c(rep("AS", 5), "ABS", "ABS", "D", "AF", "ASM", "AST", NA, "", " as ", "ASX"))
  use <- setNames(x$use, x$code)
  expect_equal(x$code[1], "AS")
  expect_equal(x$n_stem[1], 5L)
  expect_equal(x$n_stem[x$code == ""], 2L)
  expect_match(x$use[x$code == ""], "no code")
  expect_match(use[["ASM"]], "missing")
  expect_match(use[["AST"]], "broken below")
  expect_match(use[["D"]], "not alive")
  expect_match(use[["AF"]], "not standing")
  expect_equal(use[["ABS"]], "In AGB density")
  expect_match(setNames(appStemCodes("ABS", include_broken = FALSE)$use, "ABS")[["ABS"]], 
    "broken above")
  # Codes are capital letters, and other letters are reported
  expect_match(use[["as"]], "not alive")
  expect_equal(x$unknown[x$code == "as"], "a, s")
  expect_equal(x$unknown[x$code == "ASX"], "X")
  expect_true(x$included[x$code == "ASX"])
  expect_equal(sum(nzchar(x$unknown)), 2)
  # The same stems as the pipeline, from the code alone
  stem <- data.frame(record_id = 1:6, site_id = "S", plot_id = "P", tree_id = 1:6, 
    stem_id = 1:6, diam_cm = 20, pom_m = 1.3, measurement_date = 2020,
    code = c("AS", "ABS", "D", "AF", "ASM", "AST"), growth_form = "tree")
  plot <- data.frame(plot_id = "P", meas_diam_min_cm = 10)
  keep <- agbdFilter(stem, plot, recordFilter(stem, plot), 10, include_broken = TRUE)
  expect_setequal(stem$code[stem$record_id %in% keep], 
    appStemCodes(stem$code)$code[appStemCodes(stem$code)$included])
})

test_that("a parameters file is checked before it fills the app", {
  tmpl <- yaml::read_yaml("./templates/param.yaml")
  chk <- appParamFileCheck(tmpl)
  expect_null(chk$error)
  expect_length(chk$ignored, 0)
  expect_length(chk$added, 0)
  expect_true(appParamSame(chk$p, tmpl))

  # Optional parameters which are missing take their default, and entries
  # which are not parameters are ignored
  p <- tmpl[setdiff(names(tmpl), c("taper_method", "crown_method"))]
  p$my_note <- "x"
  chk <- appParamFileCheck(p)
  expect_null(chk$error)
  expect_equal(names(chk$ignored), "my_note")
  expect_setequal(chk$added, c("taper_method", "crown_method"))
  expect_null(appParamBuild(appParamValues(chk$p), chk$p)$my_note)

  # Files which can't fill the app
  expect_match(appParamFileCheck(list(1, 2))$error, "not a list of parameters")
  expect_match(appParamFileCheck(list(a = 1))$error, "site_id")

  # Entries which are not valid are ignored, with the reason
  bad <- utils::modifyList(tmpl, list(wd_method = "global", quad_dim = 50, 
    quad_grid_tol = 2, include_broken = "yes", corner_error = "big", 
    diam_error = -1, als_date = "2024-06", height_method = "custom",
    agb_method = "custom", agb_custom = list(formula = "a * D^"),
    stem_allometry_custom = list(ok = list(formula = "a * D^b"), bad = list(sigma = 1)),
    software_version = "9.9"))
  bad$rocrate$author_orcid <- "0000-0002-1825-0097"
  bad$rocrate$author_email <- "not an email"
  bad$rocrate$funder <- "x"
  chk <- appParamFileCheck(bad)
  expect_null(chk$error)
  expect_setequal(names(chk$ignored), c("wd_method", "quad_dim", "quad_grid_tol", 
    "include_broken", "corner_error", "diam_error", "als_date", "height_method", 
    "agb_method", "agb_custom", "stem_allometry_custom: bad", "software_version",
    "rocrate: author_orcid", "rocrate: author_email", "rocrate: funder"))
  expect_match(chk$ignored[["wd_method"]], "regional, field, local")
  expect_equal(names(chk$p$stem_allometry_custom), "ok")
  expect_null(chk$p$rocrate$author_orcid)
  expect_false(any(names(chk$ignored) %in% names(chk$p)))
  # Valid values other than the defaults are kept
  good <- utils::modifyList(tmpl, list(quad_origin = c(5, 10), corner_error = 1.5, 
    diam_error = "field", growth_form_exclude = list()))
  expect_length(appParamFileCheck(good)$ignored, 0)
  # The ORCiD of the author is not collected
  v <- appParamValues(tmpl)
  v$author_orcid <- "0000-0002-1825-0097"
  expect_null(appParamBuild(v, tmpl)$rocrate$author_orcid)
  # Every choice the app offers is one 00_param.R accepts, see `param_choices`
  src <- paste(readLines("./00_param.R"), collapse = "\n")
  for (i in names(app_param_choices)) {
    for (j in app_param_choices[[i]]) {
      expect_true(grepl(paste0("\"", j, "\""), src, fixed = TRUE) || 
        grepl(paste0(i, "` must be one of: [a-z0-9, ]*", j), src), info = paste(i, j))
    }
  }
})

test_that("pages with the choices of the loaded file are found", {
  base <- yaml::read_yaml("./templates/param.yaml")
  base$taper_method <- NULL
  p <- appParamBuild(appParamValues(base), base)
  ff <- appPageFromFile(p, base)
  expect_setequal(names(ff), names(app_page_params))
  expect_true(all(ff))
  expect_false(any(appPageFromFile(p, NULL)))
  expect_false(any(appPageFromFile(NULL, base)))

  p2 <- p
  p2$quad_dim <- c(25, 25)
  p2$diam_error <- 0.5
  ff <- appPageFromFile(p2, base)
  expect_equal(names(ff)[!ff], c("quad", "mc"))
  p2 <- p
  p2$rocrate$author_name <- "Someone else"
  expect_equal(names(which(!appPageFromFile(p2, base))), "site")
  # Every parameter of the pipeline is on a page, or is not edited by the app
  expect_setequal(unlist(app_page_params), 
    setdiff(c(names(appParamDefault()), names(app_param_step)), "opt_s3"))
})

test_that("formulas of custom models are checked against their parameters", {
  ck <- function(f, p, v = "D") appEqCheck(f, appParseNamed(p), v)
  expect_length(ck("a * D^b / (k + D^b)", "a = 57.1, b = 0.73, k = 21.79"), 0)
  expect_length(ck("exp(-2.1 + b * log(D))", "b = 2"), 0)
  expect_length(ck("a * (WD * D^2 * H)^b", "a = 0.0632, b = 0.976", c("D", "H", "WD")), 0)
  # The formulas of the template are valid
  tmpl <- readLines("./templates/param.yaml")
  f <- sub("^#\\s+formula: \"(.*)\"$", "\\1", tmpl[grepl("^#\\s+formula:", tmpl)])
  expect_gt(length(f), 5)
  for (i in f) {
    expr <- str2lang(i)
    par <- setdiff(all.vars(expr), c("D", "H", "WD", "HOM", "SP"))
    expect_length(appEqCheck(i, setNames(as.list(seq_along(par)), par), 
      c("D", "H", "WD", "HOM", "SP")), 0)
  }

  expect_match(ck("a * D^b & (k + D^b)", "a = 1, b = 2, k = 3"), "not allowed: &")
  expect_match(ck("a * D^b / (k + D^b", "a = 1, b = 2, k = 3"), "can't be read")
  expect_match(ck("a * D $ b", "a = 1, b = 2"), "uses \\$|not allowed")
  expect_match(ck("a * D # b", "a = 1"), "not allowed|does not use|can't be read")
  expect_match(ck("a * D; b", "a = 1, b = 2"), "not allowed: ;")
  expect_match(ck("H = a * D^b", "a = 1, b = 2"), "right-hand side")
  expect_match(ck("system(a) * D", "a = 1"), "uses system")
  expect_match(ck("a * D^b / (k + D^c)", "a = 1, b = 2"), "uses k, c, which are not in the parameters")
  expect_match(ck("a * d^b", "a = 1, b = 2")[1], "did you mean D")
  expect_match(ck("a * D", "a = 1, k = 2"), "give k, which the formula does not use")
  expect_match(ck("a * b", "a = 1, b = 2"), "does not use D")
  expect_match(ck("D * a", "a = 1, D = 2")[1], "can't be called D")
  expect_match(ck("", "a = 1"), "Give a formula")
  # H is a variable of AGB allometries only
  expect_match(ck("a * D * H", "a = 1"), "uses H")

  # The first problem stops the parameters being built, with the parameter
  expect_error(appParamBuild(appValues(height_method = "custom", height_custom = list(
    formula = "a * D^b & k", parameters = "a = 1, b = 2, k = 3", sigma = 0.1, link = "log"))), 
    "height_custom.*not allowed: &")
  expect_error(appParamBuild(appValues(height_method = "custom", height_custom = list(
    formula = "a * D^b", parameters = "a = 1", sigma = 0.1, link = "log"))), 
    "height_custom.*uses b")
  expect_error(appParamBuild(appValues(height_method = "custom", height_custom = list(
    formula = "a * D^b", parameters = "a = 1, b = 2", sigma = NA, link = "log"))), "sigma")
})

test_that("allometries named in the stem table must be defined", {
  expect_equal(appAllomMissing(c("goodman2013", "chave2014", NA, "", "mine", "mine", "other"), 
    builtin = "goodman2013", custom = "other"), "mine")
  expect_length(appAllomMissing(NULL), 0)
  eq <- list(formula = "a * D^b", parameters = "a = 0.035, b = 2.75", sigma = 0.59, 
    link = "log", units = "kg", reference = "Local palms")

  # Not used unless stems use their own allometries
  p <- appParamBuild(appValues(stem_allometry = FALSE, stem_allometry_names = "mine"))
  expect_null(p$stem_allometry_custom)
  expect_error(appParamBuild(appValues(stem_allometry = TRUE, 
    stem_allometry_names = c("goodman2013", "mine"), stem_allometry_builtin = "goodman2013")), 
    "not defined: mine")
  p <- appParamBuild(appValues(stem_allometry = TRUE, 
    stem_allometry_names = c("goodman2013", "mine"), stem_allometry_builtin = "goodman2013",
    stem_allometry_custom = list(mine = eq)))
  expect_equal(p$stem_allometry_custom$mine$parameters, list(a = 0.035, b = 2.75))
  expect_equal(p$stem_allometry_custom$mine$units, "kg")
  # Accepted by 00_param.R, and written so that it reads back the same
  param <- suppressMessages(paramCheck(p))
  expect_true(param$stem_allometry)
  expect_true(appParamSame(yaml::yaml.load(paste(appParamYaml(p), collapse = "\n")), p))

  # The formula of each allometry is checked
  bad <- utils::modifyList(eq, list(formula = "a * D^c"))
  expect_error(appParamBuild(appValues(stem_allometry = TRUE, stem_allometry_names = "mine",
    stem_allometry_custom = list(mine = bad))), "stem_allometry_custom: mine.*uses c")
  # Allometries with height need a height-diameter model
  with_h <- utils::modifyList(eq, list(formula = "a * (D^2 * H)^b"))
  expect_error(appParamBuild(appValues(stem_allometry = TRUE, stem_allometry_names = "mine",
    stem_allometry_custom = list(mine = with_h))), "need a height-diameter model: mine")
  expect_error(appParamBuild(appValues(agb_method = "custom", agb_custom = list(
    formula = "a * (WD * D^2 * H)^b", parameters = "a = 0.0632, b = 0.976", sigma = 0.357, 
    link = "log", units = "kg"))), "need a height-diameter model: the allometry of the site")

  # Allometries of a parameters file which the app doesn't edit are kept
  base <- yaml::read_yaml("./templates/param.yaml")
  base$stem_allometry <- TRUE
  base$stem_allometry_custom <- list(fitted = list(model = "./m.rds", units = "kg"))
  v <- appParamValues(base)
  v$stem_allometry_names <- c("fitted", "mine")
  v$stem_allometry_custom <- list(mine = eq)
  p <- appParamBuild(v, base)
  expect_setequal(names(p$stem_allometry_custom), c("fitted", "mine"))
  expect_equal(p$stem_allometry_custom$fitted$model, "./m.rds")
})

test_that("every help text belongs to an input", {
  source("./app/help.R", local = TRUE)
  app <- paste(readLines("./app/app.R"), collapse = "\n")
  used <- unique(regmatches(app, gregexpr("(?<=, \")[a-z_]+(?=\"\\))", app, perl = TRUE))[[1]])
  for (i in names(app_help)) {
    expect_true(grepl(paste0("\"", i, "\"(, req = TRUE)?\\)"), app), info = i)
    expect_gt(nchar(app_help[[i]]), 40)
  }
})

test_that("named numbers are parsed", {
  expect_equal(appParseNamed("a = 57.1, b=0.73\nk: -2e-3"), 
    list(a = 57.1, b = 0.73, k = -0.002))
  expect_equal(appParseNamed(appFormatNamed(list(la = -2.762, b = 0.976))), 
    list(la = -2.762, b = 0.976))
  expect_error(appParseNamed(""), "No parameters")
  expect_error(appParseNamed("a = x"), "numbers")
  expect_error(appParseNamed("a = 1, a = 2"), "unique")
})

test_that("only steps which use a changed parameter are run again", {
  p <- appParamBuild(appValues())
  expect_equal(appStepFrom(p, NULL, NULL, step_order), "fmt")
  expect_equal(appStepFrom(p, p, "03_height", step_order), "04_agb_stem")
  expect_equal(appStepFrom(p, p, "11_report", step_order), "11_report")
  p2 <- p
  p2$wd_method <- "local"
  expect_equal(appStepFrom(p2, p, "07_agb_mc", step_order), "02_wd")
  p2 <- p
  p2$quad_dim <- c(25, 25)
  expect_equal(appStepFrom(p2, p, "07_agb_mc", step_order), "06_quad")
  expect_equal(appStepFrom(p2, p, "02_wd", step_order), "03_height")
  p2 <- p
  p2$raw_dir <- "./dat/sites/Site1/INV/2024/L0/v2"
  expect_equal(appStepFrom(p2, p, "07_agb_mc", step_order), "fmt")
  p2 <- p
  p2$agbd_diam_min_cm <- 5
  expect_equal(appStepFrom(p2, p, "07_agb_mc", step_order), "05_record_fil")
  # Each parameter a step reads is run from that step or an earlier one
  for (s in setdiff(step_order, c("fmt", "08_stem_summ", "10_brm", "11_report"))) {
    used <- unique(unlist(regmatches(readLines(paste0("./", s, ".R")), 
      gregexpr("param\\$[a-z_0-9]+", readLines(paste0("./", s, ".R"))))))
    used <- intersect(sub("param\\$", "", used), names(app_param_step))
    expect_true(all(match(app_param_step[used], step_order) <= match(s, step_order)), 
      info = s)
  }
})

test_that("the log of a run gives the last step, the error and warnings", {
  log <- c("Parameters: x", "fmt.R", "05_record_fil.R", 
    "Warning in f(x) :", "  3 stems have no `code`", "01_taxa.R",
    "Error while running './01_taxa.R': something failed", "Error in f() : something failed", 
    "Execution halted")
  expect_equal(appStepDone(log, ok = FALSE), "05_record_fil")
  expect_equal(appStepDone(log[1:6], ok = TRUE), "01_taxa")
  expect_null(appStepDone(log[1:2], ok = FALSE))
  s <- appLogSummary(log)
  expect_equal(s$error, "something failed")
  expect_equal(s$warnings, "3 stems have no `code`")
})

test_that("uploaded tables are formatted and run", {
  skip_if(nzchar(Sys.getenv("INV_TEST_SKIP_RUN")), "INV_TEST_SKIP_RUN is set")
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  data_dir <- "./vignettes/worked_example/data-raw/data"
  p <- appParamBuild(appValues(agbd_diam_min_cm = 0, 
    raw_dir = file.path(dir, "L0", "v1"), out_dir = file.path(dir, "out")))
  indir <- p$raw_dir
  dir.create(indir, recursive = TRUE)
  file.copy(file.path(data_dir, "wfo_cache.csv"), file.path(dir, "L0"))

  # Tables as a user may upload them: without the columns which can be 
  # filled in, with dates, with a column which is not in the template, and 
  # corners in longitude and latitude
  stem <- read.csv(file.path(data_dir, "stem.csv"), colClasses = "character")
  stem$measurement_date <- decFormat(as.numeric(stem$measurement_date))
  stem <- stem[, !names(stem) %in% c("record_id", "site_id", "acquisition_id", 
    "tree_id", "measurement_date_res", "notes", "height_allometry")]
  stem$my_column <- "x"
  write.csv(stem, file.path(indir, "stem.csv"), row.names = FALSE, na = "")
  pt <- read.csv(file.path(data_dir, "pt.csv"))
  ll <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(pt, 
    coords = c("rover_easting_utm_m", "rover_northing_utm_m"), crs = pt$crs_epsg[1]), 4326))
  write.csv(data.frame(plot_id = pt$plot_id, point_id = pt$point_id, 
    x_rel_m = pt$x_rel_m, y_rel_m = pt$y_rel_m, longitude = ll[, 1], latitude = ll[, 2]),
    file.path(indir, "pt.csv"), row.names = FALSE)
  file.copy(file.path(data_dir, "plot.csv"), indir)
  file.copy(file.path(data_dir, "hd.csv"), file.path(indir, "height.csv"))

  acq_dir <- file.path(dir, "site_config", "Site1", "2024")
  p_file <- file.path(acq_dir, "v1", "param.yaml")
  appParamWrite(p, p_file)
  writeLines(app_fmt_script, file.path(acq_dir, "fmt.R"))
  expect_true(appFmtIsApp(file.path(acq_dir, "fmt.R")))
  expect_false(appFmtIsApp("./tests/fixture/site_config/Site1/2024/fmt.R"))

  run <- suppressWarnings(suppressMessages(runSite(p_file, to = "05_record_fil")))
  out <- file.path(run$ver_dir, "fmt")
  stem_out <- read.csv(file.path(out, "stem.csv"))
  stem_in <- read.csv(file.path(data_dir, "stem.csv"))
  expect_equal(names(stem_out), read.csv("./templates/stem_cols.csv")$column_name)
  expect_equal(stem_out$measurement_date, stem_in$measurement_date, tolerance = 0.002)
  expect_equal(stem_out$measurement_date_res, stem_in$measurement_date_res)
  expect_equal(stem_out$diam_cm, stem_in$diam_cm)
  expect_equal(stem_out$tree_id, stem_out$stem_id)
  expect_equal(stem_out$record_id, seq_len(nrow(stem_in)))
  pt_out <- read.csv(file.path(out, "plot_pt.csv"))
  expect_equal(pt_out$rover_easting_utm_m, pt$rover_easting_utm_m, tolerance = 1e-6)
  expect_equal(pt_out$crs_epsg, pt$crs_epsg)
  expect_true(file.exists(file.path(out, "height.csv")))
  expect_false(file.exists(file.path(out, "wd.csv")))

  # A table without a column which is needed stops with its name
  write.csv(stem[, names(stem) != "diam_cm"], file.path(indir, "stem.csv"), 
    row.names = FALSE, na = "")
  expect_error(suppressWarnings(suppressMessages(runSite(p_file, to = "fmt"))), 
    "missing columns: diam_cm")
})

test_that("figures of the effect of choices follow the choices", {
  source("./app/preview.R", local = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # Stems: the status follows the checks of 05_record_fil.R
  stem <- data.frame(plot_id = "P1", 
    code = c("AS", "AS", "AS", "ASB", "S", "A", "AT", "", "AS", "AS"),
    diam_cm = c(30, 8, 12, 40, 50, 20, 25, 15, NA, 22),
    growth_form = c("tree", "tree", "tree", "tree", NA, NA, NA, NA, "tree", "liana"))
  plot <- data.frame(plot_id = "P1", meas_diam_min_cm = 5)
  st <- appStemStatus(stem, plot, 10, TRUE, "liana")
  expect_equal(st[1:5], c("Used for AGB density", "Below the minimum diameter",
    "Used for AGB density", "Used for AGB density", "Dead"))
  expect_equal(st[6:10], c("Not standing", "No AGB: missing, or broken below POM",
    "No AGB: missing, or broken below POM", "Used for AGB density", "Excluded growth form"))
  expect_equal(sum(appStemStatus(stem, plot, 15, FALSE, character()) == 
    "Used for AGB density"), 3)
  # The threshold of the plot is used where it is larger
  plot$meas_diam_min_cm <- 35
  expect_equal(sum(appStemStatus(stem, plot, 10) == "Below the minimum diameter"), 4)
  n <- appPreviewStems(stem, plot, 10, TRUE, "liana")
  expect_equal(sum(n), nrow(stem))

  # Height: the curve of the formula, with an interval from sigma
  eq <- list(formula = "a * D^b / (k + D^b)", 
    parameters = c(a = 57.1, b = 0.73, k = 21.79), sigma = 0.181, link = "log")
  cv <- appPreviewHeight(eq, data.frame(diam_cm = c(10, 50), height_m = c(12, 30)), 120)
  expect_equal(max(cv$D), 120)
  expect_equal(cv$H[200], 57.1 * 120^0.73 / (21.79 + 120^0.73))
  expect_equal(cv$hi / cv$H, rep(exp(1.96 * 0.181), 200))
  eq$link <- "identity"
  expect_equal(appPreviewHeight(eq)$lo[1], appPreviewHeight(eq)$H[1] - 1.96 * 0.181)
  expect_null(appPreviewHeight(NULL, NULL))

  # Height: least-squares fits of the forms of model, as ../03_height.R
  # compares them, with a curve for each form fitted
  hd <- read.csv("./vignettes/worked_example/data-raw/data/hd.csv")
  fits <- appHeightFits(hd)
  expect_equal(names(fits$models), names(app_height_forms))
  comp <- suppressMessages(BIOMASS::modelHD(hd$diam_cm, hd$height_m, bayesian = FALSE,
    useCache = FALSE, drawGraph = FALSE))
  expect_equal(unname(fits$rse), comp$RSE)
  cv <- appPreviewHeight(NULL, hd, 200, fits)
  expect_equal(names(cv), c("D", names(app_height_forms)))
  expect_equal(max(cv$D), 200)
  expect_equal(cv$weibull[50], BIOMASS::retrieveH(cv$D[50], fits$models$weibull)$H)
  expect_match(appHeightFitsNote(fits, "best"), "Of these least-squares fits, Weibull has the lowest")
  one <- appHeightFits(hd, "log2")
  expect_equal(names(appPreviewHeight(NULL, hd, NULL, one)), c("D", "log2"))
  expect_match(appHeightFitsNote(one, "log2"), "^Curve of the Log-quadratic")
  expect_no_match(appHeightFitsNote(one, "log2"), "lowest")
  # A form which can't be fitted is left out, and named in the note
  local({
    fit_hd <- BIOMASS::modelHD
    local_mocked_bindings(modelHD = function(..., method) {
      if (method == "michaelis") stop("singular gradient")
      fit_hd(..., method = method)
    }, .package = "BIOMASS")
    f <- appHeightFits(hd)
    expect_equal(f$failed, "michaelis")
    expect_equal(names(appPreviewHeight(NULL, hd, NULL, f))[-1], c("log1", "log2", "weibull"))
    expect_match(appHeightFitsNote(f), "Could not be fitted by least squares: Michaelis-Menten.")
  })
  # Too few measurements: no curve
  few <- appHeightFits(hd[1:10, ])
  expect_length(few$models, 0)
  expect_match(appHeightFitsNote(few), "at least 15 height measurements")
  expect_null(appPreviewHeight(NULL, hd[1:10, ], NULL, few))
  expect_null(appHeightFitsNote(appHeightFits(NULL)))

  # AGB: in Mg, and allometries which use H need a height model
  models <- list(
    site = list(formula = "a * (WD * D^2 * H)^b", parameters = c(a = 0.0673, b = 0.976),
      units = "kg"),
    palm = list(formula = "exp(a + b * log(D))", 
      parameters = c(a = -3.3488 - log(1000), b = 2.7483), units = "Mg"))
  out <- appPreviewAgb(models, NULL)
  expect_equal(attr(out, "skipped"), "site")
  expect_equal(out$palm, exp(-3.3488 + 2.7483 * log(out$D)) / 1000)
  out <- appPreviewAgb(models, eq, wd = 0.5, diam_max = 100)
  h <- 57.1 * out$D^0.73 / (21.79 + out$D^0.73)
  expect_equal(out$site, 0.0673 * (0.5 * out$D^2 * h)^0.976 / 1000)
  expect_equal(max(out$D), 100)

  # Quadrats: the grid is aligned as in 06_quad.R
  g <- appQuadGrid(c(0, 250), c(0, 250), c(100, 100), "centre")
  expect_equal(g$x, c(25, 125, 225))
  expect_equal(g$n, 4)
  expect_equal(g$left_out, 1 - 4 * 1e4 / 250^2)
  g <- appQuadGrid(c(0, 250), c(0, 100), c(100, 100), "corner")
  expect_equal(list(g$x, g$y, g$n), list(c(0, 100, 200), c(0, 100), 2))
  expect_equal(appQuadGrid(c(0, 250), c(0, 100), c(100, 100), c(50, 0))$x, c(50, 150, 250))
  expect_equal(appQuadGrid(c(0, 500), c(0, 500), c(100, 100))$left_out, 0)
  expect_equal(appQuadGrid(c(0, 50), c(0, 50), c(100, 100))$n, 0)
  pt <- data.frame(plot_id = rep(c("P1", "P2"), each = 4), corner = "TRUE",
    x_rel_m = c(0, 0, 500, 500, 0, 0, 250, 250), y_rel_m = c(0, 500, 500, 0, 0, 250, 250, 0))
  res <- appPreviewQuad(pt, c(100, 100), "centre", 0.1)
  expect_equal(res$n_quad, c(25, 4))
  expect_equal(res$ok, c(TRUE, FALSE))
})

test_that("plot polygons are fitted with each method", {
  skip_if_not(exists("plotPolygonFit", asNamespace("BIOMASS")))
  source("./app/preview.R", local = TRUE)
  pt <- read.csv("./vignettes/worked_example/data-raw/data/pt.csv")
  fit <- appPolyFit(pt)
  expect_setequal(unique(fit$corner$method), c("procrustes", "affine", "exact"))
  expect_equal(nrow(fit$corner), 12)
  # The corners of the exact method are the GNSS points
  expect_true(all(fit$corner$shift_m[fit$corner$method == "exact"] < 1e-6))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  res <- appPreviewPoly(fit, "affine")
  expect_equal(nrow(res), 3)
  expect_null(appPreviewPoly(appPolyFit(pt[0, ])))
})

test_that("stems of a run are read with their IDs", {
  source("./app/preview.R", local = TRUE)
  d <- tempfile()
  dir.create(file.path(d, "fmt"), recursive = TRUE)
  dir.create(file.path(d, "04_agb_stem"))
  expect_null(appStemPoints(d, "agb"))
  write.csv(data.frame(record_id = 1:3, plot_id = "01", tree_id = c("a", "b", "c"),
    stem_id = c("a1", "b1", "c1"), taxon_name = c("x y", NA, "z"), diam_cm = c(10, NA, 30)),
    file.path(d, "fmt", "stem.csv"), row.names = FALSE)
  write.csv(data.frame(record_id = c(3, 1, 2), agb_Mg = c(0.9, 0.05, 0.1)),
    file.path(d, "04_agb_stem", "stem_agb.csv"), row.names = FALSE)
  x <- appStemPoints(d, "agb")
  expect_equal(x$record_id, c("1", "3"))
  expect_equal(x$plot_id, c("01", "01"))
  expect_equal(x$value, c(50, 900))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_silent(appPlotStemPoints(x, "Stem AGB (kg)", "3"))
})

test_that("names without a match are chosen by hand and saved in the WFO cache", {
  source("./app/taxa.R", local = TRUE)
  expect_equal(appTaxaKey(c("Pouteria cf. caimito", "Inga  sp.", "??", NA)),
    c("pouteria caimito", "inga", NA, NA))
  # A mock of World Flora Online
  nm <- function(id, name, role = "accepted", acc = NULL) {
    x <- list(id = id, fullNameStringNoAuthorsPlain = name, authorsString = "Auth.",
      nomenclaturalStatus = "valid", role = role, rank = "species", wfoPath = "x/y")
    x$currentPreferredUsage <- list(hasName = if (is.null(acc)) x[1:7] else acc[1:7])
    x
  }
  acc <- nm("wfo-0000000001", "Pouteria caimito")
  old <- options(inv.wfo_mock = function(query, value) switch(query,
    match = list(taxonNameMatch = list(match = NULL, candidates = if (value == "pouteria caimitto") {
      list(nm("wfo-0000000003", "Pouteria zzz", "unplaced"),
        nm("wfo-0000000002", "Pouteria caimitoides", "synonym", acc), acc)
    } else {
      list()
    })),
    id = list(taxonNameById = if (value == "wfo-0000000001") acc),
    classification = list(classifications = list(list(id = "2025-06"))),
    concept = list(taxonConceptById = list(path = list(
      list(hasName = list(rank = "family", fullNameStringNoAuthorsPlain = "Sapotaceae")),
      list(hasName = list(rank = "genus", fullNameStringNoAuthorsPlain = "Pouteria")),
      list(hasName = list(rank = "species", fullNameStringNoAuthorsPlain = "Pouteria caimito")))))))
  on.exit(options(old), add = TRUE)
  res <- appWfoCandidates("pouteria caimitto")
  expect_null(res$error)
  # The closest name first
  expect_equal(vapply(res$candidates, `[[`, character(1), "id"),
    c("wfo-0000000001", "wfo-0000000002", "wfo-0000000003"))
  expect_match(appWfoLabel(res$candidates[[2]]), "synonym.*Accepted name: Pouteria caimito")
  expect_length(appWfoCandidates("zzz")$candidates, 0)
  expect_error(appWfoById("123"), "WFO ID")
  expect_null(appWfoById("wfo-0000000007"))
  entry <- appWfoEntry("pouteria caimitto", res$candidates[[2]])
  expect_equal(entry$method, "MANUAL")
  expect_equal(entry[c("familyAcc", "genusAcc", "speciesAcc")],
    list(familyAcc = "Sapotaceae", genusAcc = "Pouteria", speciesAcc = "caimito"))
  # The choice is written to the cache file, with the names matched before
  f <- file.path(tempfile(), "wfo_cache.csv")
  dir.create(dirname(f))
  file.copy("./vignettes/worked_example/data-raw/data/wfo_cache.csv", f)
  n <- nrow(read.csv(f))
  appWfoCacheAdd(f, entry, wfoCacheRead, wfoCacheWrite)
  x <- read.csv(f)
  expect_equal(nrow(x), n + 1)
  row <- x[x$submitted_name == "pouteria caimitto", ]
  expect_equal(row$method, "MANUAL")
  expect_equal(row$accepted_fullNameStringNoAuthorsPlain, "Pouteria caimito")
  # BIOMASS::correctTaxo() uses it, without the API
  wfoCacheRead(f)
  out <- suppressMessages(BIOMASS::correctTaxo("Pouteria caimitto", interactive = FALSE,
    useCache = TRUE, useAPI = FALSE))
  expect_equal(out$nameAccepted, "Pouteria caimito")
  expect_equal(out$familyAccepted, "Sapotaceae")
  appWfoCacheDrop(f, "pouteria caimitto", wfoCacheRead, wfoCacheWrite)
  expect_equal(nrow(read.csv(f)), n)
  # Names of a run which were not matched
  d <- tempfile()
  dir.create(file.path(d, "report"), recursive = TRUE)
  expect_null(appTaxaUnmatched(d))
  write.csv(data.frame(nameOriginal = c("a b", "Pouteria cf. x", "c d", "?"),
    nameAccepted = c("A b", NA, NA, NA), familyAccepted = c("F", NA, "G", NA),
    method = NA, n_stem = c(5, 2, 9, 1)), file.path(d, "report", "taxa_review.csv"),
    row.names = FALSE)
  un <- appTaxaUnmatched(d)
  expect_equal(un$name, c("c d", "Pouteria cf. x"))
  expect_equal(un$key, c("c d", "pouteria x"))
})

test_that("progress of a run is read from its log", {
  log <- c("Parameters", "fmt.R", "x", "05_record_fil.R", "01_taxa.R",
    "Matching taxonomic names: 2 / 4")
  pr <- appRunProgress(log, "fmt", "02_wd")
  expect_equal(pr[c("i", "n", "label", "detail")],
    list(i = 3L, n = 4L, label = "Taxonomy", detail = "part 2 of 4"))
  expect_equal(pr$frac, (2 + 1.5 / 4) / 4)
  expect_equal(appRunProgress(character(0), "fmt", "11_report")$frac, 0)
  pr <- appRunProgress(c("07_agb_mc.R", "1 / 5 - 1 (3 trees)", "5 / 5 - 5 (2 trees)"),
    "07_agb_mc", "08_stem_summ")
  expect_equal(pr$frac, 0.45)
})

test_that("inputs filled from a parameters file are found, with their value and page", {
  p <- list(site_id = "Site1", raw_dir = "./dat/L0", quad_dim = c(20, 25),
    quad_grid_tol = 0.5, multi_stem_method = "stem", diam_error = 0.1,
    corner_error = "residual",
    rocrate = list(author_name = "A Name", licence = "CC-BY-4.0"),
    agb_custom = list(formula = "a * D^b", parameters = list(a = 1, b = 2), sigma = 0))
  x <- appFromFile(p)
  expect_true(all(c("site_id", "raw_dir", "quad_dim_x", "quad_dim_y", "quad_grid_tol",
    "multi_stem_method", "diam_error", "diam_error_sd", "corner_error", "author_name",
    "agb_custom_formula", "agb_custom_sigma") %in% names(x)))
  # Not given by the file, or without an input
  expect_false(any(c("acquisition_id", "out_dir", "corner_error_sd", "author_email",
    "licence", "agb_custom_link") %in% names(x)))
  # A parameter given as its default is marked as well
  expect_equal(x$multi_stem_method, "stem")
  # A percentage on the page
  expect_equal(x$quad_grid_tol, 50)
  # A default directory is the path the app fills in, not the empty input
  d <- appDirs("Site1", "2024", "v1")
  x_dir <- appFromFile(list(site_id = "Site1", acquisition_id = "2024",
    product_version = "v1", raw_dir = d$raw_dir, out_dir = d$out_dir))
  expect_equal(x_dir$raw_dir, d$raw_dir)
  expect_equal(x_dir$out_dir, d$out_dir)
  # Tables are marked only when found in the raw data directory of the file
  expect_true(appIsBaseRawDir("./dat/L0", p))
  expect_true(appIsBaseRawDir("dat/L0/", p))
  expect_false(appIsBaseRawDir("./dat/L1", p))
  expect_true(appIsBaseRawDir(d$raw_dir, list(site_id = "Site1", acquisition_id = "2024")))
  expect_false(appIsBaseRawDir(d$raw_dir, NULL))
  expect_equal(appInputPage(c("site_id", "raw_dir", "quad_dim_x", "diam_error_sd",
    "agb_custom_formula", "author_name")),
    c("site", "data", "quad", "mc", "agb", "site"))
  expect_true(appSameValue(50, 50L))
  expect_true(appSameValue("", NULL))
  expect_true(appSameValue(NA, ""))
  expect_false(appSameValue("a", "b"))
  expect_false(appSameValue(1, NULL))
})

test_that("the download of the outputs is named as the L1, L2 and L3 files", {
  d <- tempfile("zip_")
  p <- list(site_id = "Site1", acquisition_id = "2024", product_version = "v1")
  expect_equal(appZipName(p, d, "v0.2"), "Site1_INV_2024_v1_v0-2.zip")
  # The software version of the outputs, not of the code now
  dir.create(file.path(d, "L1"), recursive = TRUE)
  writeLines("a", file.path(d, "L1", "Site1_INV_2024_v1_v0-1_L1_stem.csv"))
  expect_equal(appZipName(p, d, "v0.2"), "Site1_INV_2024_v1_v0-1.zip")
  unlink(d, recursive = TRUE)
})

test_that("the cache of name matches is kept with the outputs", {
  d <- tempfile("wfo_")
  indir <- file.path(d, "L0", "v1")
  out <- file.path(d, "out")
  dir.create(indir, recursive = TRUE)
  f <- file.path(out, "01_taxa", "wfo_cache.csv")
  expect_equal(appWfoPath(indir, out), f)
  expect_equal(appWfoPath(indir, out, seed = TRUE), f)
  expect_false(dir.exists(out))
  # A cache supplied with the raw data is read, and copied to add matches
  writeLines("a", file.path(d, "L0", "wfo_cache.csv"))
  expect_equal(appWfoPath(indir, out), file.path(d, "L0", "wfo_cache.csv"))
  expect_false(dir.exists(out))
  expect_equal(appWfoPath(indir, out, seed = TRUE), f)
  expect_equal(readLines(f), "a")
  expect_equal(appWfoPath(indir, out), f)
  unlink(d, recursive = TRUE)
})

test_that("existing outputs and parameters files are found before they are overwritten", {
  d <- tempfile("over_")
  dir.create(file.path(d, "fmt"), recursive = TRUE)
  expect_equal(appOutputsExisting(file.path(d, "none")), 0)
  expect_equal(appOutputsExisting(d), 0)
  writeLines("a", file.path(d, "wfo_cache.csv"))
  expect_equal(appOutputsExisting(d), 0)
  writeLines("a", file.path(d, "fmt", "stem.csv"))
  dir.create(file.path(d, "report"))
  writeLines("a", file.path(d, "report", "site_summary.csv"))
  expect_equal(appOutputsExisting(d), 2)
  # Outputs are in the output directory itself, which can hold other files:
  # only files in the directories written by the pipeline are outputs
  writeLines("a", file.path(d, "notes.txt"))
  dir.create(file.path(d, "L0"))
  writeLines("a", file.path(d, "L0", "stem.csv"))
  expect_equal(appOutputsExisting(d), 2)
  f1 <- file.path(d, "a.yaml")
  f2 <- file.path(d, "b.yaml")
  expect_false(appParamDiffers(f1, f2))
  writeLines(c("# Written 2026-01-01", "site_id: A", "", "nsim: 50"), f1)
  writeLines(c("# Written 2026-12-04", "site_id: A", "nsim: 50  "), f2)
  expect_false(appParamDiffers(f1, f2))
  writeLines(c("site_id: A", "nsim: 100"), f2)
  expect_true(appParamDiffers(f1, f2))
})

test_that("appEqFileCheck() checks files of custom models", {
  f <- tempfile(fileext = ".csv")
  write.csv(data.frame(a = rnorm(5), b = rnorm(5), sigma = 0.2), f, row.names = FALSE)
  expect_null(appEqFileCheck(f, "draws"))
  write.csv(data.frame(a = c("x", "y"), b = 1:2), f, row.names = FALSE)
  expect_match(appEqFileCheck(f, "draws"), "not numbers: a")
  writeLines(character(0), f)
  expect_match(appEqFileCheck(f, "draws"), "can't be read")
  r <- tempfile(fileext = ".rds")
  saveRDS(lm(dist ~ speed, cars), r)
  expect_match(appEqFileCheck(r, "model"), "not a model fitted with brms")
  saveRDS(structure(list(), class = "brmsfit"), r)
  expect_null(appEqFileCheck(r, "model"))
  expect_match(appEqFileCheck(f, "model"), "readRDS")
})

test_that("appDiamError() estimates the error of repeat diameter measurements", {
  e <- new.env()
  source("./func.R", local = e)
  source("./app/preview.R", local = TRUE)
  d <- "./vignettes/worked_example/data-raw/data"
  stem <- read.csv(file.path(d, "stem.csv"))
  dup <- read.csv(file.path(d, "stem_dup.csv"))

  # Pairs are those of the pipeline
  pairs <- e$dupPairs(dup, stem)
  expect_equal(nrow(pairs), nrow(dup))
  expect_true(all(c("record_id_dup", "diam_cm", "diam_cm_dup", "status") %in% names(pairs)))
  expect_true(all(pairs$status == "used"))
  expect_equal(pairs$diam_cm, stem$diam_cm[e$dupMatch(dup, stem)])

  # Pairs which are not used, with the first reason which applies
  bad <- dup[1:5, ]
  bad$stem_id[1] <- "not_a_stem"
  bad$pom_m[2] <- bad$pom_m[2] + 1
  bad$measurement_date[3] <- bad$measurement_date[3] + 2
  bad$diam_cm[4] <- bad$diam_cm[4] + 50
  expect_equal(e$dupPairs(bad, stem)$status, c("excluded: stem not found", 
    "excluded: different POM", "excluded: more than one year apart", 
    "excluded: likely data error", "used"))

  skip_if_not(exists("fitDiamError", envir = asNamespace("BIOMASS"), inherits = FALSE))
  x <- appDiamError(dup, stem, e$dupPairs, e$decDate)
  expect_null(x$msg)
  expect_equal(x$n_used, nrow(dup))
  expect_true(x$fit$a >= 0 && x$fit$b >= 0)
  expect_equal(x$fit$n, nrow(dup))
  # Tables as uploaded: every column is text, and dates can be written as dates
  txt <- function(y) as.data.frame(lapply(y, as.character), stringsAsFactors = FALSE)
  dup2 <- txt(dup)
  dup2$measurement_date <- "2024-08-05"
  x2 <- appDiamError(dup2, txt(stem), e$dupPairs, e$decDate)
  expect_equal(x2$fit$a, x$fit$a)
  expect_equal(x2$fit$b, x$fit$b)
  # Too few pairs, or columns which are missing
  few <- appDiamError(dup[1:10, ], stem, e$dupPairs, e$decDate)
  expect_null(few$fit)
  expect_match(few$msg, "Only 10 pairs")
  expect_match(appDiamError(dup[, "diam_cm", drop = FALSE], stem, e$dupPairs, e$decDate)$msg,
    "plot_id, stem_id and diam_cm")
  f <- tempfile(fileext = ".png")
  png(f)
  appPreviewDiamError(x)
  appPreviewDiamError(few)
  dev.off()
  expect_true(file.size(f) > 0)
})

test_that("the effect of choices is worked out from the uploaded tables", {
  source("./app/preview.R", local = TRUE)
  e <- new.env()
  source("./func.R", local = e)
  stem <- data.frame(
    plot_id = c("P1", "P1", "P1", "P1", "P2", "P2", "P2", "P2"),
    tree_id = c("a", "a", "b", "c", "d", "e", "f", "g"),
    code = c("AS", "AS", "AS", "DS", "AS", "AS", "AF", "AS"),
    diam_cm = c(20, 30, NA, 15, 40, 12, 50, 25),
    x_rel_m = c(5, 5, 10, 20, NA, 103, 50, -8),
    y_rel_m = c(5, 5, 10, 20, NA, 50, 50, 50),
    subplot_id = c(NA, NA, NA, NA, "s1", NA, NA, NA),
    pom_m = c(1.3, 2.5, 1.3, 1.3, 3, NA, 1.3, 1.3),
    growth_form = c("tree", "tree", "tree", "tree", "tree", "tree", "tree", "palm"),
    taxon_name = c("Inga alba", "Inga alba", "Inga edulis", "Ceiba pentandra", "Ceiba pentandra", 
      "Pouteria sp", NA, "Inga alba"),
    stringsAsFactors = FALSE)
  expect_equal(appStemLive(stem), c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE))

  x <- appInfoMissing(stem)
  expect_equal(x$n_live, 6)
  expect_equal(x$diam$n, 1)
  expect_equal(x$diam$plots, "1 in plot P1")
  expect_equal(c(x$xy$n, x$xy$n_tree, x$xy$n_subplot), c(1, 1, 1))

  pt <- data.frame(plot_id = rep(c("P1", "P2"), each = 4), corner = TRUE,
    x_rel_m = rep(c(0, 100, 100, 0), 2), y_rel_m = rep(c(0, 0, 100, 100), 2))
  o <- appInfoOutside(stem, pt, 5)
  expect_equal(c(o$n, o$n_out, o$n_keep, o$n_drop), c(5, 2, 1, 1))
  expect_equal(o$max_m, 8)
  expect_equal(appInfoOutside(stem, pt, 0)$n_keep, 0)
  expect_null(appInfoOutside(stem, NULL))

  wd <- data.frame(taxon_name = c("inga alba", "Ceiba speciosa", "Swartzia"), wood_density_gcm3 = c(0.5, 0.4, 0.8))
  w <- appInfoWd(stem, wd)
  expect_equal(c(w$n, w$n_sp, w$n_gen), c(6, 3, 2))

  h <- appInfoHeight(data.frame(diam_cm = c(10, 20, 30), height_m = c(8, 15, NA)), stem)
  expect_equal(h$n, 2)
  expect_equal(h$d_range, c(10, 20))
  expect_equal(c(h$n_above, h$n_below), c(3, 0))
  expect_equal(appInfoHeight(data.frame(diam_cm = numeric(0), height_m = numeric(0)), stem)$n, 0)

  m <- appInfoMulti(stem, 10)
  expect_equal(c(m$n_tree, m$n_multi, m$n_stem_multi), c(4, 1, 2))
  expect_true(m$ratio > 1)
  expect_equal(appInfoMulti(stem, 25)$n_multi, 0)

  # Taper: stems above 1.3 m, without palms, as `taperB()` corrects them
  plot <- data.frame(plot_id = c("P1", "P2"), meas_pom_default_m = c(1.3, 2))
  t0 <- appInfoTaper(stem, plot)
  expect_equal(c(t0$n, t0$n_high), c(5, 3))
  expect_null(t0$diam_corr)
  t1 <- appInfoTaper(stem, plot, "cushman2021", e$taperB, wd = 0.6)
  expect_equal(t1$diam, c(30, 40, 12))
  expect_equal(t1$hom, c(2.5, 3, 2))
  b <- e$taperB(t1$diam, t1$hom, "cushman2021", wd = 0.6)
  expect_equal(t1$diam_corr, t1$diam / exp(-b * (t1$hom - 1.3)))
  expect_true(all(t1$diam_corr >= t1$diam))
  t2 <- appInfoTaper(stem, plot, "cushman2014", e$taperB, sp_terms = c("inga alba" = 0.05))
  expect_equal(t2$n_sp, 1)
  f <- tempfile(fileext = ".png")
  png(f)
  appPreviewTaper(t1)
  appPreviewTaper(t0)
  dev.off()
  expect_true(file.size(f) > 0)

  # Corner error, as the pipeline estimates it, from the example data
  skip_if_not(exists("plotPolygonFit", envir = asNamespace("BIOMASS"), inherits = FALSE))
  ptx <- read.csv("./vignettes/worked_example/data-raw/data/pt.csv")
  fit <- appPolyFit(ptx)
  ce <- appCornerError(fit, "affine", e$cornerErrorSD, e$cornerRmsSD)
  expect_true(is.list(ce$resid) && "plots" %in% names(ce$resid))
  expect_equal(nrow(ce$resid$plots), length(unique(ptx$plot_id)))
  expect_null(appCornerError(fit, "none", e$cornerErrorSD, e$cornerRmsSD))
})

test_that("chosen directories are written relative to the repository root", {
  root <- file.path(tempdir(), "dir_rel")
  dir.create(file.path(root, "dat", "x"), recursive = TRUE, showWarnings = FALSE)
  other <- file.path(tempdir(), "dir_other")
  dir.create(other, showWarnings = FALSE)
  expect_equal(appDirRel(file.path(root, "dat", "x"), root), "./dat/x")
  expect_equal(appDirRel(paste0(file.path(root, "dat", "x"), "/"), root), "./dat/x")
  expect_equal(appDirRel(root, root), ".")
  expect_equal(appDirRel(other, root), normalizePath(other, winslash = "/"))
  # A directory beside the root, with a name which starts the same
  expect_equal(appDirRel(paste0(root, "2"), root),
    normalizePath(paste0(root, "2"), winslash = "/", mustWork = FALSE))
})

test_that("the folder dialog can be replaced and cancelled", {
  old <- options(inv.dir_choose = function(caption, start) "/some/folder")
  expect_equal(appDirChoose("x"), "/some/folder")
  options(inv.dir_choose = function(caption, start) NULL)
  expect_null(appDirChoose("x"))
  options(old)
})

test_that("broken stems and plots filled by quadrats are counted", {
  e <- new.env()
  source("./app/param.R", local = e)
  source("./app/preview.R", local = e)
  stem <- data.frame(plot_id = c("P1", "P1", "P2", "P2"), code = c("AS", "ASB", "ASB", "DSB"))
  b <- e$appInfoBroken(stem)
  expect_equal(b$n_live, 3)
  expect_equal(b$n, 2)
  expect_match(b$plots, "1 in plot P1")
  expect_equal(e$appInfoBroken(stem[1, ])$n, 0)

  pt <- data.frame(plot_id = rep(c("P1", "P2"), each = 4), corner = TRUE,
    x_rel_m = c(0, 0, 100, 100, 0, 0, 100, 100), y_rel_m = c(0, 100, 100, 0, 0, 120, 120, 0))
  expect_equal(e$appInfoQuadFit(pt, c(50, 50)), list(n = 2L, n_exact = 1L))
  expect_equal(e$appInfoQuadFit(pt, c(50, 20))$n_exact, 2)
  expect_equal(e$appInfoQuadFit(pt, c(200, 200))$n_exact, 0)
  expect_null(e$appInfoQuadFit(transform(pt, x_rel_m = NA), c(50, 50)))
})

test_that("wood density estimates are counted by taxonomic level", {
  e <- new.env()
  source("./app/preview.R", local = e)
  f <- tempfile(fileext = ".csv")
  write.csv(data.frame(record_id = 1:6,
    family = c("Fabaceae", "Fabaceae", "Fabaceae", "Lauraceae", NA, NA),
    genus = c("Inga", "Inga", "Inga", NA, NA, NA),
    species = c("alba", "alba", "sp1", NA, NA, NA), stand = "P1",
    meanWD = c(0.5, 0.5, 0.6, 0.55, 0.52, 0.52), sdWD = 0.1,
    levelWD = c("species", "species", "genus", "family", "P1", "P1")), f, row.names = FALSE)
  x <- e$appWdLevels(f)
  expect_equal(x$level, c("Species", "Genus", "Family", "Plot mean"))
  expect_equal(x$n_stem, c(2, 1, 1, 2))
  expect_equal(sum(x$pct_stem), 100, tolerance = 0.2)
  expect_equal(x$n_taxon, c(1, 1, 1, NA))
  expect_equal(x$wd_mean[1], 0.5)
  expect_null(e$appWdLevels(tempfile()))
})

test_that("repeat measurements can have dates as text, and quoted values are trimmed", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("plot_id,stem_id,measurement_date,diam_cm",
    "\"P1 \",\" T1\",2024-07-01,12.5", "P1,T2,2024,\" NA \""), f)
  x <- appFmtTable(f, "stem_dup", read.csv("./templates/stem_dup_cols.csv"), 
    list(site_id = "S"),
    ptFormat, decDate, dateRes)
  expect_equal(x$plot_id, c("P1", "P1"))
  expect_equal(x$stem_id, c("T1", "T2"))
  expect_equal(x$diam_cm, c(12.5, NA))
  expect_true(is.numeric(x$measurement_date))
  expect_equal(floor(x$measurement_date), c(2024, 2024))
})

setwd(old_wd)
