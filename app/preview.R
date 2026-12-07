# Figures which show the effect of choices in the Shiny app, before a step is run
# The functions don't need shiny, so that they can be tested, see ../tests/test_app.R
# They draw with base graphics, and return the values drawn, invisibly

app_pv_col <- list(keep = "#2a78d6", out = "#eb6834", drop = "#b8b7b2",
  third = "#1baf7a", ink = "#0b0b0b", muted = "#52514e", grid = "#e6e5e1")

#' Start a figure: margins, and an empty plot with a light grid
appPvFrame <- function(xlim, ylim, xlab, ylab, main, log = "", asp = NA) {
  op <- par(mar = c(4.2, 4.4, 2.6, 1), mgp = c(2.6, 0.7, 0), las = 1,
    cex.main = 1.05, font.main = 1, col.axis = app_pv_col$muted,
    col.lab = app_pv_col$ink, fg = app_pv_col$muted)
  log_y <- grepl("y", log)
  if (log_y) par(mar = c(4.2, 5.4, 2.6, 1), mgp = c(3.8, 0.7, 0))
  plot(NA, xlim = xlim, ylim = ylim, xlab = if (log_y) "" else xlab, ylab = ylab, main = main,
    log = log, bty = "n", asp = asp, adj = 0, yaxt = if (log_y) "n" else "s")
  if (log_y) {
    at <- 10^seq(floor(log10(ylim[1])), ceiling(log10(ylim[2])))
    axis(2, at = at, labels = format(at, scientific = FALSE, drop0trailing = TRUE,
      trim = TRUE))
    title(xlab = xlab, mgp = c(2.6, 0.7, 0))
  }
  grid(col = app_pv_col$grid, lty = 1, equilogs = FALSE)
  invisible(op)
}

#' A figure with only a message, where there is nothing to draw
appPvEmpty <- function(msg) {
  op <- par(mar = c(0, 0, 0, 0))
  on.exit(par(op))
  plot.new()
  text(0.5, 0.5, paste(strwrap(msg, 70), collapse = "\n"), col = app_pv_col$muted)
  invisible(NULL)
}

#' Value of the formula of a custom model
#'
#' @param formula right-hand side of the equation, checked with `appEqCheck()`
#' @param parameters named numeric vector
#' @param data list of the variables, e.g. `list(D = 1:100)`
#'
#' @return numeric vector
#'
appEqEval <- function(formula, parameters, data) {
  env <- list2env(c(as.list(parameters), data), parent = baseenv())
  out <- as.numeric(eval(str2lang(formula), env))
  rep_len(out, max(lengths(data)))
}

#' How each stem record is used, from the choices of the stem selection page
#'
#' Follows the order of the checks of ../05_record_fil.R, without repeat
#' measurements of the same stem, which are only found when the step is run.
#'
#' @param stem formatted stem table, with `code`, `diam_cm`, `plot_id`, `growth_form`
#' @param plot formatted plot table, with `plot_id`, `meas_diam_min_cm`, or NULL
#' @param diam_min `agbd_diam_min_cm`
#' @param include_broken `include_broken`
#' @param growth_exclude `growth_form_exclude`
#'
#' @return character vector: "Used for AGB density", or why not
#'
appStemStatus <- function(stem, plot = NULL, diam_min = 10, include_broken = TRUE,
  growth_exclude = character()) {
  code <- as.character(stem$code)
  code[is.na(code)] <- ""
  diam <- suppressWarnings(as.numeric(stem$diam_cm))
  thr <- rep(if (is.null(diam_min) || is.na(diam_min)) 0 else diam_min, nrow(stem))
  if (!is.null(plot) && !is.null(plot$meas_diam_min_cm)) {
    p_thr <- suppressWarnings(as.numeric(plot$meas_diam_min_cm))[match(stem$plot_id, plot$plot_id)]
    thr <- pmax(thr, p_thr, na.rm = TRUE)
  }
  gf <- if (is.null(stem$growth_form)) rep(NA, nrow(stem)) else as.character(stem$growth_form)
  out <- rep("Used for AGB density", nrow(stem))
  set <- function(i, label) {
    out[i & out == "Used for AGB density"] <<- label
  }
  set(code == "" | grepl("M", code) | grepl("T", code), "No AGB: missing, or broken below POM")
  set(!grepl("A", code), "Dead")
  set(!grepl("S", code), "Not standing")
  set(!is.na(diam) & diam < thr, "Below the minimum diameter")
  set(grepl("B", code) & !isTRUE(include_broken), "Broken above POM")
  set(!is.na(gf) & gf %in% growth_exclude, "Excluded growth form")
  out
}

app_stem_status <- c("Used for AGB density", "Below the minimum diameter",
  "Excluded growth form", "Broken above POM", "Dead", "Not standing",
  "No AGB: missing, or broken below POM")

#' Figure of stem diameters, by how each stem is used
#'
#' @return table of the number of stems of each status, invisibly
#'
appPreviewStems <- function(stem, plot = NULL, diam_min = 10, include_broken = TRUE,
  growth_exclude = character(), binwidth = 5) {
  status <- factor(appStemStatus(stem, plot, diam_min, include_broken, growth_exclude),
    levels = app_stem_status)
  n <- table(status)
  diam <- suppressWarnings(as.numeric(stem$diam_cm))
  ok <- !is.na(diam) & diam >= 0
  if (!any(ok)) {
    appPvEmpty("No stems with a diameter in the stem table.")
    return(invisible(n))
  }
  # Diameters above the 99.5th percentile are counted in the last class
  top <- max(binwidth * 4, ceiling(stats::quantile(diam[ok], 0.995) / binwidth) * binwidth)
  brk <- seq(0, top, by = binwidth)
  cls <- cut(pmin(diam[ok], top - 1e-9), brk, right = FALSE)
  shown <- names(n)[n > 0]
  m <- table(factor(status[ok], levels = shown), cls)
  col <- c(app_pv_col$keep, app_pv_col$out, app_pv_col$third, "#9a6fd0", "#8a8985",
    "#b8b7b2", "#dcdbd6")[match(shown, app_stem_status)]
  op <- par(mar = c(4.2, 4.4, 2.6, 1), mgp = c(2.6, 0.7, 0), las = 1, cex.main = 1.05,
    font.main = 1, col.axis = app_pv_col$muted, fg = app_pv_col$muted)
  on.exit(par(op))
  barplot(m, col = col, border = "white", space = 0, names.arg = rep("", ncol(m)),
    xlab = "Stem diameter (cm)", ylab = "Stem records",
    main = paste0(n[["Used for AGB density"]], " of ", nrow(stem),
      " stem records are used for AGB density"), adj = 0)
  at <- pretty(brk)
  at <- at[at <= top]
  axis(1, at = at / binwidth, labels = ifelse(at == max(at) & max(diam[ok]) > top,
    paste0(at, "+"), at))
  thr <- if (is.null(diam_min) || is.na(diam_min)) NA else diam_min
  if (!is.na(thr) && thr > 0 && thr < top) {
    abline(v = thr / binwidth, lty = 2, col = app_pv_col$ink)
  }
  legend("topright", legend = paste0(shown, " (", n[shown], ")"), fill = col,
    border = NA, bty = "n", cex = 0.9, text.col = app_pv_col$ink)
  invisible(n)
}

#' Forms of height-diameter model of ../03_height.R, `height_field`, as named
#' by BIOMASS::modelHD(), with their labels and colours in the figure
app_height_forms <- c(log1 = "Log-linear (log1)", log2 = "Log-quadratic (log2)",
  weibull = "Weibull", michaelis = "Michaelis-Menten")
app_height_form_col <- c(log1 = app_pv_col$keep, log2 = app_pv_col$out,
  weibull = app_pv_col$third, michaelis = "#9a6fd0")

#' Least-squares fits of the forms of height-diameter model, for the figure
#'
#' Fitted with BIOMASS::modelHD(bayesian = FALSE), as ../03_height.R compares
#' the forms, which is fast and needs no compilation. The step fits the form
#' used as a Bayesian model with brms, whose curve can differ. A form which
#' can't be fitted, e.g. whose fit does not converge, is left out.
#'
#' @param meas data frame of measurements with `diam_cm` and `height_m`, or NULL
#' @param forms forms of model to fit, names of `app_height_forms`
#'
#' @return list: `n`, the number of measurements with a diameter, `models`,
#'     named list of the models fitted, `rse`, their residual standard error
#'     (m), and `failed`, the forms which could not be fitted
#'
appHeightFits <- function(meas, forms = names(app_height_forms)) {
  D <- suppressWarnings(as.numeric(meas$diam_cm))
  H <- suppressWarnings(as.numeric(meas$height_m))
  ok <- !is.na(D) & !is.na(H) & D > 0
  out <- list(n = sum(ok), models = list(), rse = numeric(), failed = character())
  # BIOMASS::modelHD() needs at least 15 measurements, as ../03_height.R
  if (out$n < 15) {
    out$failed <- forms
    return(out)
  }
  for (f in forms) {
    m <- tryCatch(suppressWarnings(suppressMessages(BIOMASS::modelHD(D = D[ok],
      H = H[ok], method = f, bayesian = FALSE, useCache = FALSE, drawGraph = FALSE))),
      error = function(e) NULL)
    if (is.null(m) || !is.finite(m$RSE)) {
      out$failed <- c(out$failed, f)
    } else {
      out$models[[f]] <- m
      out$rse[[f]] <- m$RSE
    }
  }
  out
}

#' Note under the figure of the least-squares fits
#'
#' @param fits from `appHeightFits()`
#' @param form `height_field`, "best" or a form of model
#'
#' @return character string, or NULL if there are no measurements
#'
appHeightFitsNote <- function(fits, form = "best") {
  if (is.null(fits) || fits$n == 0) {
    return(NULL)
  }
  if (fits$n < 15) {
    return(paste("No curve is drawn: at least 15 height measurements with a",
      "diameter are needed to fit a model."))
  }
  lab <- app_height_forms[names(fits$rse)]
  paste0(
    if (form == "best") {
      paste("Curves of the forms of model fitted by least squares, for",
        "illustration only. The step fits the form used as a Bayesian model with",
        "brms, whose curve can differ.")
    } else {
      paste0("Curve of the ", app_height_forms[[form]], " form, fitted by least ",
        "squares for illustration only. The step fits it as a Bayesian model ",
        "with brms, whose curve can differ.")
    },
    if (form == "best" && length(fits$rse) > 1) {
      k <- which.min(fits$rse)
      paste0(" Of these least-squares fits, ", lab[[k]], " has the lowest ",
        "residual standard error, ", format(round(fits$rse[[k]], 3), nsmall = 3), " m.")
    },
    if (length(fits$failed) > 0) {
      paste0(" Could not be fitted by least squares: ",
        paste(app_height_forms[fits$failed], collapse = ", "), ".")
    })
}

#' Figure of a height-diameter model, over height measurements
#'
#' @param eq list with `formula`, `parameters` (named numeric), `sigma` and
#'     `link`, or NULL to show the measurements only
#' @param meas data frame of measurements with `diam_cm` and `height_m`, or NULL
#' @param diam_max largest diameter of the stem table, or NULL
#' @param fits least-squares fits from `appHeightFits()`, drawn if `eq` is
#'     NULL, or NULL
#'
#' @return data frame of the curve, invisibly. For `fits`, a column of
#'     height for each form fitted
#'
appPreviewHeight <- function(eq = NULL, meas = NULL, diam_max = NULL, fits = NULL) {
  if (!is.null(meas)) {
    meas <- data.frame(D = suppressWarnings(as.numeric(meas$diam_cm)),
      H = suppressWarnings(as.numeric(meas$height_m)))
    meas <- meas[!is.na(meas$D) & !is.na(meas$H) & meas$D > 0, , drop = FALSE]
    if (nrow(meas) == 0) meas <- NULL
  }
  if (is.null(eq) && is.null(meas)) {
    appPvEmpty("No height measurements to show.")
    return(invisible(NULL))
  }
  d_top <- max(c(diam_max, meas$D, if (is.null(diam_max) && is.null(meas)) 150), na.rm = TRUE)
  curve <- NULL
  if (!is.null(eq)) {
    D <- seq(1, d_top, length.out = 200)
    H <- appEqEval(eq$formula, eq$parameters, list(D = D))
    s <- if (is.null(eq$sigma) || is.na(eq$sigma)) 0 else eq$sigma
    curve <- if (identical(eq$link, "identity")) {
      data.frame(D = D, H = H, lo = H - 1.96 * s, hi = H + 1.96 * s)
    } else {
      data.frame(D = D, H = H, lo = H * exp(-1.96 * s), hi = H * exp(1.96 * s))
    }
  }
  # Least-squares fits: a curve for each form, as BIOMASS predicts height
  fit_cv <- NULL
  if (is.null(eq) && !is.null(meas) && length(fits$models) > 0) {
    D <- seq(1, d_top, length.out = 200)
    fit_cv <- data.frame(D = D, lapply(fits$models, function(m) {
      as.numeric(BIOMASS::retrieveH(D = D, model = m)$H)
    }))
  }
  y_fit <- unlist(fit_cv[-1])
  y_fit <- y_fit[is.finite(y_fit)]
  # Curves extrapolated far above the measurements are cut at the top
  y_top <- max(c(meas$H, curve$hi[is.finite(curve$hi)],
    pmin(y_fit, 1.5 * max(c(meas$H, 0)))), na.rm = TRUE)
  op <- appPvFrame(c(0, d_top), c(0, y_top), "Diameter (cm)", "Height (m)",
    if (!is.null(fit_cv)) {
      paste(if (ncol(fit_cv) > 2) "Least-squares fits" else "Least-squares fit",
        "to", nrow(meas), "height measurements")
    }
    else if (is.null(curve)) paste(nrow(meas), "height measurements")
    else if (is.null(meas)) "Height from the model"
    else paste("Height from the model, and", nrow(meas), "height measurements"))
  on.exit(par(op))
  if (!is.null(meas)) {
    points(meas$D, meas$H, pch = 16, cex = 0.6,
      col = grDevices::adjustcolor(app_pv_col$muted, 0.35))
  }
  if (!is.null(fit_cv)) {
    # Dashed beyond the largest measured stem, where the curve is extrapolated
    d_meas <- max(meas$D)
    for (f in names(fit_cv)[-1]) {
      inside <- fit_cv$D <= d_meas
      lines(fit_cv$D[inside], fit_cv[[f]][inside], col = app_height_form_col[[f]], lwd = 2.5)
      beyond <- fit_cv$D >= d_meas - diff(fit_cv$D[1:2])
      if (sum(beyond) > 1) {
        lines(fit_cv$D[beyond], fit_cv[[f]][beyond], col = app_height_form_col[[f]],
          lwd = 2.5, lty = 2)
      }
    }
    f <- names(fit_cv)[-1]
    extrap <- d_top > d_meas
    legend("bottomright", c(paste0(app_height_forms[f], ", RSE ",
      format(round(fits$rse[f], 3), nsmall = 3), " m"),
      if (extrap) "Beyond the largest measured stem", "Measured"),
      bty = "n", cex = 0.9, lwd = c(rep(2.5, length(f)), if (extrap) 1.5, NA),
      lty = c(rep(1, length(f)), if (extrap) 2, NA), pch = c(rep(NA, length(f)), if (extrap) NA, 16),
      col = c(app_height_form_col[f], if (extrap) app_pv_col$muted, app_pv_col$muted),
      pt.cex = 0.8)
    return(invisible(fit_cv))
  }
  if (!is.null(curve)) {
    ok <- is.finite(curve$lo) & is.finite(curve$hi)
    polygon(c(curve$D[ok], rev(curve$D[ok])), c(curve$lo[ok], rev(curve$hi[ok])),
      col = grDevices::adjustcolor(app_pv_col$keep, 0.18), border = NA)
    lines(curve$D, curve$H, col = app_pv_col$keep, lwd = 2.5)
    legend("bottomright", c("Model", "95% of trees, from sigma",
      if (!is.null(meas)) "Measured"), bty = "n", cex = 0.9,
      lwd = c(2.5, NA, NA), pch = c(NA, 15, if (!is.null(meas)) 16),
      col = c(app_pv_col$keep, grDevices::adjustcolor(app_pv_col$keep, 0.3),
        if (!is.null(meas)) app_pv_col$muted), pt.cex = c(1, 1.8, 0.8))
  }
  invisible(curve)
}

#' Figure of AGB against diameter, for allometries given as equations
#'
#' @param models named list of allometries, each a list with `formula`,
#'     `parameters` (named numeric) and `units`, "kg" or "Mg". The formula
#'     gives AGB from D, H and WD
#' @param height list with `formula` and `parameters` of the height-diameter
#'     model, or NULL. Allometries which use H are only drawn if it is given
#' @param wd wood density of the curves (g cm-3)
#' @param diam_max largest diameter drawn (cm)
#'
#' @return data frame of AGB (Mg) with a column for each allometry drawn, with
#'     the names of those not drawn in the attribute "skipped", invisibly
#'
appPreviewAgb <- function(models, height = NULL, wd = 0.6, diam_max = 150) {
  if (is.null(diam_max) || !is.finite(diam_max)) diam_max <- 150
  D <- exp(seq(log(5), log(max(diam_max, 20)), length.out = 200))
  H <- if (!is.null(height)) appEqEval(height$formula, height$parameters, list(D = D))
  out <- data.frame(D = D)
  skipped <- character()
  for (i in names(models)) {
    m <- models[[i]]
    uses_h <- "H" %in% all.vars(str2lang(m$formula))
    if (uses_h && is.null(H)) {
      skipped <- c(skipped, i)
      next
    }
    agb <- appEqEval(m$formula, m$parameters, list(D = D, H = H, WD = wd))
    out[[i]] <- if (identical(m$units, "kg")) agb / 1000 else agb
  }
  attr(out, "skipped") <- skipped
  drawn <- setdiff(names(out), "D")
  if (length(drawn) == 0) {
    appPvEmpty(paste("These allometries use H, so they are drawn once a published",
      "height-diameter model is given on the Height page. Otherwise, see the",
      "figures made when stem biomass is estimated."))
    return(invisible(out))
  }
  y <- unlist(out[drawn])
  y <- y[is.finite(y) & y > 0]
  if (length(y) == 0) {
    appPvEmpty("The allometries give no AGB above zero for these diameters.")
    return(invisible(out))
  }
  op <- appPvFrame(range(D), range(y), "Diameter (cm)", "AGB of a stem (Mg)",
    paste0("AGB from diameter, for a wood density of ", wd, " g cm-3"), log = "xy")
  on.exit(par(op))
  col <- rep_len(c(app_pv_col$keep, app_pv_col$out, app_pv_col$third, "#9a6fd0",
    "#8a8985"), length(drawn))
  for (k in seq_along(drawn)) {
    lines(D, out[[drawn[k]]], col = col[k], lwd = 2.5)
  }
  legend("topleft", drawn, col = col, lwd = 2.5, bty = "n", cex = 0.9)
  invisible(out)
}

#' Quadrats of a plot, from its range of relative coordinates
#'
#' Follows the alignment of the grid in ../06_quad.R.
#'
#' @param x_rng,y_rng range of the relative coordinates of the corners (m)
#' @param quad_dim quadrat dimensions, x and y (m)
#' @param origin "centre", "corner", or the x and y offset (m)
#'
#' @return list with `x` and `y`, the grid lines of whole quadrats, `n`, the
#'     number of quadrats, and `left_out`, the share of the area of the
#'     rectangle which is in no quadrat
#'
appQuadGrid <- function(x_rng, y_rng, quad_dim, origin = "centre") {
  o <- if (identical(origin, "centre")) {
    c(x_rng[1] + (diff(x_rng) %% quad_dim[1]) / 2, y_rng[1] + (diff(y_rng) %% quad_dim[2]) / 2)
  } else if (identical(origin, "corner")) {
    c(x_rng[1], y_rng[1])
  } else {
    c(x_rng[1], y_rng[1]) + as.numeric(origin)
  }
  lines1 <- function(o1, rng, d) {
    n <- floor((rng[2] - o1 + 1e-9) / d)
    if (n < 1) numeric() else o1 + d * 0:n
  }
  x <- lines1(o[1], x_rng, quad_dim[1])
  y <- lines1(o[2], y_rng, quad_dim[2])
  n <- max(length(x) - 1, 0) * max(length(y) - 1, 0)
  area <- diff(x_rng) * diff(y_rng)
  list(x = x, y = y, n = n,
    left_out = if (area > 0) 1 - n * prod(quad_dim) / area else NA_real_)
}

#' Figure of the quadrat grid of each plot
#'
#' @param pt formatted table of plot points, with `plot_id`, `corner`,
#'     `x_rel_m` and `y_rel_m`
#' @param quad_dim,origin see `appQuadGrid()`
#' @param tol `quad_grid_tol`
#' @param max_plots plots to draw, the first ones
#' @param show IDs of the plots to draw, in place of the first `max_plots`
#'
#' @return data frame with a row for each plot: `plot_id`, `n_quad`, `left_out`
#'     and `ok`, whether the area left out is within `tol`, invisibly
#'
appPreviewQuad <- function(pt, quad_dim, origin = "centre", tol = 0.1, max_plots = 6, 
  show = NULL) {
  pt$x <- suppressWarnings(as.numeric(pt$x_rel_m))
  pt$y <- suppressWarnings(as.numeric(pt$y_rel_m))
  corner <- toupper(as.character(pt$corner)) %in% c("TRUE", "T", "1")
  if (any(corner)) pt <- pt[corner, , drop = FALSE]
  pt <- pt[!is.na(pt$x) & !is.na(pt$y), , drop = FALSE]
  if (nrow(pt) == 0 || anyNA(quad_dim) || any(quad_dim <= 0)) {
    appPvEmpty("No plot corners with relative coordinates, or no quadrat dimensions.")
    return(invisible(NULL))
  }
  ids <- unique(as.character(pt$plot_id))
  res <- do.call(rbind, lapply(ids, function(i) {
    p <- pt[pt$plot_id == i, ]
    g <- appQuadGrid(range(p$x), range(p$y), quad_dim, origin)
    data.frame(plot_id = i, n_quad = g$n, left_out = g$left_out,
      ok = !is.na(g$left_out) && g$left_out <= tol + 1e-9)
  }))
  show <- if (is.null(show)) utils::head(ids, max_plots) else intersect(ids, show)
  if (length(show) == 0) {
    show <- utils::head(ids, max_plots)
  }
  op <- par(mfrow = c(ceiling(length(show) / 3), min(length(show), 3)))
  on.exit(par(op))
  for (i in show) {
    p <- pt[pt$plot_id == i, ]
    xr <- range(p$x)
    yr <- range(p$y)
    g <- appQuadGrid(xr, yr, quad_dim, origin)
    r <- res[res$plot_id == i, ]
    op2 <- appPvFrame(xr, yr, "x (m)", "y (m)", paste0(i, ": ", g$n, " quadrat",
      if (g$n == 1) "" else "s", ", ", round(100 * r$left_out, 1), "% left out",
      if (!r$ok) paste0(" (limit ", round(100 * tol, 1), "%)")), asp = 1)
    rect(xr[1], yr[1], xr[2], yr[2], col = grDevices::adjustcolor(app_pv_col$out, 0.25),
      border = app_pv_col$ink, lwd = 1.5)
    if (g$n > 0) {
      rect(min(g$x), min(g$y), max(g$x), max(g$y), col = "#cde2fb", border = NA)
      segments(g$x, min(g$y), g$x, max(g$y), col = app_pv_col$keep)
      segments(min(g$x), g$y, max(g$x), g$y, col = app_pv_col$keep)
    }
    rect(xr[1], yr[1], xr[2], yr[2], border = app_pv_col$ink, lwd = 1.5)
    par(op2)
  }
  invisible(res)
}

#' Plot polygons fitted to GNSS points by each polygon method
#'
#' Fits the plot polygons with BIOMASS::plotPolygonFit(), as ../06_quad.R, once
#' for each method.
#'
#' @param pt plot points, with `plot_id`, `corner`, `x_rel_m`, `y_rel_m`, and
#'     `rover_easting_utm_m` and `rover_northing_utm_m`, or `longitude` and
#'     `latitude`
#' @param max_dist `corner_outlier_dist_m`
#' @param methods polygon methods
#'
#' @return a list with `pt`, the points used, with `x` and `y` (m, projected),
#'     `corner`, a data frame of the fitted corners of each plot and method,
#'     with `shift_m`, the distance to the mean GNSS position of the corner,
#'     `outlier`, a data frame of the points left out of the fit by each
#'     method, and `error`, the error message of each method which failed
#'
appPolyFit <- function(pt, max_dist = 10, methods = c("procrustes", "affine", "exact")) {
  num <- function(i) if (i %in% names(pt)) suppressWarnings(as.numeric(pt[[i]])) else NA_real_
  pt$x_rel_m <- num("x_rel_m")
  pt$y_rel_m <- num("y_rel_m")
  pt$x <- num("rover_easting_utm_m")
  pt$y <- num("rover_northing_utm_m")
  if (all(is.na(pt$x)) && all(c("longitude", "latitude") %in% names(pt))) {
    ll <- cbind(num("longitude"), num("latitude"))
    ok <- stats::complete.cases(ll)
    if (any(ok)) {
      utm <- as.data.frame(BIOMASS::latlong2UTM(ll[ok, , drop = FALSE]))
      pt$x[ok] <- utm$X
      pt$y[ok] <- utm$Y
    }
  }
  pt$corner <- toupper(as.character(pt$corner)) %in% c("TRUE", "T", "1")
  pt$plot_id <- as.character(pt$plot_id)
  pt$rms_e <- num("rover_easting_rms_m")
  pt$rms_n <- num("rover_northing_rms_m")
  pt <- pt[!is.na(pt$x_rel_m) & !is.na(pt$y_rel_m) & !is.na(pt$x) & !is.na(pt$y),
    c("plot_id", "corner", "x_rel_m", "y_rel_m", "x", "y", "rms_e", "rms_n"), drop = FALSE]
  # `raw` keeps the corners and outliers of each method as BIOMASS gives 
  # them, for `appCornerError()`
  out <- list(pt = pt, corner = NULL, outlier = NULL, error = character(), raw = list())
  if (nrow(pt) == 0) {
    return(out)
  }
  for (m in methods) {
    fit <- tryCatch(suppressWarnings(suppressMessages(BIOMASS::plotPolygonFit(
      point_data = pt, method = m, rel_col = c("x_rel_m", "y_rel_m"),
      proj_col = c("x", "y"), corner_col = "corner", plot_col = "plot_id",
      max_dist = max_dist, rm_outliers = TRUE, draw_plot = FALSE, ask = FALSE))),
      error = function(e) conditionMessage(e))
    if (is.character(fit)) {
      out$error[[m]] <- fit
      next
    }
    out$raw[[m]] <- list(corner_coord = as.data.frame(fit$corner_coord),
      outliers = if (!is.null(fit$outliers)) as.data.frame(fit$outliers))
    cc <- as.data.frame(fit$corner_coord)
    cc <- data.frame(method = m, plot_id = as.character(cc$plot_ID), x_rel_m = cc$x_rel,
      y_rel_m = cc$y_rel, x = cc$x_proj, y = cc$y_proj)
    # Distance of each fitted corner to the mean of its GNSS points
    gn <- stats::aggregate(cbind(gx = x, gy = y) ~ plot_id + x_rel_m + y_rel_m,
      pt[pt$corner, , drop = FALSE], mean)
    cc$ord <- seq_len(nrow(cc))
    cc <- merge(cc, gn, all.x = TRUE)
    cc <- cc[order(cc$ord), ]
    cc$shift_m <- sqrt((cc$x - cc$gx)^2 + (cc$y - cc$gy)^2)
    out$corner <- rbind(out$corner, cc[c("method", "plot_id", "x_rel_m", "y_rel_m", "x", "y",
      "shift_m")])
    if (!is.null(fit$outliers) && nrow(fit$outliers) > 0) {
      o <- as.data.frame(fit$outliers)
      out$outlier <- rbind(out$outlier, data.frame(method = m,
        plot_id = as.character(o$plot_ID), x = o$x_proj, y = o$y_proj))
    }
  }
  out
}

app_poly_label <- c(procrustes = "Procrustes", affine = "Affine", exact = "Exact")
app_poly_col <- c(procrustes = "#2a78d6", affine = "#1baf7a", exact = "#eb6834")

#' Figure of the GNSS points of each plot and the polygon fitted by each method
#'
#' As the figure of BIOMASS::check_plot_coords(plot = TRUE), with the three
#' methods together. Coordinates are in metres from the centre of the points
#' of the plot.
#'
#' @param fit value of `appPolyFit()`
#' @param method the polygon method which is chosen, drawn with a thick line
#' @param max_plots plots to draw, the first ones
#' @param show IDs of the plots to draw, in place of the first `max_plots`
#'
#' @return data frame of the largest distance of a fitted corner to its GNSS
#'     position, for each plot and method, invisibly
#'
appPreviewPoly <- function(fit, method = "procrustes", max_plots = 5, show = NULL) {
  if (is.null(fit) || nrow(fit$pt) == 0) {
    appPvEmpty(paste("No plot points with both relative coordinates and GNSS",
      "coordinates in the plot points table."))
    return(invisible(NULL))
  }
  if (is.null(fit$corner)) {
    appPvEmpty(paste0("The plot polygons could not be fitted: ", fit$error[[1]]))
    return(invisible(NULL))
  }
  res <- stats::aggregate(shift_m ~ plot_id + method, fit$corner, max, na.action = stats::na.pass)
  ids <- unique(fit$pt$plot_id)
  ids <- if (is.null(show) || !any(ids %in% show)) utils::head(ids, max_plots) else 
    ids[ids %in% show]
  # One panel for each plot, and one for the key
  n_panel <- length(ids) + 1
  op <- par(mfrow = c(ceiling(n_panel / 3), min(n_panel, 3)))
  on.exit(par(op))
  methods <- unique(fit$corner$method)
  # The chosen method is drawn last, above the others
  methods <- c(setdiff(methods, method), intersect(methods, method))
  any_other <- any(!fit$pt$corner)
  any_out <- !is.null(fit$outlier) && any(fit$outlier$method == method)
  for (i in ids) {
    p <- fit$pt[fit$pt$plot_id == i, ]
    cc <- fit$corner[fit$corner$plot_id == i, ]
    x0 <- mean(range(c(p$x, cc$x)))
    y0 <- mean(range(c(p$y, cc$y)))
    r <- res[res$plot_id == i, ]
    r <- r[match(intersect(names(app_poly_label), r$method), r$method), ]
    op2 <- appPvFrame(range(c(p$x, cc$x)) - x0, range(c(p$y, cc$y)) - y0,
      "Easting (m)", "Northing (m)", paste0(i, ": corners move ",
        paste(format(round(r$shift_m, 1), nsmall = 1, trim = TRUE), collapse = ", "),
        " m"), asp = 1)
    for (m in methods) {
      q <- cc[cc$method == m, ]
      if (nrow(q) > 0) {
        polygon(q$x - x0, q$y - y0, border = app_poly_col[[m]],
          lwd = if (m == method) 3 else 1.5, lty = if (m == method) 1 else 2)
      }
    }
    points(p$x - x0, p$y - y0, pch = ifelse(p$corner, 19, 1), col = app_pv_col$ink, cex = 1.1)
    o <- fit$outlier[fit$outlier$plot_id == i & fit$outlier$method == method, ]
    if (!is.null(o) && nrow(o) > 0) {
      points(o$x - x0, o$y - y0, pch = 4, col = "#d03b3b", cex = 2, lwd = 2)
    }
    par(op2)
  }
  # Key
  m <- intersect(names(app_poly_label), methods)
  op2 <- par(mar = c(0, 0, 0, 0))
  plot.new()
  legend("left", bty = "n", cex = 1, text.col = app_pv_col$ink, y.intersp = 1.3,
    legend = c(paste0(app_poly_label[m], ifelse(m == method, " (chosen)", "")),
      "GNSS point of a corner", if (any_other) "Other GNSS point",
      if (any_out) "Outlier, left out of the fit"),
    col = c(app_poly_col[m], app_pv_col$ink, if (any_other) app_pv_col$ink,
      if (any_out) "#d03b3b"),
    lty = c(ifelse(m == method, 1, 2), NA, if (any_other) NA, if (any_out) NA),
    lwd = c(ifelse(m == method, 3, 1.5), NA, if (any_other) NA, if (any_out) NA),
    pch = c(rep(NA, length(m)), 19, if (any_other) 1, if (any_out) 4))
  text(0.02, 0.92, adj = c(0, 1), cex = 0.9, col = app_pv_col$muted,
    labels = paste(strwrap(paste0("Titles: the furthest a corner is moved from its GNSS ",
      "position by each method, in the order ", paste(app_poly_label[m], collapse = ", "),
      "."), 38), collapse = "\n"))
  par(op2)
  invisible(res)
}

#' Stems of a run with the result of a step, to explore in a figure
#'
#' @param ver_dir directory of the outputs of the run
#' @param what "agb", stem AGB of ../04_agb_stem.R, or "height", heights
#'     predicted by ../03_height.R
#'
#' @return data frame with `record_id`, `plot_id`, `tree_id`, `stem_id`,
#'     `taxon_name`, `diam_cm` and `value`, of stems with a diameter and a
#'     value above zero, or NULL if the outputs are not there
#'
appStemPoints <- function(ver_dir, what = c("agb", "height")) {
  what <- match.arg(what)
  f <- file.path(ver_dir, c("fmt/stem.csv", switch(what,
    agb = "04_agb_stem/stem_agb.csv", height = "03_height/stem_height.csv")))
  if (!all(file.exists(f))) {
    return(NULL)
  }
  stem <- utils::read.csv(f[1], colClasses = "character", na.strings = c("", "NA"))
  val <- utils::read.csv(f[2], colClasses = "character", na.strings = c("", "NA"))
  col <- switch(what, agb = "agb_Mg", height = "height_m_pred")
  out <- stem[c("record_id", "plot_id", "tree_id", "stem_id", "taxon_name")]
  out$diam_cm <- suppressWarnings(as.numeric(stem$diam_cm))
  out$value <- suppressWarnings(as.numeric(val[[col]][match(stem$record_id, val$record_id)]))
  if (what == "agb") out$value <- out$value * 1000
  out <- out[!is.na(out$diam_cm) & !is.na(out$value) & out$diam_cm > 0 & out$value > 0, ]
  rownames(out) <- NULL
  out
}

app_stem_points_lab <- c(agb = "Stem AGB (kg)", height = "Predicted height (m)")

#' Figure of the stems of `appStemPoints()` against diameter, on log axes
#'
#' The graphical parameters are left as they are drawn, so that shiny can
#' find the stems under the pointer.
#'
#' @param x value of `appStemPoints()`
#' @param ylab label of the y axis
#' @param sel `record_id` of stems to highlight
#'
appPlotStemPoints <- function(x, ylab, sel = NULL) {
  appPvFrame(range(x$diam_cm), range(x$value), "Stem diameter (cm)", ylab,
    paste0(nrow(x), " stems. Point at a stem to see its IDs, click to list it below"),
    log = "xy")
  points(x$diam_cm, x$value, pch = 16, cex = 0.6,
    col = grDevices::adjustcolor(app_pv_col$keep, 0.45))
  s <- x[x$record_id %in% sel, , drop = FALSE]
  if (nrow(s) > 0) {
    points(s$diam_cm, s$value, pch = 21, cex = 1.5, lwd = 2, col = app_pv_col$ink,
      bg = app_pv_col$out)
  }
  invisible(x)
}

#' Plots split into groups, to draw a figure with a panel for each plot of a
#' group
#'
#' @param ids IDs of the plots
#' @param per plots in a group
#'
#' @return list of vectors of IDs, named by what the group holds, e.g. 
#'     "Plots 1 to 5 of 12: P01 to P05"
#'
appPlotGroups <- function(ids, per = 6) {
  ids <- unique(as.character(ids))
  g <- split(ids, ceiling(seq_along(ids) / per))
  names(g) <- vapply(seq_along(g), function(i) {
    from <- (i - 1) * per + 1
    to <- from + length(g[[i]]) - 1
    paste0(if (from == to) paste("Plot", from) else paste("Plots", from, "to", to), 
      " of ", length(ids), ": ", g[[i]][1], 
      if (from != to) paste(" to", g[[i]][length(g[[i]])]))
  }, character(1))
  g
}

#' Height of a figure with a panel for each plot, three panels in a row
#'
#' @param n number of panels
#' @param row height of a row of panels, in pixels
#'
appPanelHeight <- function(n, row = 320) {
  max(1, ceiling(n / 3)) * row
}

#' Diameter measurement error estimated from repeat measurements
#'
#' Follows ../07_agb_mc.R, which estimates the error when the step is run:
#' pairs are made with `dupPairs()` of ../func.R and the model is fitted with
#' BIOMASS::fitDiamError()
#'
#' @param stem_dup,stem tables of repeat measurements and of stems, as 
#'     uploaded
#' @param dupPairs,decDate functions of ../func.R
#' @param n_min,n_large pairs needed to estimate the model, and to estimate 
#'     its large errors, as in ../07_agb_mc.R
#'
#' @return list with `pairs`, `n_used`, `excluded` (number of pairs by
#'     reason), `fit`, the model or NULL, and `msg`, why there is no model
#'
appDiamError <- function(stem_dup, stem, dupPairs, decDate, n_min = 30, n_large = 200) {
  num <- function(x) suppressWarnings(as.numeric(x))
  year <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }
    y <- num(x)
    txt <- is.na(y) & !is.na(x) & nzchar(trimws(as.character(x)))
    y[txt] <- vapply(x[txt], function(i) {
      tryCatch(as.numeric(decDate(i)), error = function(e) NA_real_)
    }, numeric(1))
    y
  }
  need <- c("plot_id", "stem_id", "diam_cm")
  miss <- c(if (!all(need %in% names(stem_dup))) "the table of repeat measurements",
    if (!all(need %in% names(stem))) "the stem table")
  if (length(miss) > 0) {
    return(list(msg = paste0("The columns plot_id, stem_id and diam_cm are needed in ",
      paste(miss, collapse = " and "), ".")))
  }
  prep <- function(x) {
    n <- nrow(x)
    data.frame(
      record_id = if (is.null(x$record_id)) seq_len(n) else x$record_id,
      plot_id = as.character(x$plot_id), stem_id = as.character(x$stem_id),
      tree_id = if (is.null(x$tree_id)) NA_character_ else as.character(x$tree_id),
      diam_cm = num(x$diam_cm),
      pom_m = if (is.null(x$pom_m)) NA_real_ else num(x$pom_m),
      measurement_date = if (is.null(x$measurement_date)) NA_real_ else year(x$measurement_date),
      stringsAsFactors = FALSE)
  }
  pairs <- dupPairs(prep(stem_dup), prep(stem))
  used <- pairs$status == "used"
  ex <- table(sub("^excluded: ", "", pairs$status[!used]))
  out <- list(pairs = pairs, n_used = sum(used), 
    excluded = setNames(as.integer(ex), names(ex)), fit = NULL, msg = NULL)
  if (out$n_used < n_min) {
    out$msg <- paste0("Only ", out$n_used, " pairs of measurements can be used, and at least ",
      n_min, " are needed. The step would use the error model of Chave et al. (2004).")
    return(out)
  }
  if (!exists("fitDiamError", envir = asNamespace("BIOMASS"), inherits = FALSE)) {
    out$msg <- "The version of BIOMASS which is installed can't estimate diameter measurement error."
    return(out)
  }
  fit <- tryCatch(BIOMASS::fitDiamError(D1 = pairs$diam_cm[used], D2 = pairs$diam_cm_dup[used],
    large = out$n_used >= n_large), error = function(e) conditionMessage(e))
  if (is.character(fit)) {
    out$msg <- paste("The error model could not be fitted:", fit)
    return(out)
  }
  out$pairs$prob_large <- NA_real_
  out$pairs$prob_large[used] <- fit$pairs$prob_large
  # With few pairs the large errors are those of Chave et al. (2004)
  if (!fit$large) {
    fit$p_large <- 0.05
    fit$sd_large <- 4.64
  }
  out$fit <- fit
  out
}

#' Figure of the differences between repeat diameter measurements, with the
#' fitted error model, as ../07_agb_mc.R draws it
#'
#' @param x value of `appDiamError()`
#'
appPreviewDiamError <- function(x) {
  if (is.null(x$fit)) {
    appPvEmpty(x$msg %||% "No repeat measurements to show.")
    return(invisible(NULL))
  }
  p <- x$pairs[x$pairs$status == "used", , drop = FALSE]
  d <- (p$diam_cm + p$diam_cm_dup) / 2
  diff <- p$diam_cm - p$diam_cm_dup
  big <- !is.na(p$prob_large) & p$prob_large > 0.5
  xs <- seq(min(d), max(d), length.out = 200)
  up <- 1.96 * sqrt(2) * (x$fit$a + x$fit$b * xs)
  ylim <- range(c(diff, up, -up))
  op <- appPvFrame(range(d), ylim, "Mean diameter of the two measurements (cm)",
    "Difference (cm)",
    paste0(nrow(p), " pairs of measurements. Dashed lines: 95% range of small errors"))
  on.exit(par(op))
  abline(h = 0, col = app_pv_col$muted)
  points(d[!big], diff[!big], pch = 16, cex = 0.7, col = adjustcolor(app_pv_col$keep, 0.6))
  points(d[big], diff[big], pch = 16, cex = 0.8, col = app_pv_col$out)
  lines(xs, up, lty = 2, col = app_pv_col$ink)
  lines(xs, -up, lty = 2, col = app_pv_col$ink)
  legend("topright", bg = "white", box.col = NA, pch = 16, cex = 0.85,
    col = c(app_pv_col$keep, app_pv_col$out), legend = c("Small error", "Likely large error"))
  invisible(NULL)
}

# Detail on the effect of choices, from the uploaded tables ----

appNum <- function(x) suppressWarnings(as.numeric(x))

#' Live standing stems of a stem table as uploaded: `code` has A and S, and
#' not M or T, see `app_stem_codes`
appStemLive <- function(stem) {
  code <- toupper(as.character(stem$code %||% rep(NA, nrow(stem))))
  !is.na(code) & grepl("A", code) & grepl("S", code) & !grepl("[MT]", code)
}

#' Numbers by plot as text, largest first, e.g. "12 in plot P1, 3 in plot P2"
appByPlot <- function(plot_id, max = 6) {
  n <- sort(table(as.character(plot_id)), decreasing = TRUE)
  if (length(n) == 0) {
    return("")
  }
  txt <- paste0(trimws(format(as.integer(n), big.mark = ",")), " in plot ", names(n))
  paste0(paste(utils::head(txt, max), collapse = ", "),
    if (length(n) > max) paste0(" and ", length(n) - max, " more plots"))
}

#' Live standing stems without a diameter, and without coordinates
#'
#' @param stem stem table as uploaded
#'
#' @return list with `n_live`, and for stems without a diameter (`diam`) and 
#'     without coordinates (`xy`): `n`, `plots` as text, and for `xy` the
#'     number of trees `n_tree` and of stems with a subplot `n_subplot`
#'
appInfoMissing <- function(stem) {
  live <- appStemLive(stem)
  no_d <- live & is.na(appNum(stem$diam_cm %||% NA))
  no_xy <- live & (is.na(appNum(stem$x_rel_m %||% NA)) | is.na(appNum(stem$y_rel_m %||% NA)))
  tree <- if (is.null(stem$tree_id)) seq_len(nrow(stem)) else 
    paste(stem$plot_id, ifelse(is.na(stem$tree_id), seq_len(nrow(stem)), stem$tree_id))
  sub <- as.character(stem$subplot_id %||% rep(NA, nrow(stem)))
  list(n_live = sum(live),
    diam = list(n = sum(no_d), plots = appByPlot(stem$plot_id[no_d])),
    xy = list(n = sum(no_xy), plots = appByPlot(stem$plot_id[no_xy]),
      n_tree = length(unique(tree[no_xy])),
      n_subplot = sum(no_xy & !is.na(sub) & nzchar(sub))))
}

#' Live standing stems broken above the point of measurement, code B
#'
#' @param stem stem table as uploaded
#'
#' @return list with `n_live`, `n` broken stems and their `plots` as text
#'
appInfoBroken <- function(stem) {
  live <- appStemLive(stem)
  b <- live & grepl("B", toupper(as.character(stem$code %||% rep(NA, nrow(stem)))))
  list(n_live = sum(live), n = sum(b), plots = appByPlot(stem$plot_id[b]))
}

#' Plots which quadrats fill exactly, so that no strip is left out however
#' the grid is aligned
#'
#' @param pt table of plot points as uploaded
#' @param quad_dim quadrat dimensions, x and y
#'
#' @return list with the number of plots `n`, and of those filled `n_exact`,
#'     NULL without plot corners
#'
appInfoQuadFit <- function(pt, quad_dim) {
  x <- appNum(pt$x_rel_m)
  y <- appNum(pt$y_rel_m)
  corner <- toupper(as.character(pt$corner %||% rep("TRUE", nrow(pt)))) %in% c("TRUE", "T", "1")
  ok <- !is.na(x) & !is.na(y) & (corner | !any(corner))
  if (!any(ok)) {
    return(NULL)
  }
  id <- as.character(pt$plot_id)[ok]
  exact <- vapply(unique(id), function(i) {
    g <- appQuadGrid(range(x[ok][id == i]), range(y[ok][id == i]), quad_dim, "corner")
    g$n > 0 && !is.na(g$left_out) && abs(g$left_out) < 1e-6
  }, logical(1))
  list(n = length(exact), n_exact = sum(exact))
}

#' Live standing stems outside their plot
#'
#' The plot is the rectangle of its corner points in field coordinates. The
#' step measures the distance of a tree to the nearest quadrat, which is the
#' same unless the quadrat grid leaves a strip of the plot out
#'
#' @param stem,pt stem and plot point tables as uploaded
#' @param max_dist `outside_max_dist_m`
#'
#' @return list with `n`, stems with coordinates, `n_out`, `n_keep` (within 
#'     `max_dist`), `n_drop`, `max_m` and `plots`, or NULL if there are no 
#'     plot points
#'
appInfoOutside <- function(stem, pt, max_dist = 0) {
  if (is.null(pt) || !all(c("plot_id", "x_rel_m", "y_rel_m") %in% names(pt))) {
    return(NULL)
  }
  px <- appNum(pt$x_rel_m)
  py <- appNum(pt$y_rel_m)
  corner <- toupper(as.character(pt$corner %||% rep("TRUE", nrow(pt)))) %in% c("TRUE", "T", "1")
  ok <- !is.na(px) & !is.na(py) & corner
  if (!any(ok)) {
    return(NULL)
  }
  rng <- function(v) tapply(v[ok], as.character(pt$plot_id[ok]), range)
  rx <- rng(px)
  ry <- rng(py)
  x <- appNum(stem$x_rel_m %||% NA)
  y <- appNum(stem$y_rel_m %||% NA)
  id <- as.character(stem$plot_id)
  sel <- appStemLive(stem) & !is.na(x) & !is.na(y) & id %in% names(rx)
  lim <- function(r, k) vapply(r[id[sel]], `[`, numeric(1), k)
  d <- sqrt(pmax(lim(rx, 1) - x[sel], 0, x[sel] - lim(rx, 2))^2 +
    pmax(lim(ry, 1) - y[sel], 0, y[sel] - lim(ry, 2))^2)
  out <- d > 1e-9
  max_dist <- if (is.null(max_dist) || is.na(max_dist)) 0 else max_dist
  list(n = sum(sel), n_out = sum(out), n_keep = sum(out & d <= max_dist),
    n_drop = sum(out & d > max_dist), max_m = if (any(out)) max(d) else 0,
    plots = appByPlot(id[sel][out]))
}

#' Error of GNSS points estimated as ../06_quad.R estimates it
#'
#' @param fit value of `appPolyFit()`
#' @param method the polygon method
#' @param cornerErrorSD,cornerRmsSD functions of ../func.R
#'
#' @return list with `resid` and `rms`, the values of the two functions, or 
#'     NULL if the method was not fitted
#'
appCornerError <- function(fit, method, cornerErrorSD, cornerRmsSD) {
  raw <- fit$raw[[method]]
  if (is.null(raw)) {
    return(NULL)
  }
  pt <- data.frame(plot_id = fit$pt$plot_id, x_rel_m = fit$pt$x_rel_m, y_rel_m = fit$pt$y_rel_m,
    rover_easting_utm_m = fit$pt$x, rover_northing_utm_m = fit$pt$y, corner = fit$pt$corner,
    rover_easting_rms_m = fit$pt$rms_e, rover_northing_rms_m = fit$pt$rms_n)
  resid <- cornerErrorSD(pt, raw$corner_coord, method, raw$outliers)
  rms <- tryCatch(cornerRmsSD(pt, resid$plots$plot_id, method, raw$outliers),
    error = function(e) NULL)
  list(resid = resid, rms = rms)
}

#' Where the wood density of stems would come from, from names as written
#'
#' Names are compared as they are in the tables, before they are matched to
#' World Flora Online, so the numbers of the step can differ
#'
#' @param stem,wd stem and wood density tables as uploaded
#'
#' @return list with the number of live standing stems `n`, with a name
#'     `n_named`, whose name (`n_sp`) or only genus (`n_gen`) is in the wood 
#'     density table, and the numbers of names, `taxa_*`
#'
appInfoWd <- function(stem, wd) {
  clean <- function(x) tolower(gsub("\\s+", " ", trimws(as.character(x))))
  genus <- function(x) sub(" .*", "", x)
  wn <- clean(wd$taxon_name)
  wn <- unique(wn[!is.na(wn) & nzchar(wn)])
  w_sp <- wn[grepl(" ", wn)]
  live <- appStemLive(stem)
  sn <- clean(stem$taxon_name %||% rep(NA, nrow(stem)))[live]
  named <- !is.na(sn) & nzchar(sn)
  sp <- named & sn %in% wn
  gen <- named & !sp & genus(sn) %in% genus(w_sp)
  list(n = sum(live), n_named = sum(named), n_sp = sum(sp), n_gen = sum(gen),
    taxa = length(unique(sn[named])), taxa_sp = length(unique(sn[sp])),
    taxa_gen = length(unique(sn[gen])), n_wd = length(wn))
}

#' Height measurements against the stems they are used for
#'
#' @param meas data frame of `diam_cm` and `height_m`, from the height table 
#'     and the stem table
#' @param stem stem table as uploaded
#'
#' @return list with the number of measurements `n`, their diameter range 
#'     `d_range`, and the live standing stems larger (`n_above`) and smaller 
#'     (`n_below`) than every measured stem, of `n_stem` with a diameter
#'
appInfoHeight <- function(meas, stem) {
  d <- appNum(meas$diam_cm)
  h <- appNum(meas$height_m)
  ok <- !is.na(d) & !is.na(h) & d > 0 & h > 0
  sd <- appNum(stem$diam_cm %||% NA)[appStemLive(stem)]
  sd <- sd[!is.na(sd)]
  if (!any(ok)) {
    return(list(n = 0, n_stem = length(sd)))
  }
  r <- range(d[ok])
  list(n = sum(ok), d_range = r, n_stem = length(sd), n_above = sum(sd > r[2]),
    n_below = sum(sd < r[1]), d_max_stem = if (length(sd) > 0) max(sd) else NA_real_)
}

#' Multi-stemmed trees, and the effect of the equivalent diameter
#'
#' The effect is a rough guide: it uses the diameter terms of the pantropical
#' allometry of Chave et al. (2014), Eq. 7, so it leaves out the allometry,
#' the wood density and the heights of the site
#'
#' @param stem stem table as uploaded
#' @param diam_min minimum diameter for AGB density
#'
#' @return list with the number of trees `n_tree`, of trees with more than 
#'     one stem `n_multi`, of their stems `n_stem_multi`, their share of 
#'     basal area `ba_share`, and `ratio`, their AGB from the equivalent 
#'     diameter over the sum of their stems
#'
appInfoMulti <- function(stem, diam_min = 0) {
  d <- appNum(stem$diam_cm %||% NA)
  diam_min <- if (is.null(diam_min) || is.na(diam_min)) 0 else diam_min
  sel <- appStemLive(stem) & !is.na(d) & d >= diam_min
  if (is.null(stem$tree_id) || !any(sel)) {
    return(list(n_tree = sum(sel), n_multi = 0))
  }
  d <- d[sel]
  tree <- paste(stem$plot_id[sel], stem$tree_id[sel])
  tree[is.na(stem$tree_id[sel])] <- paste("no tree", which(is.na(stem$tree_id[sel])))
  n <- table(tree)
  multi <- tree %in% names(n)[n > 1]
  f <- function(x) exp(2.673 * log(x) - 0.0299 * log(x)^2)
  d_eq <- sqrt(tapply(d[multi]^2, tree[multi], sum))
  list(n_tree = length(n), n_multi = sum(n > 1), n_stem_multi = sum(multi),
    n_stem = length(d), ba_share = sum(d[multi]^2) / sum(d^2),
    ratio = if (any(multi)) sum(f(d_eq)) / sum(f(d[multi])) else NA_real_)
}

#' Diameters corrected for taper, as ../03_height.R corrects them
#'
#' Before the steps are run the wood density and family of a stem are not
#' known: `wd` is used for every stem, and palms are those with the growth 
#' form "palm"
#'
#' @param stem,plot stem and plot tables as uploaded
#' @param method `taper_method`
#' @param taperB function of ../func.R
#' @param sp_terms named vector, `taper_species`
#' @param custom taper model from `taperCustom()` of ../func.R
#' @param wd wood density used for every stem (g cm-3)
#'
#' @return list with `n`, live standing stems with a diameter, `n_high`, 
#'     those measured above 1.3 m which are corrected, `pom_range`, and if a 
#'     method is given `diam` and `diam_corr` of those stems
#'
appInfoTaper <- function(stem, plot = NULL, method = "none", taperB = NULL, 
  sp_terms = NULL, custom = NULL, wd = 0.6) {
  d <- appNum(stem$diam_cm %||% NA)
  hom <- appNum(stem$pom_m %||% rep(NA, nrow(stem)))
  if (!is.null(plot) && !is.null(plot$meas_pom_default_m)) {
    def <- appNum(plot$meas_pom_default_m)[match(as.character(stem$plot_id), as.character(plot$plot_id))]
    hom <- ifelse(is.na(hom), def, hom)
  }
  palm <- tolower(as.character(stem$growth_form %||% rep(NA, nrow(stem)))) %in% "palm"
  live <- appStemLive(stem) & !is.na(d) & d > 0
  high <- live & !palm & !is.na(hom) & hom > 1.3 + 1e-6
  out <- list(n = sum(live), n_high = sum(high), 
    pom_range = if (any(high)) range(hom[high]) else NULL, method = method)
  if (identical(method, "none") || !any(high) || is.null(taperB)) {
    return(out)
  }
  sp <- rep(0, sum(high))
  if (length(sp_terms) > 0) {
    nm <- tolower(trimws(as.character(stem$taxon_name %||% rep(NA, nrow(stem)))))[high]
    v <- unlist(sp_terms)[match(nm, tolower(names(sp_terms)))]
    sp[!is.na(v)] <- v[!is.na(v)]
  }
  b <- taperB(d[high], hom[high], method, wd = rep(wd, sum(high)), sp_term = sp, custom = custom)
  out$diam <- d[high]
  out$hom <- hom[high]
  out$diam_corr <- d[high] / exp(-b * (hom[high] - 1.3))
  out$n_sp <- sum(sp != 0)
  out
}

#' Figure of the taper correction: the increase of each corrected diameter
#'
#' @param x value of `appInfoTaper()` with a method
#'
appPreviewTaper <- function(x) {
  if (is.null(x$diam_corr) || all(is.na(x$diam_corr))) {
    appPvEmpty("No stems to correct.")
    return(invisible(NULL))
  }
  inc <- 100 * (x$diam_corr / x$diam - 1)
  ok <- !is.na(inc)
  op <- appPvFrame(range(x$diam[ok]), c(0, max(inc[ok], 1)), "Measured diameter (cm)",
    "Increase of the diameter (%)",
    paste0(sum(ok), " stems measured above 1.3 m. Darker: measured higher on the stem"))
  on.exit(par(op))
  h <- x$hom[ok]
  shade <- if (diff(range(h)) > 0) (h - min(h)) / diff(range(h)) else rep(0.5, sum(ok))
  points(x$diam[ok], inc[ok], pch = 16, cex = 0.8,
    col = grDevices::rgb(grDevices::colorRamp(c("#9ec5f0", "#0d3b73"))(shade), maxColorValue = 255))
  invisible(NULL)
}

#' Number of wood density estimates at each taxonomic level, after the wood
#' density step has run, as ../02_wd.R summarises them in its messages
#'
#' @param file path of `stem_wd.csv`, written by the step
#'
#' @return data frame with a row for each level which is used: `level`,
#'     `n_stem`, `pct_stem`, `n_taxon` and `wd_mean`, NULL if there is no file
#'
appWdLevels <- function(file) {
  if (!file.exists(file)) {
    return(NULL)
  }
  x <- utils::read.csv(file, stringsAsFactors = FALSE)
  if (nrow(x) == 0 || is.null(x$levelWD)) {
    return(NULL)
  }
  lab <- c(species = "Species", genus = "Genus", family = "Family",
    "plot mean" = "Plot mean", dataset = "Mean of the wood density table")
  level <- ifelse(x$levelWD %in% c("species", "genus", "family", "dataset"), x$levelWD, "plot mean")
  # A taxon at the level of the estimate
  taxon <- ifelse(level == "species", paste(x$genus, x$species),
    ifelse(level == "genus", x$genus, ifelse(level == "family", x$family,
      paste(x$family, x$genus, x$species))))
  use <- names(lab)[names(lab) %in% level]
  out <- do.call(rbind, lapply(use, function(i) {
    sel <- level == i
    data.frame(level = lab[[i]], n_stem = sum(sel),
      pct_stem = round(100 * sum(sel) / length(level), 1),
      n_taxon = if (i %in% c("species", "genus", "family")) length(unique(taxon[sel])) else NA,
      wd_mean = round(mean(x$meanWD[sel], na.rm = TRUE), 3), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  out
}
