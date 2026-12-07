# Estimate stem height
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-12-03

# Diameter at 1.3 m, corrected for taper, see `taper_method` in param.yaml
# and `taperB()` in ./func.R, or the model in `taper_custom` if it is 
# "custom". Only stems measured above 1.3 m are corrected,
# as the taper models were fitted to stems measured above buttresses. Palms
# keep the measured diameter, as they don't taper like buttressed trees.
# Stems without a POM were measured at the default POM of the plot. The
# corrected diameter is used to estimate height, and AGB in ./04_agb_stem.R
# and ./07_agb_mc.R, see `taperDiam()` in ./func.R. Diameter thresholds use
# the measured diameter
if (param$taper_method != "none") {
  hom <- coalesce(stem$pom_m,
    plot$meas_pom_default_m[match(stem$plot_id, plot$plot_id)])
  wd_i <- match(stem$record_id, stem_wd$record_id)
  palm <- stem_wd$family[wd_i] %in% "Arecaceae"
  sp_term <- unlist(param$taper_species)[
    paste(stem_wd$genus[wd_i], stem_wd$species[wd_i])]
  sp_term[is.na(sp_term)] <- 0
  b <- taperB(stem$diam_cm, hom, param$taper_method,
    wd = stem_wd$meanWD[wd_i], sp_term = sp_term, custom = taper_custom)
  taper_corr <- !palm & !is.na(stem$diam_cm) & !is.na(hom) & hom > 1.3 + 1e-6
  diam_cm_taper <- stem$diam_cm
  diam_cm_taper[taper_corr] <- stem$diam_cm[taper_corr] /
    exp(-b[taper_corr] * (hom[taper_corr] - 1.3))

  msgTable(data.frame(
    taper_method = param$taper_method,
    n_stem_corrected = sum(taper_corr),
    hom_m_median = median(hom[taper_corr]),
    diam_change_pct_median = round(100 * median(diam_cm_taper[taper_corr] /
      stem$diam_cm[taper_corr] - 1), 1),
    diam_change_pct_max = round(100 * max(diam_cm_taper[taper_corr] /
      stem$diam_cm[taper_corr] - 1), 1),
    n_b_zero = sum(b[taper_corr] == 0)),
    "Diameters measured above 1.3 m, corrected for taper:")
  stem$diam_cm <- diam_cm_taper
}

# Regional height estimation
if (param$height_method == "regional") { 

  # Extract plot centres
  plot_pt_split <- plot_pt %>% 
    filter(!is.na(rover_easting_utm_m), !is.na(rover_northing_utm_m)) %>% 
    split(., .$crs_epsg)
  p_cent <- bind_rows(lapply(plot_pt_split, function(x) { 
    st_as_sf(x, coords = c("rover_easting_utm_m", "rover_northing_utm_m"), 
      crs = unique(x$crs_epsg)) %>% 
    st_transform(., 4326) 
  })) %>% 
  group_by(site_id, plot_id) %>% 
  summarise() %>% 
  st_centroid() %>% 
  cbind(., st_coordinates(.)) %>% 
  st_drop_geometry() %>% 
  dplyr::select(plot_id, X, Y)

  # Add plot centres to stem data
  s_cent <- stem %>% 
    left_join(., p_cent, by = "plot_id")

  stopifnot(all(!is.na(s_cent$X)))
  stopifnot(all(!is.na(s_cent$Y)))

  # Retrieve stem heights using plot locations
  height_pred <- retrieveH(
    D = s_cent$diam_cm, 
    coord = s_cent[,c("X", "Y")])

  # RSE of Chave et al. (2014) Eq. 6a, on the log scale
  # NOTE: not a standard deviation in metres, do not pass to AGBmonteCarlo(errH = )
  height_pred$RSE <- rep(0.243, length(height_pred$H))

  s_cent$height_m_pred <- height_pred$H
  s_cent$height_m_pred_rse <- height_pred$RSE

  # Create output dataframe
  out <- s_cent %>%
    dplyr::select(record_id, height_m_pred, height_m_pred_rse)

  # Write plot centres to file, used for AGB estimation
  write.csv(p_cent, file.path(outdir, "plot_cent.csv"), row.names = FALSE)
} else if (param$height_method == "field") { 

  # The models need height measurements, at least 15 as for
  # `BIOMASS::modelHD()`
  n_height_ok <- if (is.null(height)) 0 else {
    sum(!is.na(height$diam_cm) & !is.na(height$height_m))
  }
  if (n_height_ok < 15) {
    stop("`height_method` is \"field\", but there are ",
      if (is.null(height)) {
        "no height measurements: ./fmt.R of the acquisition does not write height.csv"
      } else {
        paste0("only ", n_height_ok, " height measurements with a diameter, ",
          "at least 15 are needed")
      })
  }

  # Compare height diameter models
  height_mod_comp <- modelHD(
    D = height$diam_cm,
    H = height$height_m,
    bayesian = FALSE,
    useCache = FALSE,
    drawGraph = FALSE)

  # Choose height diameter model, set by `height_field`. If "best", use the
  # model with the lowest residual standard error, calculated on the
  # untransformed height scale for all models, so comparable across log and
  # non-log models
  height_mod_best <- if (param$height_field == "best") {
    height_mod_comp$method[which.min(height_mod_comp$RSE)]
  } else {
    param$height_field
  }

  msgTable(height_mod_comp, paste0("Height-diameter models, fitted by least ",
    "squares to ", nrow(height), " measurements. RSE in m. Model used: ",
    height_mod_best))

  # Fit best height diameter model, as a Bayesian model with brms, see
  # `heightBayes()` in ./func.R, so that the uncertainty in its parameters is
  # propagated to AGB in ./07_agb_mc.R, as well as its residual error. A
  # model fitted by least squares would only propagate its residual error.
  # BIOMASS::modelHD() always compares models by least squares, so the form
  # of the model is chosen from the least-squares fits above. The Bayesian
  # model needs at least as many posterior draws as there are simulations in
  # ./07_agb_mc.R.
  #
  # The parameters of some forms of model, mostly Weibull and
  # Michaelis-Menten, can be poorly identified, so that the Bayesian model
  # does not converge. If `height_field` is "best", the forms are then tried
  # in order of RSE, and the first whose Bayesian model converges is used.
  # If `height_field` names a form, processing stops if it does not converge
  height_mod_comp$bayes_rhat_max <- NA_real_
  height_mod_try <- if (param$height_field == "best") {
    height_mod_comp$method[order(height_mod_comp$RSE)]
  } else {
    height_mod_best
  }
  for (i in height_mod_try) {
    height_mod <- heightBayes(
      D = height$diam_cm,
      H = height$height_m,
      method = i,
      n_sim = 1000,
      seed = 42,
      must_converge = FALSE)
    height_mod_comp$bayes_rhat_max[height_mod_comp$method == i] <- height_mod$rhat_max
    if (height_mod$converged) {
      break
    }
    warning("Bayesian height-diameter model (", i, ") did not converge, ",
      "maximum Rhat ", round(height_mod$rhat_max, 3), call. = FALSE)
  }
  if (!height_mod$converged) {
    stop("No Bayesian height-diameter model converged, of: ",
      paste(height_mod_try, collapse = ", "),
      if (param$height_field != "best") ". Set `height_field` to another form of model")
  }
  height_mod_best <- i
  msgTable(data.frame(
    method = height_mod_best,
    RSE = height_mod$RSE,
    rhat_max = height_mod$rhat_max,
    n_draw = height_mod$n_draw,
    n_divergent = height_mod$n_divergent),
    "Bayesian height-diameter model used. RSE in m:")

  # Write model comparison to file, with the model used. `RSE` is from the
  # least-squares fits. `RSE_used` is the RSE of the Bayesian model used.
  # `bayes_rhat_max` is the maximum Rhat of each Bayesian model fitted, above
  # 1.05 if it did not converge
  write.csv(
    mutate(height_mod_comp,
      used = method == height_mod_best,
      n_height = nrow(height),
      RSE_used = ifelse(used, height_mod$RSE, NA_real_),
      n_draw = ifelse(used, height_mod$n_draw, NA_integer_)),
    file.path(outdir, "height_mod_comp.csv"), row.names = FALSE)

  # Predict with best height diameter model, see `heightPredict()` in
  # ./func.R: the median prediction of the posterior draws
  out <- stem %>% 
    mutate(
      height_m_pred = heightPredict(diam_cm, height_mod),
      height_m_pred_rse = height_mod$RSE) %>%
    dplyr::select(record_id, height_m_pred, height_m_pred_rse)
} else if (param$height_method == "custom") {

  # Published height-diameter model, see `height_custom` in param.yaml
  height_mod <- heightCustom(param$height_custom)
  print(height_mod)

  # Predict mean height. For a model with log-normal error, the RSE is on
  # the log scale
  out <- stem %>%
    mutate(
      height_m_pred = heightPredict(diam_cm, height_mod),
      height_m_pred_rse = height_mod$RSE) %>%
    dplyr::select(record_id, height_m_pred, height_m_pred_rse)
}

# Diameter at 1.3 m corrected for taper, used to estimate AGB
if (param$taper_method != "none") {
  out$diam_cm_taper <- stem$diam_cm[match(out$record_id, stem$record_id)]
}

# Write height estimates to file
write.csv(out, file.path(outdir, "stem_height.csv"), row.names = FALSE)

# Write height-diameter model to file
if (param$height_method %in% c("field", "custom") && exists("height_mod")) {
  saveRDS(height_mod, file.path(outdir, "height_mod.rds"))
}

# Summarise predicted heights
height_check <- stem %>%
  dplyr::select(record_id, plot_id, diam_cm) %>%
  inner_join(., out, by = "record_id") %>%
  filter(!is.na(diam_cm), !is.na(height_m_pred))

height_summ <- height_check %>%
  summarise(
    n_stem = n(),
    height_m_min = min(height_m_pred),
    height_m_median = median(height_m_pred),
    height_m_max = max(height_m_pred),
    n_over_60m = sum(height_m_pred > 60))
msgTable(height_summ, paste0("Predicted stem height (", param$height_method, 
  " height-diameter model):"))

# Figure of stem height against diameter, for stems used to estimate AGB
# density, `record_agbd`, see ./05_record_fil.R. Measured heights are from the
# height table, or from the stem table if there is no height table. 
# Predicted heights are drawn on top of measured heights
height_pred_fig <- filter(height_check, as.character(record_id) %in% record_agbd)
height_obs <- if (!is.null(height)) {
  filter(height, !is.na(diam_cm), !is.na(height_m))
} else {
  filter(stem, !is.na(diam_cm), !is.na(height_m))
}
p_height <- ggplot()
if (nrow(height_obs) > 0) {
  p_height <- p_height +
    geom_point(data = height_obs, aes(x = diam_cm, y = height_m, colour = "Measured"),
      size = 0.8, alpha = 0.5, shape = 16)
}
p_height <- p_height +
  geom_point(data = height_pred_fig, aes(x = diam_cm, y = height_m_pred, 
    colour = "Predicted"), size = 0.6, alpha = 0.3, shape = 16)
# The fitted model is drawn over the diameters of all stems in the figure: a
# solid line within the diameters of the height measurements, dashed where
# heights are extrapolated to smaller or larger stems
if (param$height_method == "field") {
  d_meas <- range(height_obs$diam_cm)
  d_all <- range(c(height_obs$diam_cm, height_pred_fig$diam_cm))
  height_curve <- data.frame(diam_cm = sort(unique(c(d_meas,
    seq(d_all[1], d_all[2], length.out = 400)))))
  height_curve$height_m <- heightPredict(height_curve$diam_cm, height_mod)
  # The ends of the measured range are in both parts they join, so that the
  # line is continuous. A part of a single point is not drawn
  height_curve <- bind_rows(
    mutate(filter(height_curve, diam_cm <= d_meas[1]), part = "below"),
    mutate(filter(height_curve, diam_cm >= d_meas[1], diam_cm <= d_meas[2]), part = "within"),
    mutate(filter(height_curve, diam_cm >= d_meas[2]), part = "above")) %>%
    group_by(part) %>%
    filter(n() > 1) %>%
    ungroup() %>%
    mutate(fit = ifelse(part == "within", "Within measured diameters", "Extrapolated"))
  p_height <- p_height +
    geom_line(data = height_curve, aes(x = diam_cm, y = height_m, 
      colour = "Fitted model", group = part, linetype = fit), linewidth = 0.7) +
    scale_linetype_manual(NULL, 
      values = c("Within measured diameters" = "solid", "Extrapolated" = "dashed")) +
    labs(subtitle = paste("Fitted model dashed where heights are extrapolated beyond",
      "the diameters of the height measurements"))
}
p_height <- p_height +
  scale_colour_manual(NULL, 
    values = c("Measured" = fig_pal$series[2], "Predicted" = fig_pal$series[1], 
      "Fitted model" = fig_pal$ink),
    breaks = c("Measured", "Predicted", "Fitted model")) +
  guides(colour = guide_legend(override.aes = list(alpha = 1, size = 2))) +
  labs(
    title = "Stem height against diameter",
    x = "Diameter (cm)", 
    y = "Height (m)") +
  themeFig()
saveFig(p_height, file.path(report_dir, "03_height_diam.png"), width = 8, height = 6)
