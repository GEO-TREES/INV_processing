# Help text of the inputs of the GEO-TREES Shiny app, shown as tooltips
# Used by ./app/app.R. Each item is named after the input it describes, 
# which for most inputs is the parameter it sets in param.yaml

app_help <- list(
  # Site
  site_id = "The name of the GEO-TREES site, as used in the site_id column of the tables. Used in the names of directories and output files, so letters, numbers and hyphens only.",
  product_version = "A name for this version of the outputs. Used in the names of output files, the default output directory and the directory of the parameters file. Only letters, numbers, hyphens and underscores are allowed. In the names of output files, underscores are written as hyphens.",
  acquisition_id = "One bundle of tree inventory data matched to an airborne LiDAR acquisition. Normally the year of the census.",
  raw_dir = "The folder of the raw data tables, e.g. ./dat/sites/<SITE>/INV/<ACQUISITION>/L0/v1. The app saves the uploaded tables here, so that the run can be repeated from the parameters file alone, without the app. When the raw data are corrected, use a new folder, e.g. L0/v2, so that earlier outputs can still be reproduced. Relative to the workspace, or an absolute path.",
  out_dir = "Where outputs are written, e.g. ./dat/sites/<SITE>/INV/<ACQUISITION>/v1. By default it is named as the output version. To process the same data with other choices, give a new output version, e.g. v2, so that the earlier outputs are kept. It holds the outputs of every step, the report, and the L1, L2 and L3 datasets.",
  author_name = "The person who processed the data. Written to the RO-Crate meta-data file which accompanies each output.",

  # Stem selection
  agbd_diam_min_cm = "Stems smaller than this are not included in AGB density. If a plot was only measured above a larger diameter, the larger threshold is applied. 10 cm is the GEO-TREES standard.",
  include_broken = "Stems coded B, broken above the point of measurement are included by default, though AGB estimates do not account for the broken portion, and will therefore be an over-estimate.",
  growth_form_exclude = "Stems with these values in the growth_form column of the stem table are not included in AGB density estimates, because the tree allometry does not suit them.",
  missing_diam_method = "Living stems recorded without a diameter. Imputation gives each a diameter drawn at random from other trees of its plot in every simulation, and so adds to AGB density uncertainty. Excluding them assumes they have no AGB.",

  # Wood density
  taxon_method = "A taxonomy table provides the family, genus and species of names in the other tables. Matched to World Flora Online, these names are checked and synonyms are replaced with accepted names; a name which is not found is used as it is in the table.",
  taxa_manual = "After the step has run, names without a match are listed at the foot of this page with the candidates from World Flora Online, to choose among. Choices are saved with the raw data and reused by later runs. Unticked, these names stay unmatched. Not a parameter.",
  taper_species = "Terms added to the taper parameter of a species, one per line as taxon name = value. They are used by Cushman et al. (2014), and by another taper model whose formula uses SP. Species which are not listed have a term of 0.",
  vcov = "The covariance matrix of the estimates of the parameters, to propagate their uncertainty: sets of parameter values are drawn from it. One row per parameter, in the order of Parameters, values separated by commas. Without it only the residual error is propagated.",
  draws = "A .csv file with one column per parameter of the formula and one row per set of values, e.g. posterior draws, optionally with a sigma column. It takes the place of Parameters, and propagates the uncertainty of the parameters. It is saved with the tables.",
  how = "A formula with its parameters, typed here, as in a published model. Or a model fitted with brms, uploaded as a file: its posterior draws propagate the uncertainty of the parameters.",
  model = "A model fitted with brms and saved with saveRDS(). It takes the place of the formula and its parameters, and its posterior draws propagate the uncertainty of the parameters.",
  variables = "What each variable of the fitted model is, as name in the model = variable, separated by semicolons, e.g. agb_kg = AGB; dbh_cm = D. The variables are AGB, H (height, m), D (diameter, cm), WD (wood density, g cm-3) and CA (crown area, m2). A variable can be an expression, e.g. log_d = log(D).",
  wfo_mode = "Matches from earlier runs and matches chosen by hand are saved with the outputs, in 01_taxa/wfo_cache.csv. Reuse and look up: only names not in the file are sent to World Flora Online. Reuse only: World Flora Online is not contacted and new names are left unmatched, for use without an internet connection or with a slow one. Match again: the next run sends every name to World Flora Online and replaces the file.",
  wd_method = "Where wood density values are sourced. The global database gives a value for the species if it has one, otherwise the genus, the family, then the plot mean. Local measurements need the wood density table.",

  # Height
  height_method = "Without a height model, height is indirectly estimated from the climate of the site. With a height model, height is predicted from diameter.",
  height_field = "The shape of the curve fitted to the heights and diameters. Best fit compares all four and keeps the one with the lowest residual error. Choose one yourself if the best fit does not converge, or behaves badly for the largest trees.",
  taper_method = "Trunks narrow with height, so a diameter measured above 1.3 m, e.g. above buttresses, is smaller than the diameter at 1.3 m that allometries expect. A taper model converts it back. Palms are not corrected.",
  formula = "The right-hand side of the equation, written as in R: * to multiply, ^ for powers, log() for the natural log. Use the variables listed below the box, and a name for each coefficient, with its value in the Parameters box.",
  parameters = "The value of each coefficient named in the formula, as name = value, separated by commas. Every name in the formula which is not a variable needs a value here.",
  sigma = "The residual standard deviation of the model: how far real trees scatter around the fitted curve. Papers call it RSE, RSD or sigma. For a log-normal error it is on the log scale. In every simulation each tree gets a random error of this size, so it sets how much uncertainty the model adds. A value of 0 treats the model as exact.",
  link = "How the scatter around the curve behaves. Log-normal: the model was fitted to logged values, e.g. log(H) against log(D), so the error grows with tree size, and the formula gives the median. Normal: the model was fitted to unlogged values, and the error is the same size for all trees.",
  units = "The units of the biomass the formula gives. Outputs are always in Mg.",
  reference = "Where the model comes from, e.g. a citation. Written to the report of processing choices.",

  # Allometry
  agb_method = "The equation which turns diameter, wood density and height into biomass, for every tree which does not have its own. Chave et al. (2014) is the pantropical standard.",
  stem_allometry = "Some stems need their own equation, e.g. palms. If ticked, a stem with a name in the agb_allometry column of the stem table uses the allometry of that name instead of the allometry of the site. Every name in the column must be an allometry: one which is built in, e.g. goodman2013 for palms, or one you define here.",
  multi_stem_method = "The allometry describes whole trees. Per tree: the stems of a tree are combined into one equivalent diameter, sqrt(sum(D^2)), and its biomass is shared among the stems. Per stem: each stem is treated as a separate tree.",

  # Plots and quadrats
  quad_dim = "Each plot is cut into quadrats of this size, and AGB density is estimated for each one.",
  quad_grid_tol = "Where a plot is not a whole number of quadrats long or wide, strips along its edges are left outside the quadrat grid, e.g. 36% of a 250 x 250 m plot with 100 x 100 m quadrats. Stems in these strips are not included in AGB density estimates, unless they are within the distance set below of a quadrat. If the strips of any plot are a larger share of its area than this percentage, processing stops with an error, so that quadrats which do not suit the plots are noticed. It is written to the parameters file as a proportion, e.g. 0.1 for 10%.",
  quad_origin = "Where the quadrat grid sits if the plot is not a whole number of quadrats. Centred leaves equal strips on opposite edges. From the origin corner starts the grid at coordinates 0, 0.",
  outside_max_dist_m = "Stems mapped just outside the quadrat grid are often mapping errors. Those within this distance are moved to the nearest quadrat, and the rest are discarded of AGB density. 0 leaves all of them out.",
  polygon_method = "How the surveyed plot is placed on the ground from its GNSS points, which can be at the corners and at points between them. Procrustes trusts the plot dimensions and only shifts and rotates it. Affine also lets it stretch. Exact uses the GNSS coordinates of the corner points as measured.",
  corner_outlier_dist_m = "A GNSS point further than this from where the fitted plot puts it is treated as a bad fix and dropped from the fit.",
  corner_error = "GNSS positions are uncertain, so the corners of the fitted plot and the quadrat areas are too. If set, every simulation shifts each corner of the plot by a random error and recalculates quadrat area, which widens the uncertainty of AGB density.",

  # Uncertainty
  diam_error = "The error of diameter measurements, added at random to every stem in each simulation. Chave et al. (2004) is a standard error model: mostly small errors which grow with diameter, with occasional large ones.",
  unmapped_method = "Trees with no coordinates can't be assigned to a quadrat. At random: each simulation places them somewhere in their field subplot, or the plot, so their unknown position adds to the uncertainty.",
  crown_method = "A large tree near a quadrat edge has part of its crown, and biomass, over the neighbouring quadrat. This option also reports AGB density with each tree's biomass spread over a circular crown, which compares better with lidar.",
  preview_nsim = "The number of Monte Carlo simulations. 50 is enough to see whether results look right. The full run on the last page ignores this, and always uses the full number.")
