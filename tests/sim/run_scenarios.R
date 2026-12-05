# Run the pipeline on simulated scenarios, or on a real site with different
# options, and keep the outputs to inspect
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-12-03

# Simulated scenarios: runs the scenarios in ./tests/sim/scenarios.R, checks
# each run as in ./tests/test_scenarios.R, and keeps the simulated raw data
# and all outputs in `--out`, by default ./dat/sim/<SCENARIO>/, e.g. to look
# at the figures in ./dat/sim/<SCENARIO>/out/<VERSION>/report/.
#
# Real sites: with `--site=<param.yaml>`, runs a real site with each variant
# of its parameters in `site_variants` in ./tests/sim/scenarios.R, e.g. each
# `polygon_method`, and checks each run with `checkRun()`. Warnings are
# listed, but don't fail a variant. Outputs are in `--out`, by default
# ./dat/sim/site_<SITE>_<ACQUISITION>/<VARIANT>/. The raw data of the site
# are not changed.
#
# Writes a table of results to `--out`/scenario_results.csv. From the
# repository root:
#   Rscript tests/sim/run_scenarios.R --list
#   Rscript tests/sim/run_scenarios.R baseline messy_stems
#   Rscript tests/sim/run_scenarios.R --all --nsim=200
#   Rscript tests/sim/run_scenarios.R --site=./site_config/Bicuar/2024/v1/param.yaml --all
#   Rscript tests/sim/run_scenarios.R --site=./site_config/Bicuar/2024/v1/param.yaml as_is crown
#
# Scenarios and variants which need brms, e.g. height_field, are only run if
# named, or with --all if the environment variable INV_TEST_BRMS is set. The
# exit status is 1 if any run fails its checks.

suppressPackageStartupMessages(source("./run.R"))
source("./tests/sim/simSite.R")
source("./tests/sim/scenarios.R")

args <- commandArgs(trailingOnly = TRUE)
opt <- args[startsWith(args, "--")]
sc_names <- args[!startsWith(args, "--")]
optVal <- function(name, default) {
  x <- sub(paste0("^--", name, "="), "", opt[startsWith(opt, paste0("--", name, "="))])
  if (length(x) == 0) default else x
}
nsim <- as.integer(optVal("nsim", 50))
verbose <- "--verbose" %in% opt
site <- optVal("site", NULL)

# Simulated scenarios, or variants of the parameters of a real site
if (is.null(site)) {
  runs <- scenarios
  out <- optVal("out", "./dat/sim")
} else {
  if (!file.exists(site)) {
    stop("Parameters file not found: ", site)
  }
  p <- yaml::read_yaml(site)
  runs <- lapply(names(site_variants), function(i) c(site_variants[[i]], list(name = i)))
  names(runs) <- names(site_variants)
  out <- optVal("out", file.path("./dat/sim",
    paste("site", p$site_id, p$acquisition_id, basename(dirname(site)), sep = "_")))
}

if ("--list" %in% opt || (length(sc_names) == 0 && !"--all" %in% opt)) {
  message(if (is.null(site)) "Scenarios:" else "Variants of the parameters of a real site:")
  for (sc in runs) {
    message(sprintf("  %-28s %s%s", sc$name, sc$description,
      if (identical(sc$needs, "brms")) " [brms]" else ""))
  }
  message("\nUsage: Rscript tests/sim/run_scenarios.R [--site=<param.yaml>] ",
    "<NAME> [...] | --all [--nsim=50] [--out=<DIR>] [--verbose]")
  quit(status = 0)
}

if ("--all" %in% opt) {
  sc_names <- names(runs)[vapply(runs, function(sc) {
    !identical(sc$needs, "brms") || nzchar(Sys.getenv("INV_TEST_BRMS"))
  }, logical(1))]
}
bad <- setdiff(sc_names, names(runs))
if (length(bad) > 0) {
  stop("Unknown scenarios: ", paste(bad, collapse = ", "),
    ". See Rscript tests/sim/run_scenarios.R --list")
}
dir.create(out, recursive = TRUE, showWarnings = FALSE)

results <- lapply(sc_names, function(i) {
  sc <- runs[[i]]
  message("== ", i, ": ", sc$description)
  res <- if (is.null(site)) {
    runScenario(sc, file.path(out, i), nsim = nsim, quiet = !verbose)
  } else {
    runSiteVariant(site, sc, file.path(out, i), nsim = nsim, quiet = !verbose)
  }

  # Run the checks, collecting all failures. On a real site, the properties
  # every run must have, without checking warnings
  exp <- collectExpectations(if (is.null(site)) {
    checkScenario(res)
  } else {
    expect(is.na(res$error), paste0("The run failed: ", res$error))
    if (is.na(res$error)) checkRun(res)
  })
  fail <- vapply(exp, function(e) {
    inherits(e, c("expectation_failure", "expectation_error")) ||
      (inherits(e, "error") && !inherits(e, "expectation"))
  }, logical(1))
  fail_msg <- vapply(exp[fail], function(e) {
    gsub("\\s+", " ", conditionMessage(e))
  }, character(1))
  for (m in fail_msg) message("  FAIL: ", m)
  w <- checkWarnings(res)
  if (!is.null(site)) {
    for (m in w$unexpected) message("  warning: ", m)
  }
  message("  ", if (any(fail)) "FAILED" else "ok", " in ", round(res$secs), " s",
    if (length(res$warnings) > 0) paste0(", ", length(res$warnings), " warning(s)") else "")

  data.frame(
    scenario = i,
    status = if (any(fail)) "failed" else "ok",
    n_check = length(exp),
    n_fail = sum(fail),
    secs = round(res$secs),
    error = res$error,
    warnings = paste(res$warnings, collapse = " | "),
    unexpected_warnings = paste(w$unexpected, collapse = " | "),
    failures = paste(fail_msg, collapse = " | "),
    outputs = if (is.null(res$ver_dir)) NA_character_ else res$ver_dir)
})
results <- do.call(rbind, results)
write.csv(results, file.path(out, "scenario_results.csv"), row.names = FALSE)

message("\n", sum(results$status == "ok"), " of ", nrow(results),
  " runs ok. Results: ", file.path(out, "scenario_results.csv"))
print(results[, c("scenario", "status", "n_fail", "secs")], row.names = FALSE)
if (any(results$status != "ok")) {
  quit(status = 1)
}
