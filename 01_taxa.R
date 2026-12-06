# Correct taxonomic names
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-10-21

# Choices made during name matching are stored in a World Flora Online (WFO)
# cache, `wfo_path`, kept with the outputs of this step, `wfo_cache.csv`, see
# `wfoCacheLoad()` in ./run.R. Nothing is written with the raw data.
#
# Ambiguous names are only offered for manual matching in interactive
# sessions. In batch runs (`options(inv.batch = TRUE)`, set by
# `runSite(batch = TRUE)` in ./run.R) they are left unmatched and are not saved to the cache, so
# they can be resolved in a later interactive run.

# Without an internet connection, `options(inv.offline = TRUE)` matches names
# from the cache only: World Flora Online is not queried, and names which are
# not in the cache are left unmatched.

# World Flora Online does not always answer. A query which fails is tried
# three times, then the step stops. With `options(inv.wfo_fail = "skip")`,
# set by the app, the step carries on instead, with a warning, as it does
# without an internet connection.

# Prompt the user only in interactive sessions
taxa_interactive <- interactive() && !isTRUE(getOption("inv.batch"))

# Combine taxa across tables
taxon_vec <- sort(unique(c(
  stem$taxon_name,
  wd$taxon_name,
  height$taxon_name)))

# Names which the user has resolved in the optional taxon table take the 
# place of `taxon_name`: where the table gives the genus of a name, its genus 
# and species are used, see `taxonResolve()` in ./func.R. `taxon_name` is not
# changed in the stem table. `taxon_method` is what is done with these names:
# "wfo" - they are matched to World Flora Online, like other names. Those
#   which are not matched are used as they are in the table
# "table" - they are used as they are in the table, and are not matched to
#   World Flora Online
# Names which the table does not resolve are matched from `taxon_name`
taxon_res <- taxonResolve(taxon, taxon_vec)
taxon_tab <- !is.na(taxon_res$name)
taxon_submit <- ifelse(taxon_tab, taxon_res$name, taxon_vec)
taxon_wfo <- !(taxon_tab & param$taxon_method == "table")
if (any(taxon_tab)) {
  message(sum(taxon_tab), " of ", length(taxon_vec), 
    " taxonomic names are resolved in the taxon table, and ",
    if (param$taxon_method == "table") "used as they are in the table" 
    else "matched to World Flora Online from the table")
}

# Match names in chunks, saving the cache after each chunk so that choices
# are kept if interactive matching is interrupted
chunk_size <- 25
taxon_match <- sort(unique(taxon_submit[taxon_wfo]))
taxon_chunks <- split(taxon_match, ceiling(seq_along(taxon_match) / chunk_size))
taxa_list <- list()
taxa_api <- !isTRUE(getOption("inv.offline"))
wfoMatch <- function(x, api) {
  correctTaxo(
    genus = x,
    species = NULL,
    interactive = taxa_interactive,
    preferAccepted = TRUE,
    preferFuzzy = FALSE,
    sub_pattern = subPattern(),
    useCache = TRUE,
    useAPI = api,
    capacity = 60,
    fill_time_s = 1,
    timeout = 60)
}
for (i in seq_along(taxon_chunks)) {
  message("Matching taxonomic names: ", i, " / ", length(taxon_chunks))
  res <- NULL
  if (taxa_api) {
    # World Flora Online does not always answer: try three times
    for (j in 1:3) {
      res <- tryCatch(wfoMatch(taxon_chunks[[i]], TRUE), error = function(e) e)
      if (!inherits(res, "error")) {
        break
      }
      message("World Flora Online did not answer (", conditionMessage(res),
        "), attempt ", j, " of 3")
      Sys.sleep(getOption("inv.wfo_wait", 5))
    }
    if (inherits(res, "error")) {
      if (!identical(getOption("inv.wfo_fail"), "skip")) {
        stop("World Flora Online could not be reached: ", conditionMessage(res),
          "\nNames which were matched so far are kept. Try again later, or set ",
          "`options(inv.offline = TRUE)` to use only names which were matched before.")
      }
      # `options(inv.wfo_fail = "skip")`, set by the app: carry on with the
      # names which were matched before, the others are left unmatched
      warning("World Flora Online could not be reached (", conditionMessage(res),
        "). Names which were not matched before are left unmatched. ",
        "Run this step again later to match them.", call. = FALSE)
      taxa_api <- FALSE
      res <- NULL
    }
  }
  if (is.null(res)) {
    res <- wfoMatch(taxon_chunks[[i]], FALSE)
  }
  taxa_list[[i]] <- res

  wfoCacheWrite(wfo_path, rm_empty = !taxa_interactive)
}
taxa_match <- bind_rows(taxa_list)

# One row per name in the data, with the match of the name which took its 
# place, if any
taxa <- data.frame(nameOriginal = taxon_vec, stringsAsFactors = FALSE)
for (i in c("nameSubmitted", "nameMatched", "nameAccepted", "familyAccepted", 
  "genusAccepted", "speciesAccepted", "authorAccepted")) {
  taxa[[i]] <- if (nrow(taxa_match) > 0) {
    as.character(taxa_match[[i]])[match(taxon_submit, taxa_match$nameOriginal)]
  } else {
    NA_character_
  }
}
taxa$nameModified <- if (nrow(taxa_match) > 0) {
  as.logical(taxa_match$nameModified)[match(taxon_submit, taxa_match$nameOriginal)]
} else {
  NA
}
taxa$nameSubmitted[!taxon_wfo] <- NA_character_

# Names of the taxon table which are not matched to World Flora Online, 
# either by choice or because no match was found, are used as they are
taxon_given <- taxon_tab & is.na(taxa$nameAccepted)
taxa$nameMatched[taxon_given] <- taxon_res$name[taxon_given]
taxa$nameAccepted[taxon_given] <- taxon_res$name[taxon_given]
taxa$familyAccepted[taxon_given] <- taxon_res$family[taxon_given]
taxa$genusAccepted[taxon_given] <- taxon_res$genus[taxon_given]
taxa$speciesAccepted[taxon_given] <- taxon_res$species[taxon_given]
taxa$nameModified[taxon_given] <- taxon_vec[taxon_given] != taxon_res$name[taxon_given]
if (any(taxon_given & taxon_wfo)) {
  message(sum(taxon_given & taxon_wfo), " names of the taxon table were not ",
    "matched to World Flora Online, and are used as they are in the table")
}

# Fill the family of names without a matched family, e.g. stems identified
# only to family, from the optional taxon table, so that wood density can be
# estimated at family level
if (!is.null(taxon)) {
  taxon_family <- trimws(taxon$taxon_family[match(taxa$nameOriginal, taxon$taxon_name)])
  family_fill <- is.na(taxa$familyAccepted) & !is.na(taxon_family) & taxon_family != ""
  taxa$familyAccepted[family_fill] <- taxon_family[family_fill]
  message("Family filled from taxon table for ", sum(family_fill), " names")
}

# Names are compared ignoring case and repeated whitespace
nameStd <- function(x) tolower(trimws(gsub("\\s+", " ", x)))

# Create table of names which were changed or not matched, for review.
# `method` is how the name was matched, "TABLE" if it is used as it is in the
# taxon table
taxa_method <- vapply(taxa$nameSubmitted, function(x) {
  m <- if (is.na(x)) NULL else BIOMASS::getWFOCache()[[x]]$method
  if (is.null(m)) NA_character_ else m
}, character(1), USE.NAMES = FALSE)
taxa_method[taxon_given] <- "TABLE"

taxa_review <- taxa %>%
  mutate(
    method = taxa_method,
    n_stem = as.vector(table(stem$taxon_name)[nameOriginal]),
    n_stem = ifelse(is.na(n_stem), 0L, n_stem)) %>%
  filter(
    !is.na(nameOriginal), nameOriginal != "",
    is.na(nameAccepted) | nameStd(nameOriginal) != nameStd(nameAccepted)) %>%
  dplyr::select(nameOriginal, nameMatched, nameAccepted, familyAccepted, method, n_stem) %>%
  arrange(is.na(nameAccepted), desc(n_stem))

message(
  "Taxonomic names: ", nrow(taxa), " total, ",
  sum(!is.na(taxa_review$nameAccepted)), " changed, ",
  sum(is.na(taxa_review$nameAccepted)), " not matched (",
  sum(taxa_review$n_stem[is.na(taxa_review$nameAccepted)]), " stems). ",
  "See ", file.path(report_dir, "taxa_review.csv"))

# Summarise matching outcomes by number of stems, to check whether unmatched
# names affect many stems
taxa_outcome <- taxa %>%
  filter(!is.na(nameOriginal), nameOriginal != "") %>%
  mutate(
    n_stem = as.vector(table(stem$taxon_name)[nameOriginal]),
    outcome = case_when(
      !is.na(nameAccepted) & nameStd(nameOriginal) == nameStd(nameAccepted) ~ "matched, unchanged",
      !is.na(nameAccepted) ~ "matched, changed",
      !is.na(familyAccepted) ~ "family only",
      TRUE ~ "not matched"),
    outcome = factor(outcome, levels = c("matched, unchanged",
      "matched, changed", "family only", "not matched"))) %>%
  group_by(outcome, .drop = FALSE) %>%
  summarise(n_name = n(), n_stem = sum(n_stem, na.rm = TRUE), .groups = "drop") %>%
  mutate(pct_stem = round(100 * n_stem / sum(n_stem), 1))
msgTable(taxa_outcome, "Taxonomic name matching:")
write.csv(taxa_outcome, file.path(outdir, "taxa_outcome.csv"), row.names = FALSE)

taxa_unmatched <- filter(taxa_review, is.na(nameAccepted))
if (nrow(taxa_unmatched) > 0) {
  msgTable(dplyr::select(taxa_unmatched, nameOriginal, familyAccepted, n_stem),
    "Names not matched, most stems first:", max_rows = 10)
}

# Write stem taxonomic information to file
write.csv(taxa, file.path(outdir, "stem_taxa.csv"), row.names = FALSE)

# Write names for review to file, to check raw data
write.csv(taxa_review, file.path(report_dir, "taxa_review.csv"), row.names = FALSE)

# The WFO cache is an output of this step. Write a copy if it was kept 
# somewhere else
wfo_out <- file.path(outdir, "wfo_cache.csv")
if (normalizePath(wfo_path, mustWork = FALSE) != normalizePath(wfo_out, mustWork = FALSE)) {
  file.copy(wfo_path, wfo_out, overwrite = TRUE)
}
