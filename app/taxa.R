# Matching of taxonomic names by hand in the Shiny app
# The functions don't need shiny, so that they can be tested, see ../tests/test_app.R

# ../01_taxa.R matches names to World Flora Online (WFO) with
# BIOMASS::correctTaxo(). Run from the app, names with several possible
# matches are left unmatched. These functions find the candidates of such a
# name, and save the choice of the user in the WFO cache of the acquisition,
# `wfo_cache.csv`, as BIOMASS::correctTaxo() does in an interactive session
# (method "MANUAL"), so that the next run of ../01_taxa.R uses it.
#
# Queries to WFO use the same calls as BIOMASS::correctTaxo(). For tests, and
# to try the app without an internet connection, `options(inv.wfo_mock = )`
# can be a function(query, value) which returns the response of the query,
# where `query` is "match", "id", "classification" or "concept".

#' Name as it is submitted to World Flora Online
#'
#' The name in lower case, without the substrings of BIOMASS::subPattern(),
#' e.g. "sp.", "cf.", as in BIOMASS::correctTaxo(). It is the name of the
#' entry of the name in the WFO cache.
#'
#' @param x character vector of taxonomic names
#'
#' @return character vector, NA where nothing is left to match
#'
appTaxaKey <- function(x) {
  x <- tolower(as.character(x))
  for (i in BIOMASS::subPattern()) {
    x <- gsub(i, "", x)
  }
  x <- trimws(gsub("\\s+", " ", x))
  x[!grepl("[a-z]", x)] <- NA_character_
  x
}

#' Names which were not matched in a run of ../01_taxa.R
#'
#' @param ver_dir directory of the outputs of the run
#'
#' @return data frame with `name`, the name in the data, `key`, see
#'     `appTaxaKey()`, `family`, the family if it is known, and `n_stem`,
#'     most stems first, or NULL if the step has not been run. Names which
#'     differ only in what `appTaxaKey()` removes are separate rows with the
#'     same `key`
#'
appTaxaUnmatched <- function(ver_dir) {
  f <- file.path(ver_dir, "report", "taxa_review.csv")
  if (!file.exists(f)) {
    return(NULL)
  }
  x <- utils::read.csv(f, colClasses = "character", na.strings = c("", "NA"))
  x <- x[is.na(x$nameAccepted) & !is.na(x$nameOriginal), , drop = FALSE]
  out <- data.frame(name = x$nameOriginal, key = appTaxaKey(x$nameOriginal),
    family = x$familyAccepted, n_stem = suppressWarnings(as.integer(x$n_stem)),
    stringsAsFactors = FALSE)
  out <- out[!is.na(out$key), , drop = FALSE]
  out <- out[order(-out$n_stem, out$name), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Send a query to World Flora Online
#'
#' @param query "match", candidates of a name, "id", the name of a WFO ID,
#'     "classification", the current version of the WFO backbone, or
#'     "concept", the higher taxa of an accepted name
#' @param value the name, WFO ID, or WFO ID with the backbone version
#' @param timeout seconds to wait for an answer
#'
#' @return the `data` of the response, a list
#'
appWfoQuery <- function(query, value = NULL, timeout = 30) {
  mock <- getOption("inv.wfo_mock")
  if (is.function(mock)) {
    return(mock(query, value))
  }
  ns <- asNamespace("BIOMASS")
  q <- switch(query,
    match = ns$query_taxonNameMatch(),
    id = ns$query_taxonNameById(),
    classification = ns$query_classifications(),
    concept = ns$query_taxonConceptById(),
    stop("Unknown query: ", query))
  vars <- switch(query,
    match = list(searchString = value, fallbackToGenus = FALSE, checkRank = FALSE,
      checkHomonyms = FALSE, fuzzyNameParts = 3),
    classification = NULL,
    list(searchString = value))
  req <- httr2::request(getOption("wfo.api_uri", "https://list.worldfloraonline.org/gql.php"))
  req <- httr2::req_body_json(req, c(list(query = q), if (!is.null(vars)) list(variables = vars)),
    auto_unbox = TRUE)
  req <- httr2::req_options(req, timeout = timeout)
  httr2::resp_body_json(httr2::req_perform(req))$data
}

#' Candidates of a taxonomic name in World Flora Online
#'
#' @param key name to match, see `appTaxaKey()`
#' @param timeout seconds to wait for an answer
#'
#' @return a list with `candidates`, a list of WFO names, the closest first,
#'     as BIOMASS::correctTaxo() orders them, and `error`, a message if WFO
#'     could not be reached, or NULL. A single unambiguous match is the only
#'     candidate
#'
appWfoCandidates <- function(key, timeout = 30) {
  res <- tryCatch(appWfoQuery("match", key, timeout)$taxonNameMatch,
    error = function(e) structure(conditionMessage(e), class = "wfo_error"))
  if (inherits(res, "wfo_error")) {
    return(list(candidates = list(), error = paste0(
      "World Flora Online could not be reached: ", unclass(res))))
  }
  cand <- if (!is.null(res$match)) list(res$match) else res$candidates
  if (length(cand) > 1) {
    nm <- vapply(cand, function(i) i$fullNameStringNoAuthorsPlain %||% "", character(1))
    role <- factor(vapply(cand, function(i) i$role %||% NA_character_, character(1)),
      levels = c("accepted", "synonym", "unplaced", "deprecated"))
    cand <- cand[order(1 - stringdist::stringsim(key, nm), role, nm)]
  }
  list(candidates = cand, error = NULL)
}

#' A name of World Flora Online, from its WFO ID
#'
#' @param id WFO ID, e.g. "wfo-0000214110"
#'
#' @return the WFO name, a list, or NULL if there is no such ID
#'
appWfoById <- function(id, timeout = 30) {
  id <- tolower(trimws(id))
  if (!grepl("^wfo-[0-9]{10}$", id)) {
    stop("A WFO ID is \"wfo-\" and ten digits, e.g. wfo-0000214110")
  }
  res <- appWfoQuery("id", id, timeout)$taxonNameById
  if (is.null(res) || is.null(res$id)) NULL else res
}

#' One line which describes a WFO name, to choose among candidates
#'
#' @param x a WFO name, a list
#'
appWfoLabel <- function(x) {
  acc <- x$currentPreferredUsage$hasName
  paste0(x$fullNameStringNoAuthorsPlain %||% "?",
    if (!is.null(x$authorsString) && nzchar(x$authorsString)) paste0(" ", x$authorsString),
    " (", x$role %||% "role unknown", if (!is.null(x$rank)) paste0(", ", x$rank), ", ",
    x$id %||% "", ")",
    if (!is.null(acc$fullNameStringNoAuthorsPlain) &&
      !identical(acc$fullNameStringNoAuthorsPlain, x$fullNameStringNoAuthorsPlain)) {
      paste0(". Accepted name: ", acc$fullNameStringNoAuthorsPlain)
    } else if (is.null(acc)) ". No accepted name")
}

#' Entry of the WFO cache for a name chosen by the user
#'
#' Adds the family, genus and species of the accepted name, from the current
#' WFO backbone, as BIOMASS::correctTaxo().
#'
#' @param key name which was submitted, see `appTaxaKey()`
#' @param match the WFO name which was chosen, a list
#'
#' @return list, an entry of the cache of BIOMASS::correctTaxo(), with method
#'     "MANUAL"
#'
appWfoEntry <- function(key, match, timeout = 30) {
  keep <- c("id", "fullNameStringNoAuthorsPlain", "authorsString", "nomenclaturalStatus",
    "role", "rank", "wfoPath")
  out <- match[intersect(keep, names(match))]
  acc <- match$currentPreferredUsage$hasName
  if (!is.null(acc)) {
    out$currentPreferredUsage <- list(hasName = acc[intersect(keep, names(acc))])
  }
  out$method <- "MANUAL"
  out$submitted_name <- key
  rank <- c(familyAcc = "family", genusAcc = "genus", speciesAcc = "species")
  out[names(rank)] <- NA_character_
  if (!is.null(acc$id)) {
    bb <- unlist(appWfoQuery("classification", NULL, timeout))
    path <- appWfoQuery("concept", paste0(acc$id, "-", bb), timeout)$taxonConceptById$path
    ranks <- vapply(path, function(j) j$hasName$rank %||% NA_character_, character(1))
    for (i in names(rank)) {
      k <- match(rank[[i]], ranks)
      if (!is.na(k)) out[[i]] <- path[[k]]$hasName$fullNameStringNoAuthorsPlain
    }
    out$speciesAcc <- gsub(".*\\s", "", trimws(out$speciesAcc))
  }
  # Missing values are not kept in the cache
  out[!vapply(out, function(i) length(i) == 1 && is.na(i), logical(1))]
}

#' Save the choice of a name in the WFO cache file of the acquisition
#'
#' @param wfo_path path of `wfo_cache.csv`
#' @param entry value of `appWfoEntry()`
#' @param read,write `wfoCacheRead()` and `wfoCacheWrite()` of ../func.R
#'
#' @return the cache, invisibly
#'
appWfoCacheAdd <- function(wfo_path, entry, read, write) {
  cache <- read(wfo_path, set = FALSE)
  cache[[entry$submitted_name]] <- entry
  dir.create(dirname(wfo_path), recursive = TRUE, showWarnings = FALSE)
  write(wfo_path, cache = cache)
  invisible(cache)
}

#' Remove the choice of a name from the WFO cache file of the acquisition
#'
#' @param key name which was submitted, see `appTaxaKey()`
#'
appWfoCacheDrop <- function(wfo_path, key, read, write) {
  cache <- read(wfo_path, set = FALSE)
  cache[[key]] <- NULL
  write(wfo_path, cache = cache)
  invisible(cache)
}

#' Can World Flora Online be reached, and how fast does it answer?
#'
#' Asks for the version of the WFO backbone, the smallest query of
#' BIOMASS::correctTaxo().
#'
#' @param timeout seconds to wait for an answer
#' @param slow seconds above which the answer is slow
#'
#' @return a list with `state`, "ok", "slow" or "down", `secs`, the time the
#'     answer took, and `error`, the message if there was no answer
#'
appWfoStatus <- function(timeout = 10, slow = 3) {
  t0 <- Sys.time()
  res <- tryCatch({
    x <- unlist(appWfoQuery("classification", NULL, timeout))
    if (length(x) == 0) stop("the answer was empty")
    NULL
  }, error = function(e) conditionMessage(e))
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  list(state = if (!is.null(res)) "down" else if (secs > slow) "slow" else "ok",
    secs = secs, error = res)
}
