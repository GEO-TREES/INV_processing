# A stand-in for World Flora Online, to try name matching by hand in the
# Shiny app without the WFO API, see ./app/taxa.R
# Last updated: 2026-12-04

# Start the app with it, from the repository root:
#   source("./tests/wfo_mock.R"); shiny::runApp("./app")
#
# Runs of the pipeline from the app then use only names which were matched
# before, as with "Work offline", so that the real World Flora Online is
# never contacted. Every query the app sends to World Flora Online is then answered here, with
# made-up names, and the light on the Taxonomy page is green. For a name
# "aaa bbb" the candidates are:
#   Aaa bbb       accepted
#   Aaa bbbii     a synonym of Aaa bbb
#   Aaa bbba      unplaced, without an accepted name
# Names which contain "unident" or "indet" have no candidates, to try a WFO
# ID instead: any ID of the right form, e.g. wfo-0000000001, gives the name
# "Mockus exemplaris".
#
# Choices are saved in the WFO cache of the run, `01_taxa/wfo_cache.csv` in
# the output directory,
# like real ones, with the author "Mock" and the family "Mockaceae". Remove
# them with "undo" in the app, or delete their rows from the file, before
# the data are processed for real.

wfoMockName <- function(id, name, role = "accepted", acc = NULL) {
  x <- list(id = id, fullNameStringNoAuthorsPlain = name, authorsString = "Mock",
    nomenclaturalStatus = "valid", role = role, rank = "species",
    wfoPath = "Mock/path")
  if (role == "accepted") {
    x$currentPreferredUsage <- list(hasName = x[1:7])
  } else if (!is.null(acc)) {
    x$currentPreferredUsage <- list(hasName = acc[1:7])
  }
  x
}

# WFO ID made from a name, so that the same name always has the same ID
wfoMockId <- function(name, n = 0) {
  sprintf("wfo-%010d", (sum(utf8ToInt(name) * seq_along(utf8ToInt(name))) * 10 + n) %% 1e10)
}

wfoMock <- function(query, value) {
  cap <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  switch(query,
    match = {
      cand <- list()
      if (!grepl("unident|indet", value)) {
        nm <- cap(value)
        acc <- wfoMockName(wfoMockId(value), nm)
        cand <- list(
          wfoMockName(wfoMockId(value, 2), paste0(nm, "a"), "unplaced"),
          wfoMockName(wfoMockId(value, 1), paste0(nm, "ii"), "synonym", acc),
          acc)
      }
      list(taxonNameMatch = list(match = NULL, candidates = cand))
    },
    id = list(taxonNameById = wfoMockName(value, "Mockus exemplaris")),
    classification = list(classifications = list(list(id = "mock"))),
    concept = list(taxonConceptById = list(path = list(
      list(hasName = list(rank = "family", fullNameStringNoAuthorsPlain = "Mockaceae")),
      list(hasName = list(rank = "genus", fullNameStringNoAuthorsPlain = "Mockus")),
      list(hasName = list(rank = "species", fullNameStringNoAuthorsPlain = "Mockus exemplaris"))))))
}

options(inv.wfo_mock = wfoMock)
message("World Flora Online is replaced by a stand-in with made-up names, see ./tests/wfo_mock.R")
