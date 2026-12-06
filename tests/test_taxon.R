# Tests for names resolved in the optional taxon table, see `taxonResolve()` 
# in ./func.R and ./01_taxa.R
# Run from the repository root: testthat::test_file("./tests/test_taxon.R")

library(testthat)

# Repository root, whether run from the root or from ./tests/
root <- normalizePath(if (file.exists("func.R")) "." else "..")
old_wd <- setwd(root)
suppressPackageStartupMessages(source("./func.R"))

test_that("names resolved in the taxon table take the place of taxon_name", {
  taxon <- data.frame(
    taxon_name = c("abarema jupunba", "inga sp.1", "fam sp.", "blank", "abarema jupunba", "sp only"),
    taxon_family = c("Fabaceae", "Fabaceae", "Lauraceae", "", "Other", NA),
    taxon_genus = c("Jupunba", " Inga ", NA, "", "Other", NA),
    taxon_species = c("trapezifolia", NA, NA, "", "other", "alba"))
  x <- c("inga sp.1", "abarema jupunba", "not in table", "fam sp.", "blank", "sp only", NA)
  res <- taxonResolve(taxon, x)
  expect_equal(nrow(res), length(x))
  # Genus and species, or the genus alone. The first row of a repeated name is used
  expect_equal(res$name, c("Inga", "Jupunba trapezifolia", NA, NA, NA, NA, NA))
  expect_equal(res$genus, c("Inga", "Jupunba", NA, NA, NA, NA, NA))
  expect_equal(res$species, c(NA, "trapezifolia", NA, NA, NA, NA, NA))
  # The family is kept for names without a genus
  expect_equal(res$family, c("Fabaceae", "Fabaceae", NA, "Lauraceae", NA, NA, NA))

  # Without a taxon table, or without its columns, no name is resolved
  expect_true(all(is.na(taxonResolve(NULL, x)$name)))
  expect_true(all(is.na(taxonResolve(taxon[, "taxon_name", drop = FALSE], x)$name)))
  expect_equal(nrow(taxonResolve(taxon, character(0))), 0)
})

setwd(old_wd)
