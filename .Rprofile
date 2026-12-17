# Activate renv, which loads the package versions recorded in renv.lock from
# the library of the project, ./renv/library/. To use the packages of the
# user's own library instead, set INV_RENV=FALSE in ~/.Renviron and restart R.
if (tolower(Sys.getenv("INV_RENV", "TRUE")) %in% c("false", "f", "0")) {
  # R does not read ~/.Rprofile if the project has its own, so run it here. Each
  # expression is run as a promise, not with source(), because
  # utils::assignInNamespace() can't change base functions, e.g. q(), if it is
  # called from within another function.
  if (file.exists("~/.Rprofile")) {
    for (.inv_expr in as.list(parse("~/.Rprofile", keep.source = FALSE))) {
      do.call(delayedAssign, 
        list(".inv_value", .inv_expr, globalenv(), globalenv()))
      .inv_value
    }
    rm(.inv_expr, .inv_value)
  }
} else {
  source("renv/activate.R")
}
