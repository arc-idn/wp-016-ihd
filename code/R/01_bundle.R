# NCD-E-05: load the frozen aggregate bundle written by R/engine_ihd.R (PostgreSQL, run on the R host).
# The bundle stays at the analysis root because paper-build/paper_common.R reads it by that path (../analysis/ihd_jkn_aggregates.rds).
# Result: A = list of JKN tables (88 objects), pt = the patient-level table (41,959 patients, one row per patient served).
bundle <- "ihd_jkn_aggregates.rds"
if (!file.exists(bundle)) stop("Missing ", bundle, " next to the report (rebuild it with R/engine_ihd.R).")
fix64 <- function(x) {
  # integer64 counts read as ~1e-319 garbage unless converted; convert every integer64 column
  if (is.data.frame(x)) {
    x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
    x
  } else if (is.list(x)) {
    lapply(x, fix64)
  } else if (inherits(x, "integer64")) {
    as.numeric(x)
  } else {
    x
  }
}
A <- fix64(readRDS(bundle))
pt <- A$pt
