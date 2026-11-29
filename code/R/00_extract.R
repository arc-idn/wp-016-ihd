# NCD-E-05 STEP 0: copy the raw hospital (FKRTL) claim rows of the chronic-IHD cohort into data/hospital_claims.rds.
# Run only to create or refresh that file. SELECT only, one read-only snapshot. No cleaning, flags, counts or aggregation
# in SQL: the comorbidity rule (conditions per patient, Table G.1 and G.2) is in R/02_corrections.R, which runs from the file.
#
# Who: the 41,959 patients of the frozen bundle (pt$pid), all of whom have at least one FKRTL claim by construction (the cohort
# is built from FKRTL claims). What: EVERY FKRTL claim 2015-2024 of those patients, whatever its diagnosis, exactly as the
# engine's comorbidity scan read them (R/engine_ihd.R "A$comorbid" and "A$comorbid_count": reguler.fkrtl joined to the cohort
# patients, years 2015-2024), with the raw columns the comorbidity rule needs and their BPJS names:
#   PSTV01 patient, year, FKL15A admission (principal) diagnosis, SDX secondary diagnoses.
# Cost is not extracted: the engine already summed the verified amount FKL48 (tables A$cost_*), so nothing about cost changes.
#
# Credentials: libpq reads PGPASSWORD or ~/.pgpass; nothing is stored here. Optional: BPJS_DB_HOST, BPJS_DB_PORT,
# BPJS_DB_NAME, BPJS_DB_USER. Run from the project folder: Rscript analysis/R/00_extract.R
# Expected: 41,959 patients, every one with >= 1 claim row; the claim rows that pass the engine's case rule (I20/I24/I25 in
# FKL15A or SDX, FKL15A present, not an administrative Z09 row) number exactly 335,698 (the engine's "dv" rows,
# A$cohort$rows); the total number of rows is larger (all other diagnoses of the same patients).
required <- c("DBI", "RPostgres", "bit64")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing, FALSE), collapse = ", "), "))")
suppressPackageStartupMessages(library(bit64))
ROOT <- if (dir.exists("analysis")) "analysis" else "."
DATA <- file.path(ROOT, "data")
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
B <- readRDS(file.path(ROOT, "ihd_jkn_aggregates.rds"))
pids <- unique(as.character(B$pt$pid))
n_expected <- as.numeric(B$cohort$pts)         # 41,959 patients
n_case_rows <- as.numeric(B$cohort$rows)       # 335,698 claim rows that pass the case rule
if (length(pids) != n_expected) stop("Patients in the bundle: ", length(pids), ", expected ", n_expected)
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST", Sys.getenv("BPJS_DB_HOST")),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER", Sys.getenv("BPJS_DB_USER"))
)
DBI::dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
q <- function(sql) DBI::dbGetQuery(con, sql)
rows <- list()
n_sql <- 0L
for (ch in split(pids, ceiling(seq_along(pids) / 2000))) {
  where <- paste0(
    "year BETWEEN 2015 AND 2024 AND (\"PSTV01\"::bigint)::text IN (",
    paste(DBI::dbQuoteLiteral(con, ch), collapse = ","), ")"
  )
  rows[[length(rows) + 1]] <- q(paste0(
    "SELECT (\"PSTV01\"::bigint)::text AS \"PSTV01\", year::int AS year, \"FKL15A\", \"SDX\" FROM reguler.fkrtl WHERE ", where
  ))
  n_sql <- n_sql + q(paste0("SELECT count(*)::int AS n FROM reguler.fkrtl WHERE ", where))$n
}
x <- do.call(rbind, rows)
if (nrow(x) != n_sql) stop("Row count mismatch: ", nrow(x), " read, ", n_sql, " in the source.")
n_pts <- length(unique(x$PSTV01))
if (n_pts != length(pids)) stop("Patients with a claim: ", n_pts, " read, ", length(pids), " expected from the bundle.")
# The engine's case rule on the raw rows (SQL three-valued logic: a row with FKL15A missing is dropped by its Z09 exclusion).
up <- function(v) toupper(as.character(v))
dx <- up(x$FKL15A); sd <- up(x$SDX)
m_dx <- !is.na(dx) & grepl("^I2[045]", dx)
m_sd <- !is.na(sd) & grepl("(^|;|[^A-Z0-9])I2[045]", sd)
z09 <- !m_dx & !is.na(dx) & substr(trimws(dx), 1, 3) == "Z09"
n_case <- sum(!is.na(dx) & (m_dx | m_sd) & !z09)
if (n_case != n_case_rows) stop("Claim rows that pass the case rule: ", n_case, " read, ", n_case_rows, " in the bundle (A$cohort$rows).")
saveRDS(x, file.path(DATA, "hospital_claims.rds"), compress = "xz")
DBI::dbExecute(con, "COMMIT")
DBI::dbDisconnect(con)
message("hospital_claims.rds: ", nrow(x), " claim rows, ", n_pts, " patients (expected ", n_expected, "); ", n_case, " rows pass the case rule (expected ", n_case_rows, ")")
f <- file.path(DATA, "hospital_claims.rds")
write.csv(data.frame(
  file = "hospital_claims.rds", rows = nrow(x), source_rows = n_sql, patients = n_pts, expected_patients = n_expected,
  case_rule_rows = n_case, expected_case_rule_rows = n_case_rows,
  md5 = unname(tools::md5sum(f)), bytes = file.size(f), extracted = format(Sys.time())
), file.path(DATA, "hospital_claims_manifest.csv"), row.names = FALSE)
