# NCD-E-05: corrections to the frozen bundle for edition 3. Needs A and pt from R/01_bundle.R. The bundle itself is not changed.
#
# Fault 1, Table G.2 (number of comorbidities per patient). In the engine SQL (R/engine_ihd.R, "A$comorbid_count") each of the
# five conditions is max((FKL15A ~ x OR SDX ~ y)::int), and the five are added. A patient whose FKL15A and SDX are missing on
# every claim for one condition has a NULL for it, the sum is NULL, and a NULL fell into the ELSE branch, "3+". Edition 2 printed
# no table for this section; its chart (and the bundle) show 3+ = 12,770 patients (30.4%), which includes every patient with a
# missing term. The table is rebuilt in R from the raw hospital rows (data/hospital_claims.rds, made by R/00_extract.R), where a
# missing field is "no diagnosis here" and every flag is TRUE or FALSE. Until that file is in data/ the table and its chart
# are withheld (A$comorbid_count is NULL); the bundle's table is kept as A$ed2_comorbid_count.
# Checked and unchanged: Table G.1 (comorbidity shares). The conditions are read from hospital (FKRTL) diagnosis fields, and the
# cohort is itself defined from FKRTL claims (every patient has n_ri + n_rj >= 1), so dividing by all 41,959 patients is
# dividing by the patients whose fields were read.
# Cost: the engine already sums FKL48, the verified amount ("cost" in R/engine_ihd.R), so no cost figure changes.
stopifnot(nrow(pt) == A$cohort$pts, A$n_ihd_pts == nrow(pt), all(pt$n_ri + pt$n_rj > 0),
          sum(A$comorbid_count$n_pts) == nrow(pt), sum(pt$n_ri + pt$n_rj) == A$cohort$rows)
A$n_hosp_pts <- nrow(pt)          # every patient of the cohort has a hospital claim
A$ed2_comorbid_count <- A$comorbid_count
A$comorbid_count <- NULL          # no corrected Table G.2 until the raw hospital rows are in data/
A$comorbid_recomputed <- FALSE
A$n_null_misfiled <- NA_real_

# Conditions of Table G.1 (eight, the engine's regular expressions) and the five it counted for Table G.2.
COM_RX <- c(dm = "E1[0-4]", ht = "I1[0-5]", ckd = "N1[7-9]", stroke = "I6", hf = "I50", dys = "E78", ami = "I2[12]", obes = "E6[5-8]")
COM_FIVE <- c("dm", "ht", "ckd", "hf", "dys")
COM_KEY <- c("Diabetes (E10-14)" = "dm", "Hipertensi (I10-15)" = "ht", "Penyakit Ginjal Kronik (N17-19)" = "ckd",
             "Stroke (I60-69)" = "stroke", "Gagal Jantung (I50)" = "hf", "Dislipidemia (E78)" = "dys",
             "Infark Miokard Akut (I21-22)" = "ami", "Obesitas/Metabolik (E65-68)" = "obes")
up <- function(x) toupper(as.character(x))
# SQL three-valued logic: NULL ~ pattern is NULL (here NA), NULL OR TRUE is TRUE, NULL OR FALSE is NULL.
rxm <- function(rx, x) { r <- grepl(rx, x, perl = TRUE); r[is.na(x)] <- NA; r }
or3 <- function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE))
claims_file <- "data/hospital_claims.rds"
if (file.exists(claims_file)) {
  cl <- readRDS(claims_file)
  cl$PSTV01 <- as.character(cl$PSTV01)
  stopifnot(length(unique(cl$PSTV01)) == nrow(pt), all(unique(cl$PSTV01) %in% as.character(pt$pid)))
  dxu <- up(cl$FKL15A)
  sdu <- up(cl$SDX)
  # a claim shows the condition when FKL15A starts with it or SDX holds it (SDX is a ;-separated list)
  has <- function(rx) (!is.na(dxu) & grepl(paste0("^", rx), dxu, perl = TRUE)) |
    (!is.na(sdu) & grepl(paste0("(^|;|[^A-Z0-9])", rx), sdu, perl = TRUE))
  flags <- rowsum(sapply(COM_RX, function(rx) as.integer(has(rx))), cl$PSTV01, reorder = TRUE) > 0
  stopifnot(nrow(flags) == nrow(pt))
  # ARC_PARITY=warn only lets a test on made-up rows continue; leave it unset for the real run.
  strict <- Sys.getenv("ARC_PARITY") != "warn"
  # Table G.1 counts must come back exactly from the raw rows
  old <- setNames(A$comorbid$n_pts, COM_KEY[A$comorbid$komorbid])
  if (strict && !all(colSums(flags)[names(old)] == old)) stop("Table G.1 counts from the raw hospital rows differ from the bundle.")
  ncc <- rowSums(flags[, COM_FIVE, drop = FALSE])
  lab <- ifelse(ncc >= 3, "3+", as.character(ncc))
  cc <- data.frame(n_komorbid = c("0", "1", "2", "3+"))
  cc$n_pts <- as.numeric(vapply(cc$n_komorbid, function(k) sum(lab == k), numeric(1)))
  cc$pct <- round(100 * cc$n_pts / sum(cc$n_pts), 1)
  stopifnot(sum(cc$n_pts) == nrow(pt))
  # the bundle's rule on the same rows: a term is NULL when every claim of the patient is NULL for it; a NULL sum fell into "3+"
  term3 <- function(rx) {
    a <- or3(rxm(paste0("^", rx), dxu), rxm(paste0("(^|;|[^A-Z0-9])", rx), sdu))
    any_t <- tapply(a %in% TRUE, cl$PSTV01, any)
    any_v <- tapply(!is.na(a), cl$PSTV01, any) # TRUE when the patient has at least one non-NULL claim for the term
    ifelse(any_t, 1L, ifelse(any_v, 0L, NA_integer_))
  }
  t3 <- sapply(COM_RX[COM_FIVE], term3)
  s3 <- rowSums(t3)
  lab_old <- ifelse(is.na(s3), "3+", ifelse(s3 >= 3, "3+", as.character(s3)))
  old_tab <- vapply(cc$n_komorbid, function(k) sum(lab_old == k), numeric(1))
  want <- A$ed2_comorbid_count$n_pts[match(cc$n_komorbid, A$ed2_comorbid_count$n_komorbid)]
  if (strict && !all(old_tab == want)) stop("The bundle's count table (NULL rule) does not come back from the raw hospital rows.")
  A$n_null_misfiled <- sum(is.na(s3)) # patients with a missing term, filed under 3+ by the NULL rule
  A$comorbid_count <- cc
  A$comorbid_recomputed <- TRUE
  A$n_claim_rows <- nrow(cl)
}
