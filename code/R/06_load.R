# Step 6. Load: the frozen aggregate bundle (R/01_bundle.R), the correction of Table G.2 (R/02_corrections.R), the English display labels
# (R/03_labels_en.R) and the exhibits carried from edition 2 (R/04_frozen.R). Reads ihd_jkn_aggregates.rds, data/hospital_claims.rds,
# data/icd10_3char.csv and data/frozen/; writes nothing. Result: A (list of tables), pt (one row per patient), ICDLAB, XL (list of exhibit numbers).
analysis <- local({
  source("R/01_bundle.R", local = TRUE)
  source("R/02_corrections.R", local = TRUE)
  source("R/03_labels_en.R", local = TRUE)
  list(A = A, pt = pt)
})
A <- analysis$A
pt <- analysis$pt
XL <- list()                                          # numbers behind every exhibit, filled by wcsv() while the paper renders
# Names of the three-character ICD-10 codes: the dictionary labels of the claims files (data/icd10_3char.csv, columns icd3 and name).
ICDLAB <- read.csv("data/icd10_3char.csv", stringsAsFactors = FALSE)
names(ICDLAB)[names(ICDLAB) == "name"] <- "disease"
ICDLAB$disease <- trimws(ICDLAB$disease)
# The frozen bundle carries the names of the engine run of 23 June 2026; give the table of ischaemic heart disease codes the dictionary names.
A$ihd_context$disease <- ICDLAB$disease[match(A$ihd_context$icd3, ICDLAB$icd3)]
source("R/04_frozen.R")
