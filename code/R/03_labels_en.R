# NCD-E-05: English display labels. Needs A and pt (R/01_bundle.R, R/02_corrections.R).
# The engine carries Indonesian category labels. Only the displayed text of category columns is recoded; numbers, variable
# names and structure are unchanged (labels only; grouping and weights are not touched). Two columns keep the engine's
# canonical Indonesian BPJS segment names because R/arc_equity.R matches on them: A$equity_seg$segmen and pt$seg_lab;
# their English display names sit in the new columns seg_en.
EN_LAB <- c(
  "PJK kronik diagnosis utama (FKL15A I20/24/25)" = "Chronic CHD, primary diagnosis (FKL15A I20/24/25)",
  "PJK kronik hanya diagnosis sekunder (SDX)" = "Chronic CHD as secondary diagnosis only (SDX)",
  "FKL15A diagnosis utama (I20/24/25)" = "FKL15A primary diagnosis (I20/24/25)",
  "SDX diagnosis sekunder saja (utama bukan PJK)" = "SDX secondary diagnosis only (primary is not CHD)",
  "Hanya Z09 administratif (dikeluarkan)" = "Administrative Z09 only (excluded)",
  "PJK kronik (fokus laporan)" = "Chronic CHD (focus of the report)",
  "Akut/AMI (konteks)" = "Acute / AMI (context)",
  "Bentuk PJK lain (I20/I24)" = "Other forms of CHD (I20/I24)",
  "PJK kronik (I25)" = "Chronic CHD (I25)",
  "Angina pektoris (I20)" = "Angina pectoris (I20)",
  "PJI akut lain (I24)" = "Other acute IHD (I24)",
  "Hanya rawat jalan FKRTL" = "FKRTL outpatient only",
  "Pernah rawat inap (perburukan/prosedur)" = "Ever hospitalised (worsening / procedure)",
  "Pernah rawat inap" = "Ever hospitalised",
  "Dengan revaskularisasi (PCI/CABG)" = "With revascularisation (PCI/CABG)",
  "Dengan revaskularisasi" = "With revascularisation",
  "Tanpa revaskularisasi" = "Without revascularisation",
  "Rawat Inap" = "Inpatient",
  "Rawat Jalan" = "Outpatient",
  "Hipertensi (I10-15)" = "Hypertension (I10-15)",
  "Gagal Jantung (I50)" = "Heart failure (I50)",
  "Dislipidemia (E78)" = "Dyslipidaemia (E78)",
  "Penyakit Ginjal Kronik (N17-19)" = "Chronic kidney disease (N17-19)",
  "Infark Miokard Akut (I21-22)" = "Acute myocardial infarction (I21-22)",
  "Obesitas/Metabolik (E65-68)" = "Obesity / metabolic (E65-68)",
  "Pasien PJK kronik terlayani (FKRTL)" = "Chronic CHD patients served (FKRTL)",
  "Pernah kontak rawat jalan (RJ)" = "Any outpatient (RJ) contact",
  "Tindak lanjut RJ berkelanjutan (>=2 kunjungan RJ)" = "Sustained outpatient follow-up (2 or more RJ visits)",
  "Revaskularisasi (PCI/CABG)" = "Revascularisation (PCI/CABG)",
  "2 Ringan" = "2 Mild",
  "3 Sedang" = "3 Moderate",
  "4 Berat" = "4 Severe",
  "9 Lainnya" = "9 Other",
  "RS Kelas A" = "Hospital class A",
  "RS Kelas B" = "Hospital class B",
  "RS Kelas C" = "Hospital class C",
  "RS Kelas D" = "Hospital class D",
  "RS Khusus" = "Special hospital",
  "Lainnya/Missing" = "Other / not recorded",
  "Publik" = "Public",
  "Swasta" = "Private",
  "Rumah Sakit" = "Hospital",
  "Klinik Pratama" = "Primary clinic",
  "Dokter Umum" = "General practitioner",
  "Klinik Utama" = "Main clinic",
  "Apotik" = "Pharmacy",
  "Dokter Gigi" = "Dentist",
  "Laki-laki" = "Male",
  "Perempuan" = "Female",
  "PBI (disubsidi)" = "PBI (subsidised)",
  "PBI (Disubsidi)" = "PBI (subsidised)",
  "Kelas III" = "Class III",
  "Kelas II" = "Class II",
  "Kelas I" = "Class I",
  "Tidak diketahui" = "Unknown",
  "Lainnya" = "Other",
  "Jawa" = "Java",
  "Sumatera" = "Sumatra"
)
EN_LAB_COLS <- c("grpc", "severity", "type", "jalur", "grp", "step", "komorbid", "setting", "owner", "perujuk", "kelas_rs",
                 "island", "sex_lab", "pbi", "kelas_lab")
SEG_EN <- c("Bukan Pekerja" = "Non-worker", "PBPU (Mandiri)" = "PBPU (self-paying)", "PPU" = "PPU (wage earners)",
            "PBI APBD" = "PBI APBD (local-budget subsidy)", "PBI APBN" = "PBI APBN (national-budget subsidy)")
.relab <- function(x) {
  if (is.factor(x)) {
    lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }
    x
  } else if (is.character(x)) {
    hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]])
    x
  } else x
}
.relab_df <- function(d) {
  if (!is.data.frame(d)) return(d)
  for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]])
  for (cn in names(d)) if (is.data.frame(d[[cn]])) d[[cn]] <- .relab_df(d[[cn]])
  if ("segmen" %in% names(d)) d$seg_en <- unname(SEG_EN[as.character(d$segmen)])
  if ("seg_lab" %in% names(d)) d$seg_en <- unname(SEG_EN[as.character(d$seg_lab)])
  d
}
A <- lapply(A, .relab_df)
A$pt <- .relab_df(A$pt)
pt <- A$pt
# A$age_sex is already wide: its sex columns carry the Indonesian names
names(A$age_sex) <- ifelse(names(A$age_sex) %in% names(EN_LAB), unname(EN_LAB[names(A$age_sex)]), names(A$age_sex))
