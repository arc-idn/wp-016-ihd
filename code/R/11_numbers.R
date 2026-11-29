# Step 11. Every number quoted in the text of the paper, registered once with its key. The text reads a number only through the register (N$key$text), so
# no number in the prose is typed by hand. Figures from outside the data (the literature) are registered at the end with their sources. Reads A, pt, srs,
# ICL, ci_served, ci_inp, cramv, n_ok (R/06_load.R and R/10_equity.R), the exhibits carried from edition 2 (data/frozen/) and data/hospital_claims.rds;
# writes nothing (the register is written to outputs/_numbers.csv at the end of the render).

p1 <- function(x) pct(x, 1); p2 <- function(x) pct(x, 2)
yv <- function(d, col, y) d[[col]][d$yr == y]
rawf <- function(x) f(x, 0)

# ---- the cohort and the series ------------------------------------------------------------------------------------------
num("n_cohort", A$cohort$pts, rawf(A$cohort$pts)); num("n_rows", A$cohort$rows, rawf(A$cohort$rows)); num("wt_cohort", A$cohort$wt_pt, rawf(A$cohort$wt_pt))
num("pre15", yv(A$pre_series, "raw_claims", 2015), rawf(yv(A$pre_series, "raw_claims", 2015))); num("pre16", yv(A$pre_series, "raw_claims", 2016), rawf(yv(A$pre_series, "raw_claims", 2016)))
num("fktp_note", A$fktp_note$n, rawf(A$fktp_note$n)); num("rk_n", A$rkd$n, rawf(A$rkd$n))
# share of the hospital claims of the cohort patients with an empty admission diagnosis, by year (from the raw diagnosis fields)
.cl <- readRDS("data/hospital_claims.rds")
.na <- tapply(is.na(.cl$FKL15A) | trimws(.cl$FKL15A) == "", .cl$year, mean) * 100
num("na17", .na[["2017"]], p1(.na[["2017"]])); num("na18", .na[["2018"]], p1(.na[["2018"]])); num("na19", .na[["2019"]], p1(.na[["2019"]])); rm(.cl)

yr <- A$year; pr <- A$prev_rate; jk <- setNames(pr$jkn, pr$yr)
for (y in c(17, 19, 20, 21, 22, 23, 24)) {
  num(paste0("y", y), yv(yr, "wt", 2000 + y), rawf(yv(yr, "wt", 2000 + y)))
  num(paste0("rate", y), yv(pr, "per100k", 2000 + y), f(yv(pr, "per100k", 2000 + y), 1))
}
num("raw17", yv(yr, "raw", 2017), rawf(yv(yr, "raw", 2017))); num("raw24", yv(yr, "raw", 2024), rawf(yv(yr, "raw", 2024)))
num("fold", yv(yr, "wt", 2024) / yv(yr, "wt", 2017), f(yv(yr, "wt", 2024) / yv(yr, "wt", 2017), 1))
num("rate_fold", yv(pr, "per100k", 2024) / yv(pr, "per100k", 2017), f(yv(pr, "per100k", 2024) / yv(pr, "per100k", 2017), 1))
num("mem_fold", jk[["2024"]] / jk[["2017"]], f(jk[["2024"]] / jk[["2017"]], 1))
num("fall20", 100 * (yv(yr, "wt", 2019) - yv(yr, "wt", 2020)) / yv(yr, "wt", 2019), p1(100 * (yv(yr, "wt", 2019) - yv(yr, "wt", 2020)) / yv(yr, "wt", 2019)))
num("p_i25_24", 100 * yv(yr, "wt_chronic", 2024) / yv(yr, "wt", 2024), p1(100 * yv(yr, "wt_chronic", 2024) / yv(yr, "wt", 2024)))
for (y in c(18, 21, 24)) num(paste0("inc", y), yv(A$incidence, "per100k", 2000 + y), f(yv(A$incidence, "per100k", 2000 + y), 1))

# ---- who the patients are ---------------------------------------------------------------------------------------------------
ad <- setNames(A$age_dist$pct, A$age_dist$ageband)
num("age_5564", ad[["55-64"]], p1(ad[["55-64"]])); num("age_6574", ad[["65-74"]], p1(ad[["65-74"]])); num("age_u40", ad[["<40"]], p1(ad[["<40"]])); num("age_75", ad[["75+"]], p1(ad[["75+"]]))
rs <- A$repr_sex
num("male", rs$served_pct[rs$sex_lab == "Male"], p1(rs$served_pct[rs$sex_lab == "Male"])); num("male_gen", rs$genpop_pct[rs$sex_lab == "Male"], p1(rs$genpop_pct[rs$sex_lab == "Male"]))
num("repr_m", rs$repr[rs$sex_lab == "Male"], f(rs$repr[rs$sex_lab == "Male"], 2))
t1 <- read.csv(file.path(FZ, "table1.csv"), check.names = FALSE, stringsAsFactors = FALSE)
t1v <- function(ch, cat, col) paste0(t1[[col]][t1$Characteristic == ch & t1$Category == cat], "%")
num("t1_u40", NA, t1v("Age group", "<40", "Overall %")); num("t1_u40_gen", NA, t1v("Age group", "<40", "General JKN %"))
num("t1_5564", NA, t1v("Age group", "55-64", "Overall %")); num("t1_5564_gen", NA, t1v("Age group", "55-64", "General JKN %"))
num("t1_c3", NA, t1v("Ward class", "Class III", "Overall %")); num("t1_c3_gen", NA, t1v("Ward class", "Class III", "General JKN %"))
gi <- setNames(A$geo_island$pct, A$geo_island$island)
num("isl_java", gi[["Java"]], p1(gi[["Java"]])); num("isl_sum", gi[["Sumatra"]], p1(gi[["Sumatra"]]))
.rest <- sum(gi[c("Sulawesi", "Kalimantan", "Bali-Nusra", "Maluku-Papua")]); num("isl_rest", .rest, p1(.rest))
gp <- A$geo_prov; gpp <- setNames(gp$pct, gp$prov_name)
.p3 <- sum(gpp[c("Jawa Barat", "Jawa Timur", "Jawa Tengah")]); num("prov3", .p3, p1(.p3)); num("prov_wj", gpp[["Jawa Barat"]], p1(gpp[["Jawa Barat"]]))

# ---- care ---------------------------------------------------------------------------------------------------------------------
cv <- setNames(A$coverage$pct, A$coverage$grpc)
num("p_outonly", cv[["FKRTL outpatient only"]], p1(cv[["FKRTL outpatient only"]])); num("p_inp", cv[["Ever hospitalised"]], p1(cv[["Ever hospitalised"]]))
cl <- setNames(A$care_level$wt, A$care_level$lvl)
num("p_rj_claims", 100 * cl[["RJ"]] / sum(cl), p1(100 * cl[["RJ"]] / sum(cl))); num("rj_ri", cl[["RJ"]] / cl[["RI"]], f(cl[["RJ"]] / cl[["RI"]], 0))
ca <- A$care_year
cay <- function(l, y) ca$wt[ca$lvl == l & ca$yr == y]; car <- function(l, y) ca$raw[ca$lvl == l & ca$yr == y]
num("rj_fold", cay("RJ", 2024) / cay("RJ", 2017), f(cay("RJ", 2024) / cay("RJ", 2017), 1)); num("ri_fold", cay("RI", 2024) / cay("RI", 2017), f(cay("RI", 2024) / cay("RI", 2017), 1))
num("ri_sh17", 100 * car("RI", 2017) / (car("RI", 2017) + car("RJ", 2017)), p1(100 * car("RI", 2017) / (car("RI", 2017) + car("RJ", 2017))))
num("ri_sh24", 100 * car("RI", 2024) / (car("RI", 2024) + car("RJ", 2024)), p1(100 * car("RI", 2024) / (car("RI", 2024) + car("RJ", 2024))))
fk <- A$fktp_year; .f1724 <- sum(fk$n[fk$yr >= 2017])
num("fktp_1724", .f1724, rawf(.f1724)); num("fktp_fold", fk$n[fk$yr == 2024] / fk$n[fk$yr == 2017], f(fk$n[fk$yr == 2024] / fk$n[fk$yr == 2017], 1))
.h <- function(y) car("RI", y) + car("RJ", y); num("hosp_fold", .h(2024) / .h(2017), f(.h(2024) / .h(2017), 1))
num("cas_rj1", A$cascade$pct[2], p1(A$cascade$pct[2])); num("cas_rj2", A$cascade$pct[3], p1(A$cascade$pct[3]))
ri <- setNames(A$rj_intensity$pct, as.character(A$rj_intensity$rjband)); num("rj6", ri[["6+"]], p1(ri[["6+"]])); num("rj0", ri[["0"]], p1(ri[["0"]]))
l4 <- read.csv(file.path(FZ, "L4_continuity.csv"), check.names = FALSE, colClasses = "character")
num("gap_med", NA, l4$Value[l4[[1]] == "Median inter-visit gap (days)"]); num("gap_180", NA, l4$Value[l4[[1]] == "% inter-visit gaps >180 days"])
sv <- A$sev_fkl23; sv$pct <- 100 * sv$wt / sum(sv$wt); svp <- setNames(sv$pct, sv$severity)
num("sev_mild", svp[["2 Mild"]], p1(svp[["2 Mild"]])); num("sev_mod", svp[["3 Moderate"]], p1(svp[["3 Moderate"]])); num("sev_sev", svp[["4 Severe"]], p1(svp[["4 Severe"]]))
sa <- A$sev_age |> dplyr::group_by(ageband) |> dplyr::mutate(pct = 100 * wt / sum(wt)) |> dplyr::ungroup()
num("sev_u40", NA, p1(sa$pct[sa$ageband == "<40" & sa$severity == "4 Severe"])); num("sev_75", NA, p1(sa$pct[sa$ageband == "75+" & sa$severity == "4 Severe"]))
lo <- A$los_overall; lb <- setNames(A$los_band$mean_los, A$los_band$ageband); ly <- A$los_year; lt <- setNames(A$los_type$mean_los, A$los_type$type)
num("los_mean", lo$mean_los, f(lo$mean_los, 1)); num("los_med", lo$median_los, f(lo$median_los, 0)); num("los_u40", lb[["<40"]], f(lb[["<40"]], 1)); num("los_75", lb[["75+"]], f(lb[["75+"]], 1))
num("los17", yv(ly, "mean_los", 2017), f(yv(ly, "mean_los", 2017), 1)); num("los24", yv(ly, "mean_los", 2024), f(yv(ly, "mean_los", 2024), 1))
num("los_ang", lt[["Angina pectoris (I20)"]], f(lt[["Angina pectoris (I20)"]], 1)); num("los_i25", lt[["Chronic CHD (I25)"]], f(lt[["Chronic CHD (I25)"]], 1))
kr <- A$kelas_rs; krp <- setNames(100 * kr$wt / sum(kr$wt), kr$kelas_rs)
for (k in c("a", "b", "c", "d")) num(paste0("hosp_", k), krp[[paste0("Hospital class ", toupper(k))]], p1(krp[[paste0("Hospital class ", toupper(k))]]))
ow <- A$ownership; owp <- setNames(100 * ow$wt / sum(ow$wt), ow$owner); num("own_pub", owp[["Public"]], p1(owp[["Public"]])); num("own_priv", owp[["Private"]], p1(owp[["Private"]]))
rt <- setNames(A$referrer_type$pct, A$referrer_type$perujuk); num("ref_hosp", rt[["Hospital"]], p1(rt[["Hospital"]])); num("ref_pusk", rt[["Puskesmas"]], p1(rt[["Puskesmas"]]))
rr <- A$referral_rate_year; num("ref_link24", yv(rr, "pct_via_fktp", 2024), p1(yv(rr, "pct_via_fktp", 2024))); num("ref_link18", yv(rr, "pct_via_fktp", 2018), p1(yv(rr, "pct_via_fktp", 2018)))
l3 <- read.csv(file.path(FZ, "L3_fkp02_gate.csv"), check.names = FALSE, stringsAsFactors = FALSE)
.in <- as.numeric(l3$`% referred`[l3$Setting == "Inpatient"]); .out <- as.numeric(l3$`% referred`[l3$Setting == "Outpatient"])
num("fz_in_lo", NA, p1(min(.in))); num("fz_in_hi", NA, p1(max(.in))); num("fz_out_lo", NA, p1(min(.out))); num("fz_out_hi", NA, p1(max(.out)))
rg <- A$referral_geo
num("geo_same", 100 * rg$same_kab / rg$tot, p1(100 * rg$same_kab / rg$tot)); num("geo_cross_kab", 100 * rg$cross_kab / rg$tot, p1(100 * rg$cross_kab / rg$tot)); num("geo_cross_prov", 100 * rg$cross_prov / rg$tot, p1(100 * rg$cross_prov / rg$tot))
num("mf_kab", A$mf_geo$same_kab, p1(A$mf_geo$same_kab)); num("mf_prov", A$mf_geo$same_prov, p1(A$mf_geo$same_prov))

# ---- outcomes ---------------------------------------------------------------------------------------------------------------
co <- A$cfr_overall; num("n_inp", co$n_inp, rawf(co$n_inp)); num("deaths_all", co$deaths, rawf(co$deaths)); num("cfr_all", co$cfr_pct, p2(co$cfr_pct))
num("cfr24", A$y2024_inp$cfr_pct, p2(A$y2024_inp$cfr_pct))
ca2 <- setNames(A$cfr_age$cfr_pct, A$cfr_age$ageband); num("cfr_u40", ca2[["<40"]], p2(ca2[["<40"]])); num("cfr_4054", ca2[["40-54"]], p2(ca2[["40-54"]])); num("cfr_75", ca2[["75+"]], p2(ca2[["75+"]]))
cs <- setNames(A$cfr_sev$cfr_pct, A$cfr_sev$severity); num("cfr_mild", cs[["2 Mild"]], p2(cs[["2 Mild"]])); num("cfr_mod", cs[["3 Moderate"]], p2(cs[["3 Moderate"]])); num("cfr_sev", cs[["4 Severe"]], p2(cs[["4 Severe"]]))
cx <- setNames(A$cfr_sex$cfr_pct, A$cfr_sex$sex_lab); num("cfr_f", cx[["Female"]], p2(cx[["Female"]])); num("cfr_m", cx[["Male"]], p2(cx[["Male"]]))
num("cfr_year_lo", min(A$cfr_year$cfr_pct), p2(min(A$cfr_year$cfr_pct))); num("cfr_year_hi", max(A$cfr_year$cfr_pct), p2(max(A$cfr_year$cfr_pct)))
m3 <- A$mort30; num("m30", m3$m30_pct, p2(m3$m30_pct)); m3a <- setNames(A$mort30_age$m30_pct, A$mort30_age$ageband); num("m30_u40", m3a[["<40"]], p2(m3a[["<40"]])); num("m30_75", m3a[["75+"]], p2(m3a[["75+"]]))
num("re30", A$readmit$readmit30_pct, p1(A$readmit$readmit30_pct)); num("re90", A$readmit$readmit90_pct, p1(A$readmit$readmit90_pct))
num("mort_n", A$mort_overall$deaths_pstv18, rawf(A$mort_overall$deaths_pstv18)); num("mort_pct", A$mort_overall$crude_pct, p1(A$mort_overall$crude_pct))
cp <- A$cfr_pathway; .p1 <- grepl("primary diagnosis", cp$jalur); .p2 <- grepl("secondary diagnosis only", cp$jalur)
num("path1_n", cp$n_inp[.p1], rawf(cp$n_inp[.p1])); num("path2_n", cp$n_inp[.p2], rawf(cp$n_inp[.p2])); num("path1_cfr", cp$cfr_pct[.p1], p2(cp$cfr_pct[.p1])); num("path2_cfr", cp$cfr_pct[.p2], p2(cp$cfr_pct[.p2]))

# ---- comorbidity ------------------------------------------------------------------------------------------------------------
cm <- setNames(A$comorbid$pct, A$comorbid$komorbid)
for (k in list(c("ht", "Hypertension (I10-15)"), c("hf", "Heart failure (I50)"), c("dm", "Diabetes (E10-14)"), c("dys", "Dyslipidaemia (E78)"), c("stroke", "Stroke (I60-69)"),
               c("ckd", "Chronic kidney disease (N17-19)"), c("ami", "Acute myocardial infarction (I21-22)"))) num(paste0("co_", k[1]), cm[[k[2]]], p1(cm[[k[2]]]))
cc <- setNames(A$comorbid_count$pct, A$comorbid_count$n_komorbid)
for (k in c("0", "1", "2", "3+")) num(paste0("cc", sub("\\+", "", k)), cc[[k]], p1(cc[[k]]))
num("p_multi", cc[["2"]] + cc[["3+"]], p1(cc[["2"]] + cc[["3+"]]))

# ---- revascularisation ------------------------------------------------------------------------------------------------------
rv <- A$revasc_overall
num("revasc_all", rv$revasc_pct, p1(rv$revasc_pct)); num("revasc24", A$y2024_inp$revasc_pct, p1(A$y2024_inp$revasc_pct))
num("pci", rv$pci, rawf(rv$pci)); num("cabg", rv$cabg, rawf(rv$cabg)); num("cath", rv$cath, rawf(rv$cath)); num("icu", rv$icu, rawf(rv$icu))
num("icu_pct", 100 * rv$icu / rv$n_inp, p1(100 * rv$icu / rv$n_inp))
ry <- A$revasc_year; num("rv17", yv(ry, "revasc_pct", 2017), p1(yv(ry, "revasc_pct", 2017))); num("rv_max", max(ry$revasc_pct), p1(max(ry$revasc_pct))); num("rv24", yv(ry, "revasc_pct", 2024), p1(yv(ry, "revasc_pct", 2024)))
stopifnot(ry$yr[which.max(ry$revasc_pct)] == 2021)
ra <- setNames(A$revasc_age$revasc_pct, A$revasc_age$ageband); num("rv_4054", ra[["40-54"]], p1(ra[["40-54"]])); num("rv_75", ra[["75+"]], p1(ra[["75+"]]))
ri2 <- setNames(A$revasc_island$revasc_pct, A$revasc_island$island)
num("rv_bali", ri2[["Bali-Nusra"]], p1(ri2[["Bali-Nusra"]])); num("rv_java", ri2[["Java"]], p1(ri2[["Java"]])); num("rv_sul", ri2[["Sulawesi"]], p1(ri2[["Sulawesi"]])); num("rv_mal", ri2[["Maluku-Papua"]], p1(ri2[["Maluku-Papua"]]))
rsg <- setNames(A$revasc_seg$revasc_pct, A$revasc_seg$pbi); num("rv_nonpbi", rsg[["Non-PBI"]], p1(rsg[["Non-PBI"]])); num("rv_pbi", rsg[["PBI (subsidised)"]], p1(rsg[["PBI (subsidised)"]]))
cr <- A$cfr_revasc; .w <- grepl("^With ", cr$grp)
num("cfr_rv", cr$cfr_pct[.w], p2(cr$cfr_pct[.w])); num("cfr_norv", cr$cfr_pct[!.w], p2(cr$cfr_pct[!.w]))

# ---- spending ----------------------------------------------------------------------------------------------------------------
cy <- A$cost_year
num("cost17_tn", yv(cy, "total_bil_idr", 2017) / 1000, f(yv(cy, "total_bil_idr", 2017) / 1000, 2)); num("cost24_tn", A$y2024_cost$total_bil / 1000, f(A$y2024_cost$total_bil / 1000, 2))
num("cost_all_tn", A$cost_total_bil / 1000, f(A$cost_total_bil / 1000, 2))
cst <- A$cost_setting; num("cost_ri_share", 100 * cst$total_bil[cst$setting == "Inpatient"] / sum(cst$total_bil), p1(100 * cst$total_bil[cst$setting == "Inpatient"] / sum(cst$total_bil)))
num("cost_ri_mean", cst$mean_cost[cst$setting == "Inpatient"] / 1e6, f(cst$mean_cost[cst$setting == "Inpatient"] / 1e6, 2)); num("cost_rj_mean", cst$mean_cost[cst$setting == "Outpatient"] / 1e6, f(cst$mean_cost[cst$setting == "Outpatient"] / 1e6, 2))
num("mean17", yv(cy, "mean_cost", 2017) / 1e6, f(yv(cy, "mean_cost", 2017) / 1e6, 2)); num("mean24", yv(cy, "mean_cost", 2024) / 1e6, f(yv(cy, "mean_cost", 2024) / 1e6, 2))
cag <- setNames(A$cost_age$total_bil / 1000, A$cost_age$ageband); num("cost_5564", cag[["55-64"]], f(cag[["55-64"]], 2)); num("cost_6574", cag[["65-74"]], f(cag[["65-74"]], 2))
num("meanc_u40", A$cost_age$mean_cost[A$cost_age$ageband == "<40"] / 1e6, f(A$cost_age$mean_cost[A$cost_age$ageband == "<40"] / 1e6, 2))
ci <- A$cost_island; num("cost_java", 100 * ci$total_bil[ci$island == "Java"] / sum(ci$total_bil), p1(100 * ci$total_bil[ci$island == "Java"] / sum(ci$total_bil)))
cvr <- setNames(A$cost_revasc$mean_cost, A$cost_revasc$grp); .cv <- A$cost_revasc
num("cost_rv_fold", cvr[["With revascularisation"]] / cvr[["Without revascularisation"]], f(cvr[["With revascularisation"]] / cvr[["Without revascularisation"]], 1))
num("cost_rv_mean", cvr[["With revascularisation"]] / 1e6, f(cvr[["With revascularisation"]] / 1e6, 1)); num("cost_norv_mean", cvr[["Without revascularisation"]] / 1e6, f(cvr[["Without revascularisation"]] / 1e6, 1))
num("cost_rv_share", 100 * .cv$total_bil[.cv$grp == "With revascularisation"] / sum(.cv$total_bil), p1(100 * .cv$total_bil[.cv$grp == "With revascularisation"] / sum(.cv$total_bil)))
cb <- A$cbg_top[1, ]; num("cbg1_bil", cb$total_bil, f(cb$total_bil, 1)); num("cbg1_n", cb$n, rawf(cb$n))
pa <- setNames(A$pareto$spend_share, A$pareto$top_pct)
for (k in c(1, 5, 10, 20)) num(paste0("par", k), pa[[as.character(k)]], p1(pa[[as.character(k)]]))
num("vhc_p95", A$vhc$p95 / 1e6, f(A$vhc$p95 / 1e6, 1)); num("vhc_p99", A$vhc$p99 / 1e6, f(A$vhc$p99 / 1e6, 1)); num("vhc_max", A$vhc$maxc / 1e6, f(A$vhc$maxc / 1e6, 1))

# ---- equity -----------------------------------------------------------------------------------------------------------------
sg2 <- setNames(A$equity_seg$per100k, A$equity_seg$segmen)
num("seg_nw", sg2[["Bukan Pekerja"]], f(sg2[["Bukan Pekerja"]], 1)); num("seg_pbpu", sg2[["PBPU (Mandiri)"]], f(sg2[["PBPU (Mandiri)"]], 1)); num("seg_ppu", sg2[["PPU"]], f(sg2[["PPU"]], 1))
num("seg_apbd", sg2[["PBI APBD"]], f(sg2[["PBI APBD"]], 1)); num("seg_apbn", sg2[["PBI APBN"]], f(sg2[["PBI APBN"]], 1))
num("icl", ICL$icl_pbpu, f(ICL$icl_pbpu, 2))
si <- setNames(A$served_island$per100k, A$served_island$island); num("rate_java", si[["Java"]], f(si[["Java"]], 1)); num("rate_mal", si[["Maluku-Papua"]], f(si[["Maluku-Papua"]], 1))
sp <- A$served_prov |> dplyr::arrange(dplyr::desc(per100k)); stopifnot(sp$prov_name[2] == "Bali", sp$prov_name[3] == "DI Yogyakarta")
num("prov_top1", NA, sp$prov_name[1]); num("prov_top1_r", sp$per100k[1], f(sp$per100k[1], 1)); num("prov_top2_r", sp$per100k[2], f(sp$per100k[2], 1)); num("prov_top3_r", sp$per100k[3], f(sp$per100k[3], 1))
spl <- sp |> dplyr::filter(!grepl("diketahui", prov_name)) |> dplyr::arrange(per100k); num("prov_low1", NA, spl$prov_name[1]); num("prov_low1_r", spl$per100k[1], f(spl$per100k[1], 1)); num("prov_low2", NA, spl$prov_name[2]); num("prov_low2_r", spl$per100k[2], f(spl$per100k[2], 1))
sag <- setNames(A$served_age$per100k, A$served_age$ageband); num("agerate_u40", sag[["<40"]], f(sag[["<40"]], 1)); num("agerate_6574", sag[["65-74"]], f(sag[["65-74"]], 1)); num("agerate_75", sag[["75+"]], f(sag[["75+"]], 1))
l7 <- read.csv(file.path(FZ, "L7_age_standardised.csv"), check.names = FALSE, colClasses = "character"); l7v <- setNames(l7$`Age-std ratio`, l7$Segment)
num("std_ppu", NA, l7v[["PPU (formal-sector employee)"]]); num("std_apbd", NA, l7v[["PBI regional-subsidised"]]); num("std_apbn", NA, l7v[["PBI central-subsidised"]])
num("std_pbpu", NA, l7v[["PBPU (informal self-paying)"]]); num("std_nw", NA, l7v[["Non-worker (BP)"]])
num("ci_served", ci_served$CI, f(ci_served$CI, 3)); num("ci_inp", ci_inp$CI, f(ci_inp$CI, 3)); num("cramv", cramv, f(cramv, 3))
l6 <- read.csv(file.path(FZ, "L6_concentration_index.csv"), check.names = FALSE, colClasses = "character"); l6v <- setNames(gsub("−", "-", l6$`Concentration Index`), l6$`Outcome measure`)
num("ci_old_vis", NA, l6v[["Visit intensity"]]); num("ci_old_inp", NA, l6v[["Ever inpatient"]]); num("ci_old_com", NA, l6v[["Comorbidity count"]])

# ---- the community --------------------------------------------------------------------------------------------------------
num("rkd_per_mille", A$rkd$natl_per_mille, f(A$rkd$natl_per_mille, 2)); num("jkn_cum", A$gap$jkn_ihd_served_per_mille_cum, f(A$gap$jkn_ihd_served_per_mille_cum, 2)); num("jkn_24", A$gap$jkn_ihd_served_per_mille_2024, f(A$gap$jkn_ihd_served_per_mille_2024, 2))
num("gap_share24", 100 * A$gap$jkn_ihd_served_per_mille_2024 / A$rkd$natl_per_mille, p1(100 * A$gap$jkn_ihd_served_per_mille_2024 / A$rkd$natl_per_mille))
num("gap_share_cum", 100 * A$gap$jkn_ihd_served_per_mille_cum / A$rkd$natl_per_mille, p1(100 * A$gap$jkn_ihd_served_per_mille_cum / A$rkd$natl_per_mille))
gq <- setNames(A$gap_prov$ratio, A$gap_prov$prov_name)
for (k in list(c("gor", "Gorontalo"), c("mal", "Maluku"), c("sultra", "Sulawesi Tenggara"), c("jak", "DKI Jakarta"), c("sumbar", "Sumatera Barat"), c("bali", "Bali"))) num(paste0("gap_", k[1]), gq[[k[2]]], f(gq[[k[2]]], 1))

# ---- the frozen exhibits' values quoted in the text come from data/frozen/ (above); figures from the literature, each with its source ------------------
num("gbd_cvd", 18.6, "18.6 million"); num("gbd_ihd", 9.14, "9.14 million")                                        # Roth 2020: deaths in 2019
num("yusuf_apl", 25.3, "25.3%"); num("yusuf_bb", 17.4, "17.4%"); num("yusuf_ace", 19.5, "19.5%"); num("yusuf_stat", 14.6, "14.6%")   # Yusuf 2011: PURE, use of drugs
num("dakota_density", 1.23, "1.23"); num("dakota_urban", 95, "95%"); num("dakota_rural", 66.9, "66.9%")                  # Dakota 2026: cath labs per million, 2-hour access
num("qalby_fall", 50.8, "50.8%"); num("nug_fall", 27.8, "27.8%")                                                     # Qalby 2024: in-hospital mortality; Nugraheni 2023: patients 2019 to 2020
