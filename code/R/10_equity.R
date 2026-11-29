# Step 10. Equity objects and the consistency checks of the paper: the rate of patients served by segment, the inverse care law ratio, the share of patients
# ever admitted by segment with its chi-square test, the Concentration Index (ARC locked method) and the arithmetic checks of the bundle. The objects are
# computed once here, so the text and the exhibits quote the same values. Reads A and pt (R/06_load.R) and R/arc_equity.R; writes nothing.

source("R/arc_equity.R")                                  # the ARC locked equity method: arc_icl(), arc_ci(), ARC_CI_CAVEAT

# rate of patients served per 1,000 members of the segment, with the inverse care law ratio (self-paying segment against the mean of the two subsidised segments)
srs <- A$equity_seg |> mutate(per_1000=per100k/100, prop=served_wt/wt,
  grp=ifelse(pbi=="PBI (subsidised)","PBI (subsidised)","Non-PBI"),
  segmen=forcats::fct_reorder(segmen, per_1000), seg_en=forcats::fct_reorder(seg_en, per_1000))
ICL <- arc_icl(srs$segmen, srs$wt, srs$per_1000)

# share of patients ever admitted by segment (Table L.6b) with the chi-square test and Cramer's V on the sample without weights
SEG_ORD <- c("Bukan Pekerja","PBI APBD","PBI APBN","PBPU (Mandiri)","PPU")
pseg <- pt |> dplyr::filter(!is.na(seg_lab), seg_lab!="Missing", seg_lab %in% SEG_ORD)
sg <- pseg |> group_by(seg_lab, seg_en) |> summarise(n=dplyr::n(), pct_pos=100*sum(w[any_ri])/sum(w), .groups="drop") |> arrange(seg_lab) |> dplyr::select(seg_en, n, pct_pos)
tabx <- table(pseg$seg_lab, pseg$any_ri)
chi <- suppressWarnings(chisq.test(tabx, correct=FALSE))
cramv <- sqrt(as.numeric(chi$statistic)/(sum(tabx)*(min(dim(tabx))-1)))

# Concentration Index of the rate served and of the share ever admitted (Kakwani, fixed segment rank)
.seg_ri <- pt |> dplyr::filter(!is.na(seg_lab), seg_lab!="Missing") |>
  group_by(segmen=seg_lab) |> summarise(r_ri=sum(w[any_ri])/sum(w), .groups="drop")
.cij <- srs |> select(segmen, wt, prop) |> left_join(.seg_ri, by="segmen")
ci_served <- arc_ci(.cij$segmen, .cij$wt, .cij$prop, index="kakwani")
ci_inp    <- arc_ci(.cij$segmen, .cij$wt, .cij$r_ri,  index="kakwani")
cid <- data.frame(Measure=c("Served rate (share of segment members)","Ever hospitalised (among served patients)"),
                  CI=c(ci_served$CI, ci_inp$CI)) |> dplyr::filter(!is.na(CI)) |>
  mutate(Measure=forcats::fct_reorder(Measure,CI))

# arithmetic checks of the bundle (Table L.8): strata add up to the cohort, weighted is at least raw, shares add up to 100, Pareto shares are monotone
strata_raw_sum <- nrow(pt); cohort_n <- as.integer(A$cohort$pts)
wge <- as.integer(all(A$year$wt >= A$year$raw))
ovr <- sapply(c("sex_lab","kelas_lab","ageband","island","seg_lab"), function(c0){
  d <- pt[!is.na(pt[[c0]]) & !pt[[c0]] %in% c("Unknown","Missing"), ]
  tot <- sum(pt$w[!is.na(pt[[c0]])])
  sum(round(100*tapply(d$w, d[[c0]], sum)/tot, 1))
})
t1_sum_min <- min(ovr)
inp_pts <- sum(pt$any_ri)
pareto_ok <- as.integer(all(A$pareto$spend_share>=0 & A$pareto$spend_share<=100) && all(diff(A$pareto$spend_share)>=0))
qa_tbl <- data.frame(
  check=c("Patients by stratum add up to the cohort","Weighted counts are at least the sample counts","Percentages of each characteristic in Table 8 add up to about 100",
          "Cohort patients >= inpatient patients","Pareto shares in [0,100] & monotone"),
  observed=c(as.character(strata_raw_sum), wge, sprintf("%.1f",t1_sum_min), as.character(cohort_n), pareto_ok),
  expected=c(as.character(cohort_n), 1L, "100", as.character(inp_pts), 1L),
  status=c(ifelse(strata_raw_sum==cohort_n,"OK","FLAG"), ifelse(wge==1,"OK","FLAG"),
           ifelse(abs(t1_sum_min-100)<1,"OK","FLAG"), ifelse(cohort_n>=inp_pts,"OK","FLAG"),
           ifelse(pareto_ok==1,"OK","FLAG")), check.names=FALSE)
n_ok <- sum(qa_tbl$status=="OK")
