## ARC2.11 Chronic IHD (Penyakit Jantung Koroner kronis) JKN Claims - DEMAND ENGINE (reguler household sample)
## Case def: ICD-10 I20 (angina) + I24 (acute ischaemic heart disease lain) + I25 (chronic IHD) in FKL15A or SDX.
##   EXCLUDES I21/I22 (acute MI = the separate ARC2.9 AMI build).
## Cost field = FKL48 (biaya verifikasi / verified-paid) per runbook. sum(FKL48*PSTV15)/1e9 = MILIAR.
## Demographics from member-join (DISTINCT ON pid latest member_year), NOT per-claim PSTV03.
## Weighted PSTV15. count(*)->fix64. Output bundle for cached RMD.
suppressPackageStartupMessages({library(DBI); library(RPostgres); library(dplyr); library(tidyr); library(bit64)})
## Run from the project folder (Rscript analysis/R/engine_ihd.R): the bundle is written to analysis/ (paper-build reads it there),
## the log and the ICD name table live in analysis/data/. Password: PGPASSWORD in the environment only.
OUT <- if (dir.exists("analysis")) "analysis" else "."
LOG <- file.path(OUT,"data","engine.log"); cat("",file=LOG)
lg <- function(...){ m<-sprintf("[%s] %s",format(Sys.time(),"%H:%M:%S"),paste0(...)); cat(m,"\n"); cat(m,"\n",file=LOG,append=TRUE)}
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"), password=Sys.getenv("BPJS_DB_PASSWORD"))
q <- function(s) dbGetQuery(con,s); ex <- function(s) dbExecute(con,s)
fix64 <- function(df){ for(j in seq_along(df)) if(inherits(df[[j]],"integer64")) df[[j]] <- as.numeric(df[[j]]); df }
YR_LO<-2015L; YR_HI<-2024L
lg("connected")

ICDLAB <- tryCatch(read.csv(file.path(OUT,"data","icd10_3char.csv"),stringsAsFactors=FALSE) |> dplyr::rename(disease=name) |> dplyr::mutate(disease=trimws(disease)), error=function(e) data.frame(icd3=character(),disease=character()))

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",92,"Papua Barat","Maluku-Papua",
 95,"Papua Barat Daya","Maluku-Papua",96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## DJSN national JKN denominators per year (for per-100k served-prevalence trend)
djsn <- data.frame(yr=2015:2024,
  jkn=c(156.79,171.94,187.98,208.05,224.15,222.46,235.72,248.77,267.31,277.86)*1e6)

ABLAB <- c("<40","40-54","55-64","65-74","75+")
aband <- function(a) cut(a, c(-Inf,39,54,64,74,Inf), labels=ABLAB)

## demographics from member (authoritative; latest snapshot per pid; max death year)
lg("demo (member-join)")
ex("DROP TABLE IF EXISTS demo")
ex("CREATE TEMP TABLE demo AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
  \"PSTV03\"::date birth, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas,
  \"PSTV09\"::int prov, \"PSTV10\"::int kab
  FROM reguler.member WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("CREATE INDEX ON demo(pid)"); ex("ANALYZE demo")
ex("DROP TABLE IF EXISTS dyr")
ex("CREATE TEMP TABLE dyr AS SELECT (\"PSTV01\"::bigint)::text pid, max(\"PSTV18\"::int) dyear
   FROM reguler.member WHERE \"PSTV18\" IS NOT NULL GROUP BY 1")
ex("CREATE INDEX ON dyr(pid)"); ex("ANALYZE dyr")
lg("demo built")

## Chronic IHD FKRTL visit universe: I20/I24/I25 in FKL15A (3-char) or SDX (4-char prefix). Exclude Z09-only-SDX admin.
## Subtype per patient: I25 chronic IHD (dominant) > I20 angina > I24 other-acute-IHD; "ever I25" = chronic.
ex("DROP TABLE IF EXISTS dv")
ex(sprintf("CREATE TEMP TABLE dv AS
  SELECT m.pid, f.\"PSTV15\"::numeric w, m.sex, m.birth,
    (f.year::int - EXTRACT(YEAR FROM m.birth)::int) age, m.seg, m.kelas, m.prov, m.kab, dy.dyear,
    f.year::int yr, EXTRACT(MONTH FROM f.\"FKL03\"::date)::int mon,
    CASE WHEN f.\"FKL10\"=2 THEN 'RI' ELSE 'RJ' END lvl,
    f.\"FKL03\"::date d, f.\"FKL04\"::date dis, CASE WHEN f.\"FKL48\">0 THEN f.\"FKL48\"::numeric END cost,
    f.\"FKL14\"::int fkl14, f.\"FKL23\"::int sev, f.\"FKL11\"::int poli, f.\"FKL09\"::int htype,
    f.\"FKL07\"::int own, upper(trim(f.\"FKL19A\")) cbg,
    upper(left(trim(f.\"FKL15A\"),3)) code,
    (upper(f.\"FKL15A\") ~ '^I2[045]') prim_ihd,
    CASE WHEN upper(f.\"FKL15A\") ~ '^I25' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])I25' THEN 'PJK kronik (I25)'
         WHEN upper(f.\"FKL15A\") ~ '^I20' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])I20' THEN 'Angina pektoris (I20)'
         WHEN upper(f.\"FKL15A\") ~ '^I24' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])I24' THEN 'PJI akut lain (I24)' END mtype,
    -- revascularization / cath via INA-CBG description (stable-IHD elective revascularization)
    (upper(f.\"FKL19A\") ~ 'KARDIOVASKULAR PERKUTAN') pci,
    (upper(f.\"FKL19A\") ~ 'KATETERISASI JANTUNG') cath,
    (upper(f.\"FKL19A\") ~ 'BYPASS') cabg,
    (upper(f.\"FKL19A\") ~ 'INTENSIF|ICU|ICCU|VENTILASI') icu
  FROM reguler.fkrtl f
  JOIN demo m ON (f.\"PSTV01\"::bigint)::text = m.pid
  LEFT JOIN dyr dy ON dy.pid = m.pid
  WHERE f.year BETWEEN %d AND %d
    AND (upper(f.\"FKL15A\") ~ '^I2[045]' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])I2[045]')
    AND NOT (NOT (upper(f.\"FKL15A\") ~ '^I2[045]') AND upper(left(trim(f.\"FKL15A\"),3))='Z09')",
  YR_LO,YR_HI))
ex("CREATE INDEX ON dv(pid)"); ex("ANALYZE dv")
n <- fix64(q("SELECT count(*) rows, count(DISTINCT pid) pts FROM dv")); lg("dv rows ",n$rows," pts ",n$pts)

A <- list(meta=list(built=as.character(Sys.time()),
  source="Data Sampel BPJS Kesehatan 2015-2024, sampel reguler (rumah tangga ~1%); PJK kronik I20/I24/I25 (FKL15A atau SDX); tertimbang PSTV15",
  rows=n$rows, pts=n$pts,
  note="Klaim JKN = beban penyakit jantung koroner kronik yang TERLAYANI di FKRTL, BUKAN prevalensi PJK nasional. Banyak kasus PJK ringan/terkendali ditangani di layanan primer atau tidak terdiagnosis, sehingga laju terlayani adalah batas bawah beban sesungguhnya."))

## patient-level backbone
lg("patient backbone")
pt <- fix64(q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(age) age, max(seg) seg,
  max(kelas) kelas, max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER(WHERE lvl='RI') n_ri, count(*) FILTER(WHERE lvl='RJ') n_rj,
  bool_or(mtype='PJK kronik (I25)') ever_chronic, bool_or(mtype='Angina pektoris (I20)') ever_angina,
  bool_or(fkl14=3) died_inhosp,
  bool_or(pci) ever_pci, bool_or(cath) ever_cath, bool_or(cabg) ever_cabg, bool_or(icu) ever_icu,
  sum(cost) total_cost FROM dv GROUP BY pid"))
pt <- pt |> mutate(ageband=aband(age),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Tidak diketahui"),
  ## subtype hierarchy: chronic (I25) > angina (I20) > other (I24)
  type=case_when(ever_chronic~"PJK kronik (I25)", ever_angina~"Angina pektoris (I20)", TRUE~"PJI akut lain (I24)"),
  island=coalesce(prov_lu$island[match(prov,prov_lu$prov)],"Tidak diketahui"),
  any_ri=n_ri>0, revasc=ever_pci|ever_cabg)
A$cohort <- data.frame(rows=n$rows, pts=n$pts, raw_pt=nrow(pt), wt_pt=round(sum(pt$w)),
  pct_chronic=round(100*mean(pt$ever_chronic),1), pct_angina=round(100*mean(pt$ever_angina),1),
  pct_ever_inpatient=round(100*mean(pt$any_ri),1), pct_revasc=round(100*mean(pt$revasc),1))

## ---- PILLAR A: burden, demography, geography ----
lg("A burden")
A$year <- fix64(q("WITH vr AS (SELECT pid, yr, max(w) w, bool_or(mtype='PJK kronik (I25)') chronic,
   bool_or(fkl14=3) died, bool_or(lvl='RI') inp FROM dv GROUP BY pid,yr)
  SELECT yr, count(*) raw, round(sum(w)) wt, round(sum(w) FILTER(WHERE chronic)) wt_chronic,
   round(sum(w) FILTER(WHERE inp)) wt_inp FROM vr GROUP BY yr ORDER BY yr"))
## served incidence per 100k JKN (new patients first_yr, weighted) - newly-served chronic IHD proxy
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr, wt=w, name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr) |>
  left_join(djsn,by="yr") |> mutate(per100k=round(wt_new/jkn*1e5,2))
## served prevalence per 100k (any chronic-IHD claim in year / JKN denominator)
A$prev_rate <- A$year |> left_join(djsn,by="yr") |> mutate(per100k=round(wt/jkn*1e5,2))
A$pyramid <- pt |> filter(!is.na(ageband), sex %in% c(1,2)) |> count(ageband, sex_lab, wt=w, name="wt") |>
  left_join(pt |> filter(!is.na(ageband), sex %in% c(1,2)) |> count(ageband,sex_lab,name="raw"), by=c("ageband","sex_lab"))
A$age_dist <- pt |> filter(!is.na(ageband)) |> count(ageband, wt=w, name="wt") |>
  left_join(count(filter(pt,!is.na(ageband)),ageband,name="raw"),by="ageband") |> mutate(pct=round(100*wt/sum(wt),1))
A$age_sex <- pt |> filter(!is.na(ageband), sex %in% c(1,2)) |> count(ageband, sex_lab, wt=w, name="wt") |>
  tidyr::pivot_wider(names_from=sex_lab, values_from=wt, values_fill=0)
A$sex_split <- pt |> filter(sex %in% c(1,2)) |> count(sex_lab, wt=w, name="wt") |>
  left_join(count(filter(pt,sex%in%c(1,2)),sex_lab,name="raw"),by="sex_lab") |> mutate(pct=round(100*wt/sum(wt),1))
A$year_age <- fix64(q("WITH vr AS (SELECT pid, yr, max(w) w, max(age) age FROM dv GROUP BY pid,yr)
  SELECT yr, CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
   WHEN age<75 THEN '65-74' ELSE '75+' END ageband, round(sum(w)) wt FROM vr WHERE age IS NOT NULL GROUP BY 1,2 ORDER BY 1,2"))
A$geo_island <- pt |> count(island, wt=w, name="wt") |> mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))
A$geo_prov <- pt |> count(prov, wt=w, name="wt") |> left_join(count(pt,prov,name="raw"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"), pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw"),by="kab") |> arrange(desc(wt))
A$subtype_split <- pt |> count(type, wt=w, name="wt") |> left_join(count(pt,type,name="raw"),by="type") |> mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR B: FKTP (primary care) chronic-IHD contacts (secondary-prevention follow-up locus) ----
lg("B FKTP")
A$fktp_year <- fix64(q("
  SELECT left(date_kap::text,4)::int yr, count(*) n FROM reguler.fktp_2015_2016 WHERE upper(left(trim(\"FKP15\"),3)) ~ '^I2[045]' GROUP BY 1
  UNION ALL SELECT left(date_kap::text,4)::int, count(*) FROM reguler.fktp_2017_2018 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[045]' GROUP BY 1
  UNION ALL SELECT left(date_kap::text,4)::int, count(*) FROM reguler.fktp_2019_2020 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[045]' GROUP BY 1
  UNION ALL SELECT left(date_kap::text,4)::int, count(*) FROM reguler.fktp_2021 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[045]' GROUP BY 1
  UNION ALL SELECT left(date_kap::text,4)::int, count(*) FROM reguler.fktp_2022 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[045]' GROUP BY 1
  UNION ALL SELECT left(date_kap::text,4)::int, count(*) FROM reguler.fktp_2023 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[045]' GROUP BY 1
  UNION ALL SELECT left(date_kap::text,4)::int, count(*) FROM reguler.fktp_2024 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[045]' GROUP BY 1
  ")) |> dplyr::filter(yr>=YR_LO & yr<=YR_HI) |> dplyr::group_by(yr) |> dplyr::summarise(n=sum(n), .groups="drop") |> dplyr::arrange(yr)
A$fktp_note <- data.frame(n=sum(A$fktp_year$n))
## broader IHD spectrum incl AMI (I20-I25) FKTP context
A$fktp_ihd <- fix64(q("
  SELECT count(*) n FROM (
   SELECT 1 FROM reguler.fktp_2015_2016 WHERE upper(left(trim(\"FKP15\"),3)) ~ '^I2[0-5]'
   UNION ALL SELECT 1 FROM reguler.fktp_2017_2018 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[0-5]'
   UNION ALL SELECT 1 FROM reguler.fktp_2019_2020 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[0-5]'
   UNION ALL SELECT 1 FROM reguler.fktp_2021 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[0-5]'
   UNION ALL SELECT 1 FROM reguler.fktp_2022 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[0-5]'
   UNION ALL SELECT 1 FROM reguler.fktp_2023 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[0-5]'
   UNION ALL SELECT 1 FROM reguler.fktp_2024 WHERE upper(left(trim(\"FKP14A\"),3)) ~ '^I2[0-5]') z"))
## coverage: FKTP vs FKRTL
ptc <- pt |> mutate(grpc=ifelse(any_ri,"Pernah rawat inap","Hanya rawat jalan FKRTL"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc,grpc,name="raw"),by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity / LOS / setting ----
lg("C FKRTL")
A$care_level <- fix64(q("SELECT lvl, count(*) raw, round(sum(w)) wt FROM dv GROUP BY lvl"))
A$care_year <- fix64(q("SELECT yr, lvl, count(*) raw, round(sum(w)) wt FROM dv GROUP BY yr,lvl ORDER BY yr,lvl"))
A$severity_split <- pt |> count(type, wt=w, name="wt") |> left_join(count(pt,type,name="raw"),by="type") |> mutate(pct=round(100*wt/sum(wt),1))
A$sev_fkl23 <- fix64(q("SELECT CASE sev WHEN 2 THEN '2 Ringan' WHEN 3 THEN '3 Sedang' WHEN 4 THEN '4 Berat' ELSE '9 Lainnya' END severity,
  count(*) raw, round(sum(w)) wt FROM dv WHERE lvl='RI' GROUP BY 1 ORDER BY 1"))
A$sev_age <- fix64(q("SELECT CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
   WHEN age<75 THEN '65-74' ELSE '75+' END ageband,
   CASE sev WHEN 2 THEN '2 Ringan' WHEN 3 THEN '3 Sedang' WHEN 4 THEN '4 Berat' ELSE '9 Lainnya' END severity,
   count(*) raw, round(sum(w)) wt FROM dv WHERE lvl='RI' AND age IS NOT NULL GROUP BY 1,2 ORDER BY 1,2"))
A$los_overall <- fix64(q("SELECT count(*) n_inp, round(avg(dis-d)::numeric,1) mean_los,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY (dis-d)) median_los
   FROM dv WHERE lvl='RI' AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 120"))
A$los_band <- fix64(q("SELECT CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
   WHEN age<75 THEN '65-74' ELSE '75+' END ageband,
   count(*) n_inp, round(avg(dis-d)::numeric,1) mean_los,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY (dis-d)) median_los,
   percentile_cont(0.25) WITHIN GROUP (ORDER BY (dis-d)) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY (dis-d)) q3
   FROM dv WHERE lvl='RI' AND age IS NOT NULL AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 120
   GROUP BY 1 ORDER BY 1"))
A$los_year <- fix64(q("SELECT yr, count(*) n_inp, round(avg(dis-d)::numeric,1) mean_los,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY (dis-d)) median_los
   FROM dv WHERE lvl='RI' AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 120 GROUP BY yr ORDER BY yr"))
A$los_type <- fix64(q("SELECT CASE WHEN mtype IS NULL THEN 'PJI akut lain (I24)' ELSE mtype END type,
  count(*) n_inp, round(avg(dis-d)::numeric,1) mean_los, percentile_cont(0.5) WITHIN GROUP (ORDER BY (dis-d)) median_los
  FROM dv WHERE lvl='RI' AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 120 GROUP BY 1"))
A$kelas_rs <- fix64(q("SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
   WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
   WHEN htype=25 THEN 'Klinik' WHEN htype IN (13,14,15,16,17,19,20,21,22,23,24,26) THEN 'RS Khusus' ELSE 'Lainnya/Missing' END kelas_rs,
   count(*) raw, round(sum(w)) wt FROM dv WHERE lvl='RI' GROUP BY 1 ORDER BY 3 DESC"))
A$ownership <- fix64(q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM dv WHERE lvl='RI' GROUP BY 1 ORDER BY 3 DESC"))
A$dx_top <- fix64(q("SELECT code icd3, count(*) raw, round(sum(w)) wt FROM dv WHERE code ~ '^[A-Z][0-9]' GROUP BY code ORDER BY raw DESC LIMIT 15"))

## ---- PILLAR D: referral & connectivity ----
lg("D referral")
A$referral_rate_year <- fix64(q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND (upper(\"FKL15A\") ~ '^I2[045]' OR upper(\"SDX\") ~ '(^|;|[^A-Z0-9])I2[045]')
   GROUP BY yr ORDER BY yr"))
A$referrer_type <- fix64(q("SELECT \"FKL28\"::int code, count(*) raw FROM reguler.fkrtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND (upper(\"FKL15A\") ~ '^I2[045]' OR upper(\"SDX\") ~ '(^|;|[^A-Z0-9])I2[045]')
   AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC")) |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah",.default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- fix64(q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2
   AND (upper(\"FKL15A\") ~ '^I2[045]' OR upper(\"SDX\") ~ '(^|;|[^A-Z0-9])I2[045]')
   AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98"))

## ---- PILLAR E: member-faskes geography ----
lg("E member-faskes")
A$mf_geo <- fix64(q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL"))

## ---- PILLAR F: process & outcomes incl mortality ----
lg("F outcomes")
A$cfr_overall <- fix64(q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM dv WHERE lvl='RI'"))
A$cfr_age <- fix64(q("SELECT CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
   WHEN age<75 THEN '65-74' ELSE '75+' END ageband,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths, round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct
   FROM dv WHERE lvl='RI' AND age IS NOT NULL GROUP BY 1 ORDER BY 1"))
A$cfr_sex <- fix64(q("SELECT CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' ELSE 'Tidak diketahui' END sex_lab,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct FROM dv WHERE lvl='RI' AND sex IN (1,2) GROUP BY 1"))
A$cfr_sev <- fix64(q("SELECT CASE sev WHEN 2 THEN '2 Ringan' WHEN 3 THEN '3 Sedang' WHEN 4 THEN '4 Berat' ELSE '9 Lainnya' END severity,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct FROM dv WHERE lvl='RI' GROUP BY 1 ORDER BY 1"))
A$cfr_year <- fix64(q("SELECT yr, count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct FROM dv WHERE lvl='RI' GROUP BY yr ORDER BY yr"))
A$cfr_type <- fix64(q("SELECT CASE WHEN mtype IS NULL THEN 'PJI akut lain (I24)' ELSE mtype END type,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct FROM dv WHERE lvl='RI' GROUP BY 1"))
A$cfr_revasc <- fix64(q("SELECT CASE WHEN pci OR cabg THEN 'Dengan revaskularisasi (PCI/CABG)' ELSE 'Tanpa revaskularisasi' END grp,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct FROM dv WHERE lvl='RI' GROUP BY 1 ORDER BY 1"))
A$cfr_pathway <- fix64(q("SELECT CASE WHEN prim_ihd THEN 'PJK kronik diagnosis utama (FKL15A I20/24/25)' ELSE 'PJK kronik hanya diagnosis sekunder (SDX)' END jalur,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct FROM dv WHERE lvl='RI' GROUP BY 1 ORDER BY 1"))
A$deaths_age <- A$cfr_age |> mutate(death_share=round(100*deaths/sum(deaths),1))
A$mort30 <- fix64(q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3 AND (dis-d) BETWEEN 0 AND 30) d30,
   round(100.0*count(*) FILTER(WHERE fkl14=3 AND (dis-d) BETWEEN 0 AND 30)/count(*),2) m30_pct
   FROM dv WHERE lvl='RI' AND dis IS NOT NULL AND d IS NOT NULL"))
A$mort30_age <- fix64(q("SELECT CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
   WHEN age<75 THEN '65-74' ELSE '75+' END ageband,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3 AND (dis-d) BETWEEN 0 AND 30) d30,
   round(100.0*count(*) FILTER(WHERE fkl14=3 AND (dis-d) BETWEEN 0 AND 30)/count(*),2) m30_pct
   FROM dv WHERE lvl='RI' AND age IS NOT NULL AND dis IS NOT NULL AND d IS NOT NULL GROUP BY 1 ORDER BY 1"))
A$mort30_sex <- fix64(q("SELECT CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END sex_lab,
   count(*) n_inp, count(*) FILTER(WHERE fkl14=3 AND (dis-d) BETWEEN 0 AND 30) d30,
   round(100.0*count(*) FILTER(WHERE fkl14=3 AND (dis-d) BETWEEN 0 AND 30)/count(*),2) m30_pct
   FROM dv WHERE lvl='RI' AND sex IN (1,2) AND dis IS NOT NULL AND d IS NOT NULL GROUP BY 1"))
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear, wt=w, name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear") |> arrange(dyear)
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])), crude_pct=round(100*mean(!is.na(pt$dyear)),1))
A$readmit <- fix64(q("WITH inp AS (SELECT pid, d adm, dis FROM dv WHERE lvl='RI' AND d IS NOT NULL AND dis IS NOT NULL),
  j AS (SELECT a.pid,
     (EXISTS(SELECT 1 FROM dv b WHERE b.lvl='RI' AND b.pid=a.pid AND b.d>a.dis AND b.d<=a.dis+30))::int r30,
     (EXISTS(SELECT 1 FROM dv b WHERE b.lvl='RI' AND b.pid=a.pid AND b.d>a.dis AND b.d<=a.dis+90))::int r90 FROM inp a)
  SELECT count(*) n_disc, round(100.0*sum(r30)/count(*),1) readmit30_pct, round(100.0*sum(r90)/count(*),1) readmit90_pct FROM j"))

## ---- DISEASE-SPECIFIC: revascularization (PCI/CABG/cath) - secondary-prevention / stable-IHD ----
lg("disease-specific revascularization")
A$revasc_overall <- fix64(q("SELECT count(*) n_inp,
   count(*) FILTER(WHERE pci) pci, count(*) FILTER(WHERE cath) cath, count(*) FILTER(WHERE cabg) cabg,
   count(*) FILTER(WHERE icu) icu,
   round(100.0*count(*) FILTER(WHERE pci OR cabg)/count(*),1) revasc_pct,
   round(100.0*count(*) FILTER(WHERE pci)/count(*),1) pci_pct,
   round(100.0*count(*) FILTER(WHERE cabg)/count(*),2) cabg_pct,
   round(100.0*count(*) FILTER(WHERE cath)/count(*),1) cath_pct FROM dv WHERE lvl='RI'"))
A$revasc_year <- fix64(q("SELECT yr, count(*) n_inp, count(*) FILTER(WHERE pci OR cabg) revasc,
   round(100.0*count(*) FILTER(WHERE pci OR cabg)/count(*),1) revasc_pct FROM dv WHERE lvl='RI' GROUP BY yr ORDER BY yr"))
A$revasc_age <- fix64(q("SELECT CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
   WHEN age<75 THEN '65-74' ELSE '75+' END ageband,
   count(*) n_inp, count(*) FILTER(WHERE pci OR cabg) revasc,
   round(100.0*count(*) FILTER(WHERE pci OR cabg)/count(*),1) revasc_pct FROM dv WHERE lvl='RI' AND age IS NOT NULL GROUP BY 1 ORDER BY 1"))
A$revasc_island <- fix64(q("SELECT prov, count(*) n_inp, count(*) FILTER(WHERE pci OR cabg) revasc FROM dv WHERE lvl='RI' GROUP BY prov")) |>
  left_join(prov_lu,by="prov") |> filter(!is.na(island)) |> group_by(island) |>
  summarise(n_inp=sum(n_inp), revasc=sum(revasc), .groups="drop") |> mutate(revasc_pct=round(100*revasc/n_inp,1)) |> arrange(desc(revasc_pct))
A$revasc_seg <- fix64(q("SELECT CASE WHEN seg IN (2,3) THEN 'PBI (Disubsidi)' WHEN seg IN (1,4,5) THEN 'Non-PBI' ELSE 'Missing' END pbi,
   count(*) n_inp, count(*) FILTER(WHERE pci OR cabg) revasc,
   round(100.0*count(*) FILTER(WHERE pci OR cabg)/count(*),1) revasc_pct FROM dv WHERE lvl='RI' GROUP BY 1 ORDER BY 4 DESC"))

## ---- SECONDARY-PREVENTION CASCADE (chronic-IHD-specific) ----
## RJ vs RI follow-up: chronic IHD is managed largely outpatient; the cascade = sustained ambulatory follow-up.
## Proxy: among ever-served chronic IHD patients, share with >=2 RJ visits (continuity), share with FKTP contact, share revascularized.
lg("secondary-prevention cascade")
A$cascade <- data.frame(
  step=c("Pasien PJK kronik terlayani (FKRTL)","Pernah kontak rawat jalan (RJ)","Tindak lanjut RJ berkelanjutan (>=2 kunjungan RJ)",
         "Pernah rawat inap (perburukan/prosedur)","Revaskularisasi (PCI/CABG)"),
  stringsAsFactors=FALSE)
A$cascade$n_pts <- c(nrow(pt),
  sum(pt$n_rj>0), sum(pt$n_rj>=2), sum(pt$any_ri), sum(pt$revasc))
A$cascade$pct <- round(100*A$cascade$n_pts/nrow(pt),1)
A$cascade$wt <- c(round(sum(pt$w)),
  round(sum(pt$w[pt$n_rj>0])), round(sum(pt$w[pt$n_rj>=2])),
  round(sum(pt$w[pt$any_ri])), round(sum(pt$w[pt$revasc])))
## RJ visit intensity distribution (ambulatory continuity proxy)
A$rj_intensity <- pt |> mutate(rjband=cut(n_rj,c(-Inf,0,1,3,5,Inf),labels=c("0","1","2-3","4-5","6+"))) |>
  count(rjband, wt=w, name="wt") |> left_join(pt |> mutate(rjband=cut(n_rj,c(-Inf,0,1,3,5,Inf),labels=c("0","1","2-3","4-5","6+"))) |> count(rjband,name="raw"),by="rjband") |>
  mutate(pct=round(100*wt/sum(wt),1))

## ---- PILLAR G: comorbidity ----
lg("G comorbidity")
N_IHD <- nrow(pt); A$n_ihd_pts <- N_IHD
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|;|[^A-Z0-9])%1$s' THEN pid END)", rx)
A$comorbid <- fix64(q(sprintf("SELECT %s dm, %s ht, %s ckd, %s stroke, %s hf, %s dys, %s ami, %s obes
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM reguler.fkrtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN (SELECT DISTINCT pid FROM dv) p USING (pid)",
   cmd('E1[0-4]'),cmd('I1[0-5]'),cmd('N1[7-9]'),cmd('I6'),cmd('I50'),cmd('E78'),cmd('I2[12]'),cmd('E6[5-8]')))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, dm="Diabetes (E10-14)", ht="Hipertensi (I10-15)", ckd="Penyakit Ginjal Kronik (N17-19)",
    stroke="Stroke (I60-69)", hf="Gagal Jantung (I50)", dys="Dislipidemia (E78)", ami="Infark Miokard Akut (I21-22)",
    obes="Obesitas/Metabolik (E65-68)"),
    pct=round(100*n_pts/N_IHD,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
## A missing diagnosis field is "no diagnosis": COALESCE(...,0) keeps a NULL term from turning the whole sum into NULL (which the
## CASE below filed under 3+; fixed for edition 3, see analysis/R/02_corrections.R)
A$comorbid_count <- fix64(q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   max(COALESCE((upper(f.\"FKL15A\") ~ '^E1[0-4]' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])E1[0-4]')::int,0))+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^I1[0-5]' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])I1[0-5]')::int,0))+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^N1[7-9]' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])N1[7-9]')::int,0))+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^I50' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])I50')::int,0))+
   max(COALESCE((upper(f.\"FKL15A\") ~ '^E78' OR upper(f.\"SDX\") ~ '(^|;|[^A-Z0-9])E78')::int,0)) ncc
  FROM reguler.fkrtl f JOIN (SELECT DISTINCT pid FROM dv) p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1")) |> mutate(pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics (FKL48 verified-paid) ----
lg("H economics (FKL48)")
A$cost_year <- fix64(q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM dv WHERE cost IS NOT NULL GROUP BY yr ORDER BY yr"))
A$cost_setting <- fix64(q("SELECT CASE WHEN lvl='RI' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
   count(*) n_claims, round(avg(cost)) mean_cost, round(sum(cost*w)/1e9,2) total_bil
   FROM dv WHERE cost IS NOT NULL GROUP BY 1 ORDER BY 4 DESC"))
A$cost_age <- fix64(q("SELECT CASE WHEN age<40 THEN '<40' WHEN age<55 THEN '40-54' WHEN age<65 THEN '55-64'
   WHEN age<75 THEN '65-74' ELSE '75+' END ageband,
   count(*) n_claims, round(avg(cost)) mean_cost, round(sum(cost*w)/1e9,2) total_bil
   FROM dv WHERE cost IS NOT NULL AND age IS NOT NULL GROUP BY 1 ORDER BY 1"))
A$cost_revasc <- fix64(q("SELECT CASE WHEN pci OR cabg THEN 'Dengan revaskularisasi' ELSE 'Tanpa revaskularisasi' END grp,
   count(*) n_claims, round(avg(cost)) mean_cost, round(sum(cost*w)/1e9,2) total_bil
   FROM dv WHERE lvl='RI' AND cost IS NOT NULL GROUP BY 1 ORDER BY 3 DESC"))
A$cost_island <- pt |> filter(!is.na(island)) |> group_by(island) |>
  summarise(total_bil=round(sum(total_cost*w,na.rm=TRUE)/1e9,2), .groups="drop") |> arrange(desc(total_bil))
A$cbg_top <- fix64(q("SELECT cbg, count(*) n, round(avg(cost)) mean_cost, round(sum(cost*w)/1e9,2) total_bil
   FROM dv WHERE cost IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY n DESC LIMIT 12"))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$vhc <- fix64(q("WITH c AS (SELECT cost FROM dv WHERE cost IS NOT NULL)
   SELECT round(percentile_cont(0.99) WITHIN GROUP (ORDER BY cost)) p99,
   round(percentile_cont(0.95) WITHIN GROUP (ORDER BY cost)) p95,
   round(max(cost)) maxc FROM c"))

## ---- PILLAR I: equity vs general population ----
lg("I equity (reguler genm)")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
seglab <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
gseg <- fix64(q("SELECT seg, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg"))
A$equity_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="served_wt") |>
  left_join(gseg, by="seg") |> mutate(segmen=seglab[as.character(seg)],
    pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"), per100k=round(served_wt/wt*1e5,1)) |> arrange(desc(per100k))
gprov <- fix64(q("SELECT prov, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov"))
A$served_prov <- A$geo_prov |> select(prov,prov_name,island,served_wt=wt) |>
  left_join(gprov,by="prov") |> filter(!is.na(wt)&wt>0&!is.na(prov_name)) |>
  mutate(per100k=round(served_wt/wt*1e5,1)) |> arrange(desc(per100k))
gisl <- gprov |> left_join(prov_lu,by="prov") |> mutate(island=coalesce(island,"Tidak diketahui")) |>
  group_by(island) |> summarise(memb=sum(wt),.groups="drop")
A$served_island <- A$geo_island |> left_join(gisl,by="island") |> filter(!is.na(memb)&memb>0) |>
  mutate(per100k=round(wt/memb*1e5,1)) |> arrange(desc(per100k))
gage <- fix64(q("SELECT CASE WHEN (2019-EXTRACT(YEAR FROM \"PSTV03\"::date))<40 THEN '<40'
   WHEN (2019-EXTRACT(YEAR FROM \"PSTV03\"::date))<55 THEN '40-54'
   WHEN (2019-EXTRACT(YEAR FROM \"PSTV03\"::date))<65 THEN '55-64'
   WHEN (2019-EXTRACT(YEAR FROM \"PSTV03\"::date))<75 THEN '65-74' ELSE '75+' END ageband,
   round(sum(\"PSTV15\"::numeric)) memb FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) \"PSTV01\",\"PSTV03\",\"PSTV15\"
     FROM reguler.member WHERE \"PSTV03\" IS NOT NULL AND EXTRACT(YEAR FROM \"PSTV03\"::date) BETWEEN 1900 AND 2019
     ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z GROUP BY 1"))
A$served_age <- A$age_dist |> select(ageband, wt) |> left_join(gage, by="ageband") |>
  mutate(per100k=round(wt/memb*1e5,1))
A$kelas_pt <- pt |> count(kelas_lab, wt=w, name="wt") |> mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))
gp_sex <- fix64(q("SELECT sex, round(sum(w)) wt FROM genm WHERE sex IN (1,2) GROUP BY sex"))
A$repr_sex <- A$sex_split |> mutate(sex=ifelse(sex_lab=="Laki-laki",1,2)) |>
  left_join(gp_sex,by="sex") |> mutate(gp_pct=round(100*wt.y/sum(wt.y),1), repr=round(pct/gp_pct,2)) |>
  select(sex_lab, served_pct=pct, genpop_pct=gp_pct, repr)

## ---- SENSITIVITY (case-definition pathway) ----
lg("S sensitivity")
A$sens_pathway <- fix64(q("
  SELECT 'FKL15A diagnosis utama (I20/24/25)' jalur, 1 ord,
    count(*) FILTER(WHERE \"FKL10\"=2) n_ri, count(*) n_all, count(*) FILTER(WHERE \"FKL10\"=2 AND \"FKL14\"::int=3) deaths_ri
    FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND upper(\"FKL15A\") ~ '^I2[045]'
  UNION ALL SELECT 'SDX diagnosis sekunder saja (utama bukan PJK)', 2,
    count(*) FILTER(WHERE \"FKL10\"=2), count(*), count(*) FILTER(WHERE \"FKL10\"=2 AND \"FKL14\"::int=3)
    FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND NOT (upper(\"FKL15A\") ~ '^I2[045]')
      AND upper(\"SDX\") ~ '(^|;|[^A-Z0-9])I2[045]' AND NOT (upper(left(trim(\"FKL15A\"),3))='Z09')
  UNION ALL SELECT 'Hanya Z09 administratif (dikeluarkan)', 3,
    count(*) FILTER(WHERE \"FKL10\"=2), count(*), count(*) FILTER(WHERE \"FKL10\"=2 AND \"FKL14\"::int=3)
    FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND NOT (upper(\"FKL15A\") ~ '^I2[045]')
      AND upper(\"SDX\") ~ '(^|;|[^A-Z0-9])I2[045]' AND upper(left(trim(\"FKL15A\"),3))='Z09'
  ORDER BY 2"))
## broader IHD spectrum (I20-I25) - chronic vs acute split for framing
A$ihd_context <- fix64(q("SELECT left(upper(trim(\"FKL15A\")),3) icd3, count(*) raw, round(sum(\"PSTV15\")) wt
   FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND upper(\"FKL15A\") ~ '^I2[0-5]' GROUP BY 1 ORDER BY 2 DESC")) |>
  left_join(ICDLAB,by="icd3") |> mutate(disease=coalesce(disease,"(nama tidak tersedia)"))

## ---- LATEST YEAR 2024 headline block ----
lg("latest-year 2024 headline")
A$y2024 <- fix64(q("WITH vr AS (SELECT pid, max(w) w, bool_or(lvl='RI') inp, bool_or(fkl14=3) died,
    bool_or(pci OR cabg) revasc FROM dv WHERE yr=2024 GROUP BY pid)
  SELECT count(*) raw_pts, round(sum(w)) wt_pts, round(sum(w) FILTER(WHERE inp)) wt_inp FROM vr"))
A$y2024_inp <- fix64(q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) deaths,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct,
   count(*) FILTER(WHERE pci OR cabg) revasc, round(100.0*count(*) FILTER(WHERE pci OR cabg)/count(*),1) revasc_pct,
   round(avg(dis-d) FILTER(WHERE dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 120)::numeric,1) mean_los,
   round(sum(cost*w)/1e9,1) total_bil
   FROM dv WHERE yr=2024 AND lvl='RI'"))
A$y2024_cost <- fix64(q("SELECT round(sum(cost*w)/1e9,1) total_bil FROM dv WHERE yr=2024 AND cost IS NOT NULL"))
A$y2024_setting <- fix64(q("SELECT CASE WHEN lvl='RI' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil FROM dv WHERE yr=2024 AND cost IS NOT NULL GROUP BY 1 ORDER BY 3 DESC"))

## ============================ RISKESDAS TRIANGULATION ============================
## Real community heart-disease prevalence (Riskesdas 2018, B10B14 ever-diagnosed by doctor),
## weighted (weight_final), national + by province. vs JKN served chronic-IHD prevalence (treatment gap).
lg("Riskesdas triangulation (read .sav)")
RKD_OK <- FALSE
A$rkd <- tryCatch({
  suppressPackageStartupMessages(library(haven))
  f <- file.path(Sys.getenv("DATAVERSE", path.expand(Sys.getenv("ARC_DATAVERSE", "data/dataverse"))), "1. Population Based/Riskesdas/Riskesdas 2018/Individu_Riskesdas 2018_Final.sav")  # Dataverse is read-only; one DATAVERSE variable
  rd <- haven::read_sav(f, col_select=c(B10B14,weight_final,B1R1))
  rd <- rd |> mutate(dx=as.numeric(B10B14), w=as.numeric(weight_final), prov=as.numeric(B1R1)) |>
    filter(dx %in% c(1,2) & !is.na(w))
  natl <- 1000*sum(rd$w[rd$dx==1])/sum(rd$w)
  pv <- rd |> group_by(prov) |> summarise(prev_pm=round(1000*sum(w[dx==1])/sum(w),2), n=n(), .groups="drop") |>
    left_join(prov_lu,by="prov") |> filter(!is.na(prov_name)) |> arrange(desc(prev_pm))
  RKD_OK <<- TRUE
  list(natl_per_mille=round(natl,2), natl_pct=round(natl/10,2), n=nrow(rd), wpop=round(sum(rd$w)), prov=pv,
       var="B10B14 (pernah didiagnosis penyakit jantung oleh dokter)", source="Riskesdas 2018 microdata (Individu), tertimbang weight_final")
}, error=function(e){ lg("Riskesdas read FAILED: ", conditionMessage(e)); NULL })

jkn2024 <- djsn$jkn[djsn$yr==2024]
A$gap <- list(
  rkd_heart_per_mille = if(RKD_OK) A$rkd$natl_per_mille else NA,
  jkn_ihd_served_per_mille_cum = round(sum(pt$w)/jkn2024*1000,2),
  jkn_ihd_served_per_mille_2024 = round(A$y2024$wt_pts/jkn2024*1000,3),
  note="Riskesdas = penyakit jantung KESELURUHAN dilaporkan-sendiri/didiagnosis dokter (semua bentuk, all-age); JKN = PJK kronik (I20/24/25) terlayani-klaim di FKRTL. Definisi/denominator berbeda; selisih bersifat indikatif (gap pengobatan), bukan eksak.")
if(RKD_OK){
  gj <- A$served_prov |> select(prov, prov_name, island, jkn_ihd_per100k=per100k) |>
    mutate(jkn_ihd_per_mille=round(jkn_ihd_per100k/100,2))
  A$gap_prov <- A$rkd$prov |> select(prov, prov_name, island, rkd_heart_per_mille=prev_pm) |>
    left_join(gj |> select(prov, jkn_ihd_per_mille), by="prov") |>
    filter(!is.na(jkn_ihd_per_mille)) |>
    mutate(ratio=round(rkd_heart_per_mille/jkn_ihd_per_mille,1)) |> arrange(desc(rkd_heart_per_mille))
}

A$coverage_years <- fix64(q("SELECT min(yr) yr_lo, max(yr) yr_hi FROM dv"))
A$pre_series <- fix64(q("SELECT year::int yr, count(*) raw_claims FROM reguler.fkrtl
   WHERE year BETWEEN 2015 AND 2016 AND (upper(\"FKL15A\") ~ '^I2[045]' OR upper(\"SDX\") ~ '(^|;|[^A-Z0-9])I2[045]')
   GROUP BY 1 ORDER BY 1"))

A$pt <- pt
saveRDS(A, file.path(OUT,"ihd_jkn_aggregates.rds"))
lg("SAVED bundle")
cat("== cohort =="); print(A$cohort)
cat("== year =="); print(A$year)
cat("== subtype =="); print(A$subtype_split)
cat("== CFR overall =="); print(A$cfr_overall); print(A$mort30)
cat("== revasc =="); print(A$revasc_overall)
cat("== cascade =="); print(A$cascade)
cat("== 2024 =="); print(A$y2024); print(A$y2024_inp)
cat("== riskesdas natl per-mille =="); print(if(RKD_OK) A$rkd$natl_per_mille else "FAILED")
cat("== gap =="); print(A$gap)
cat("cost total bil:", A$cost_total_bil, "\n")
dbDisconnect(con); cat("DONE\n")
