## ==========================================================================
## INF-H-02 - Infeksi Saluran Kemih (ISK) & Pielonefritis dalam JKN Indonesia
## ENGINE: schema `reguler` (sampel rumah tangga 1% -> frame tak bias untuk
## tren + rate populasi). Case universe = N10-N13 (pielonefritis/penyakit
## ginjal tubulointerstisial), N30 (sistitis), N39 (gangguan saluran kemih
## tak spesifik / N39.0 ISK). Textbook ACSC (Ambulatory Care Sensitive Cond):
## dapat dicegah oleh antibiotik dini di PHC; pielonefritis (N10/N11/N12/N13)
## = eskalasi upper-tract yang sebaiknya tak perlu rawat inap bila ISK bawah
## ditangani lebih awal. COST = FKL48 (biaya verifikasi / verified-paid),
## bukan FKL47. Tertimbang PSTV15. Codebook-correct (FKL15A+SDX, integer64).
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## Run from the analysis/ folder (the one that holds R/ and data/): Sys.setenv(PGPASSWORD = "<ask the data steward>") in the console, then source("R/sql_engine/engine_uti.R")
OUT <- normalizePath(getwd())
stopifnot(dir.exists(file.path(OUT, "R", "sql_engine")))
dir.create(file.path(OUT, "outputs"), showWarnings = FALSE)
LOG <- file.path(OUT, "outputs", "engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments ---------------------------------------------------------
## UTI active set: N10 (pielonefritis akut), N11 (pielonefritis kronik),
## N12 (nefritis tubulointerstisial tak spesifik akut/kronik), N13 (uropati
## obstruktif/refluks), N30 (sistitis), N39 (gangguan lain saluran kemih,
## termasuk N39.0 ISK lokasi tak ditentukan). 3-char primary, 4-char prefix SDX.
RX <- "^(N1[0123]|N3[09])"
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '%s' THEN upper(left(trim(%s),3)) END", col, RX, col)
UTI_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from '(N1[0123]|N3[09])'))",
                        nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'))
UTI_DX_BOOL  <- sprintf("(upper(\"FKL15A\") ~ '%1$s' OR upper(\"FKL16\") ~ '%1$s' OR upper(\"FKL17A\") ~ '%1$s' OR upper(\"FKL18\") ~ '%1$s' OR upper(\"SDX\") ~ '(^|[^A-Z])(N1[0123]|N3[09])')", RX)

## clinical subgroup (severity rank: pyelonephritis upper-tract > cystitis > non-specific)
## rank 1 = pielonefritis/upper (N10/N11/N12/N13), 2 = sistitis (N30), 3 = ISK non-spesifik (N39)
grank <- function(code) sprintf("CASE WHEN %1$s ~ '^N1[0123]' THEN 1 WHEN %1$s='N30' THEN 2 WHEN %1$s='N39' THEN 3 ELSE 9 END", code)
RANK_LAB <- c("Pielonefritis / ISK atas (N10-N13)","Sistitis / ISK bawah (N30)","ISK tak spesifik (N39)","Lainnya")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=3, RANK_LAB[r], "Lainnya")

## detailed 4-char (from SDX where present, else FKL16) for the dx-name table
DX4 <- "COALESCE(NULLIF(substring(upper(\"SDX\") from '(N1[0123][0-9]?|N3[09][0-9]?)'),''), upper(left(trim(\"FKL16\"),4)))"

## "strict" UTI encounter (admitted/seen FOR a UTI) for LOS/CFR/quality
UTI_STRICT <- UTI_DX_BOOL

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
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## dx-code -> name dictionary (ICD-10) for dx tables
icd_name <- tibble::tribble(~code4,~name_id,
 "N10","Pielonefritis akut",
 "N11","Pielonefritis kronik (nefritis tubulointerstisial)",
 "N12","Nefritis tubulointerstisial, tak spesifik akut/kronik",
 "N13","Uropati obstruktif dan refluks",
 "N130","Hidronefrosis dengan obstruksi ureteropelvic",
 "N131","Hidronefrosis dengan striktur ureter",
 "N132","Hidronefrosis dengan obstruksi batu ginjal & ureter",
 "N133","Hidronefrosis lain dan tak spesifik",
 "N135","Kinking & striktur ureter tanpa hidronefrosis",
 "N136","Pionefrosis",
 "N30","Sistitis",
 "N300","Sistitis akut",
 "N301","Sistitis interstisial (kronik)",
 "N302","Sistitis kronik lain",
 "N308","Sistitis lain",
 "N309","Sistitis, tak spesifik",
 "N39","Gangguan lain sistem saluran kemih",
 "N390","Infeksi saluran kemih, lokasi tak ditentukan",
 "N398","Gangguan saluran kemih lain yang ditentukan",
 "N399","Gangguan sistem saluran kemih, tak spesifik")

## ===========================================================================
## Define case pids: scan reguler.fkrtl, materialize the UTI visit universe.
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS utipid")
ex(sprintf("CREATE TEMP TABLE utipid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", UTI_DX_BOOL))
ex("CREATE INDEX ON utipid(pid)"); ex("ANALYZE utipid")
ncase <- as.numeric(q("SELECT count(*) n FROM utipid")$n); lg("FKRTL case pids:", ncase)

## materialize all FKRTL claims of case pids (fast per-patient pillars)
lg("materialize utirtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS utirtl")
ex("CREATE TEMP TABLE utirtl AS SELECT f.* FROM reguler.fkrtl f JOIN utipid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON utirtl((\"PSTV01\"::bigint))"); ex("ANALYZE utirtl")

## discover FKTP partitions for reguler (7)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP UTI case rows (FKP15 dx) for ALL members (FKTP is the prevention front line)
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, upper(left(trim(\"FKP15\"),4)) code4, 'FKTP: layanan primer' vtype,
    true uti_strict, NULL::text dx4lab
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '%s'", fktp_tabs, RX), collapse="\n  UNION ALL\n  ")

## visit typology
VTYPE <- sprintf("CASE
   WHEN \"FKL10\"=2 AND %s THEN 'Rawat inap karena ISK/pielonefritis'
   WHEN %s THEN 'Rawat jalan ISK (FKRTL)'
   ELSE 'Kontak FKRTL lain (peserta ISK)' END", UTI_DX_BOOL, UTI_DX_BOOL)

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s code, %s code4, %s vtype, %s uti_strict, NULL::text dx4lab
  FROM utirtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  UTI_DX_FKRTL, DX4, VTYPE, UTI_STRICT, UTI_DX_BOOL, fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", as.numeric(nmh$n), " distinct pid:", as.numeric(nmh$p))   # edition 3: integer64 printed as 8.85e-319 in the log
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien ISK = >=1 klaim ICD-10 N10-N13 (pielonefritis/ISK atas), N30 (sistitis), atau N39 (ISK tak spesifik / N39.0) di FKL15A/FKL16/FKL17A/FKL18/SDX (FKRTL) atau FKP15 (FKTP).",
  cost_def="Biaya = FKL48 (biaya verifikasi / verified-paid), tertimbang PSTV15. Lingkup biaya penyakit = klaim FKRTL ber-kode ISK (FKL15A/SDX) agar konsisten dengan sisi suplai.",
  acsc_note="ISK = Ambulatory Care Sensitive Condition (ACSC): rawat inap pielonefritis sebagian dapat dicegah oleh antibiotik dini & rujukan tepat di layanan primer.",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) uti_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE grank=1) pyelo_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE lvl='fkrtl_inp' AND uti_strict) inp_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_uti_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "uti_strict AND src='FKRTL' AND code IS NOT NULL"))

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  count(*) FILTER (WHERE lvl='fkrtl_inp' AND uti_strict) n_uti_inp,
  bool_or(grank=1) any_pyelo,
  sum(cost) total_cost, sum(cost) FILTER (WHERE lvl='fkrtl_inp' AND uti_strict) inp_cost,
  min(grank) primary_rank
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
pt <- pt |> mutate(any_pyelo=coalesce(any_pyelo, FALSE),
  n_uti_inp=coalesce(n_uti_inp,0L))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,4,17,44,64,Inf),labels=c("0-4","5-17","18-44","45-64",">=65")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_uti_inp>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
lg("A prev/inc/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM mh GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## pyelonephritis (inpatient escalation) prevalent per year - the ACSC headline
A$pyelo_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE grank=1 GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$inp_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE lvl='fkrtl_inp' AND uti_strict GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$inp_episode_year <- q("SELECT yr, count(*) raw_adm, round(sum(w)) wt_adm
  FROM mh WHERE lvl='fkrtl_inp' AND uti_strict GROUP BY yr ORDER BY yr")
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))

## dx subgroup distribution (clinical groups)
A$dx_group <- q("WITH p AS (SELECT pid, max(w) w, min(grank) grank FROM mh GROUP BY pid)
  SELECT grank, count(*) raw_pts, round(sum(w)) wt_pts FROM p GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB), pct=round(100*raw_pts/sum(raw_pts),1))
## detailed 4-char dx (claim-level, FKRTL strict)
A$dx4 <- q(sprintf("SELECT code4, count(*) raw_claims, round(sum(w)) wt_claims FROM mh
  WHERE src='FKRTL' AND uti_strict AND code4 IS NOT NULL AND code4 ~ '%s' GROUP BY code4 ORDER BY wt_claims DESC LIMIT 20", RX))
A$dx4 <- A$dx4 |> left_join(icd_name, by=c("code4")) |>
  mutate(name_id=coalesce(name_id, "Lainnya"), pct=round(100*raw_claims/sum(raw_claims),1))

## ---- AGE x SEX equity gradient (the headline equity story) ------------------
lg("age x sex equity")
A$age_sex <- pt |> filter(!is.na(age_kat), sex %in% c(1,2)) |>
  count(age_kat, sex_lab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(age_kat), sex %in% c(1,2)), age_kat, sex_lab, name="raw_pts"),
            by=c("age_kat","sex_lab"))
A$sex_dist <- pt |> filter(sex %in% c(1,2)) |> count(sex_lab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,sex %in% c(1,2)),sex_lab,name="raw_pts"),by="sex_lab") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(age_kat)),age_kat,name="raw_pts"),by="age_kat") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))

## ---- PILLAR B: FKTP (prevention front line) --------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))
## ACSC core: of patients hospitalised for pyelonephritis/UTI, how many had a PRIOR FKTP contact?
A$fktp_before_inp <- q("WITH inp AS (SELECT pid, min(d) FILTER (WHERE lvl='fkrtl_inp' AND uti_strict) inp1 FROM mh GROUP BY pid),
   fk AS (SELECT pid, min(d) FILTER (WHERE src='FKTP') fk1 FROM mh GROUP BY pid)
   SELECT count(*) n_inp_pts,
     count(*) FILTER (WHERE fk1 IS NOT NULL AND fk1<=inp1) n_with_prior_fktp,
     count(*) FILTER (WHERE fk1 IS NULL OR fk1>inp1) n_no_prior_fktp
   FROM inp LEFT JOIN fk USING(pid) WHERE inp1 IS NOT NULL")

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND uti_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND uti_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' AND uti_strict GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' AND uti_strict GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' AND uti_strict GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/pmax(tot_fkrtl,1),1))
## recurrence: patients with >=2 distinct UTI episodes (>30 days apart)
A$recurrence <- q("WITH e AS (SELECT pid, d, d - lag(d) OVER (PARTITION BY pid ORDER BY d) gap
     FROM mh WHERE uti_strict AND d IS NOT NULL),
   ep AS (SELECT pid, 1 + count(*) FILTER (WHERE gap>30) nep FROM e GROUP BY pid)
   SELECT CASE WHEN nep=1 THEN '1 episode' WHEN nep=2 THEN '2 episode' WHEN nep BETWEEN 3 AND 4 THEN '3-4 episode'
     ELSE '5+ episode (rekuren berat)' END band, count(*) n_pts FROM ep GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q(sprintf("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM utirtl WHERE year BETWEEN 2015 AND 2024 AND %s GROUP BY yr ORDER BY yr", UTI_DX_BOOL))
A$referrer_type <- q(sprintf("SELECT \"FKL28\"::int code, count(*) raw FROM utirtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND %s AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC", UTI_DX_BOOL)) |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q(sprintf("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM utirtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND %s AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98", UTI_DX_BOOL))

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=50")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 AND uti_strict GROUP BY yr ORDER BY yr")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
## mortality among pyelonephritis vs lower-tract
A$mort_by_grp <- pt |> mutate(grp2=ifelse(any_pyelo,"Pielonefritis / ISK atas","ISK bawah / tak spesifik")) |>
  group_by(grp2) |> summarise(n_pts=n(), wt_pts=round(sum(w)),
    deaths=sum(!is.na(dyear)), wt_deaths=round(sum(w[!is.na(dyear)])),
    mort_pct=round(100*mean(!is.na(dyear)),1), .groups="drop")
## in-hospital CFR (inpatient UTI)
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND uti_strict")
A$cfr_by_grp <- q("SELECT grank, count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct
  FROM mh WHERE lvl='fkrtl_inp' AND uti_strict GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$cfr_by_age <- q("SELECT CASE WHEN (yr-EXTRACT(YEAR FROM birth))<18 THEN '<18'
    WHEN (yr-EXTRACT(YEAR FROM birth))<45 THEN '18-44' WHEN (yr-EXTRACT(YEAR FROM birth))<65 THEN '45-64'
    ELSE '>=65' END age_kat, count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
    round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct
  FROM mh WHERE lvl='fkrtl_inp' AND uti_strict AND birth IS NOT NULL GROUP BY 1 ORDER BY 1")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
N_UTI <- ncase                       # edition 3: the claims scanned below belong to the FKRTL case patients (FKL15A and SDX are hospital fields)
A$n_uti_pts <- nrow(pt)              # analytic cohort, FKTP and/or FKRTL (the denominator of every other pillar)
A$n_uti_hosp_pts <- N_UTI            # patients with a hospital UTI diagnosis: the denominator of the co-condition shares
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s dm, %s ht, %s ckd, %s stone, %s bph, %s preg, %s anemia, %s sepsis
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM utirtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('E1[0-4]'),cmd('I1[0-5]'),cmd('N1[789]'),cmd('N2[012]'),cmd('N40'),cmd('O'),cmd('D6[0-4]'),cmd('(A41|A40|R65)'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, dm="Diabetes (E10-14)", ht="Hipertensi (I10-15)",
    ckd="Penyakit Ginjal Kronik (N17-19)", stone="Batu saluran kemih (N20-22)",
    bph="Pembesaran prostat / BPH (N40)", preg="Kehamilan terkait (O)",
    anemia="Anemia (D60-64)", sepsis="Sepsis (A40/A41/R65)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_UTI,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
## edition 3: a missing diagnosis field is not a diagnosis. In SQL, NULL OR NULL is NULL, so the old sum of five max() terms was NULL for
## every patient with no matching code and fell into the "3+" row. Each term is now COALESCEd to 0 and uses the same upper-case match as
## the shares above.
cflag <- function(rx) sprintf("COALESCE(max((COALESCE(upper(f.\"FKL15A\") ~ '^%1$s', false) OR COALESCE(upper(f.\"SDX\") ~ '(^|[^A-Z])%1$s', false))::int), 0)", rx)
A$comorbid_count <- q(sprintf("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid, %s ncc
  FROM utirtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1",
  paste(c(cflag('E1[0-4]'), cflag('I1[0-5]'), cflag('N1[789]'), cflag('N2[012]'), cflag('N40')), collapse = " + "))) |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics (FKL48) -------------------------------------------
lg("H economics")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND uti_strict AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
## inpatient pyelonephritis cost (the avoidable-escalation cost) vs outpatient
A$cost_setting <- q("SELECT CASE WHEN lvl='fkrtl_inp' AND grank=1 THEN 'Rawat inap pielonefritis (N10-13)'
   WHEN lvl='fkrtl_inp' THEN 'Rawat inap ISK lain (N30/N39)'
   ELSE 'Rawat jalan ISK' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND uti_strict AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cost_by_grp <- q("SELECT grank, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr,
   round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
   FROM mh WHERE src='FKRTL' AND uti_strict AND cost IS NOT NULL GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND uti_strict AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## avg inpatient cost per admission by hospital class
A$cost_per_adm <- q("SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D' ELSE 'RS Khusus/Lain' END kelas_rs,
   count(*) n_adm, round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
   FROM mh WHERE lvl='fkrtl_inp' AND uti_strict AND cost IS NOT NULL GROUP BY 1 ORDER BY n_adm DESC")
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,2)
A$inp_cost_total_bil <- round(sum(pt$inp_cost*pt$w,na.rm=TRUE)/1e9,2)
## latest-year (2024) inpatient pyelonephritis cost
A$cost_2024 <- q("SELECT
   round(sum(cost*w) FILTER(WHERE lvl='fkrtl_inp')/1e9,2) inp_bil,
   round(sum(cost*w)/1e9,2) all_bil,
   round(avg(cost) FILTER(WHERE lvl='fkrtl_inp')) mean_inp_cost
   FROM mh WHERE src='FKRTL' AND uti_strict AND cost IS NOT NULL AND yr=2024")

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<5 THEN '0-4' WHEN age<18 THEN '5-17' WHEN age<45 THEN '18-44' WHEN age<65 THEN '45-64' ELSE '>=65' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$genpop_sex  <- q("SELECT sex, count(*) raw, round(sum(w)) wt FROM genm WHERE sex IN (1,2) GROUP BY sex")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, uti_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(uti_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
uti_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="uti_wt")
A$ses_gradient <- uti_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(uti_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
## sex served-rate (the headline female-predominance equity gradient)
uti_sex <- pt |> filter(sex %in% 1:2) |> count(sex, wt=w, name="uti_wt")
A$ses_gradient_sex <- uti_sex |> left_join(A$genpop_sex |> select(sex, genpop_wt=wt), by="sex") |>
  mutate(sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan"),
         rate_per1000=round(uti_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(uti_wt=sum(uti_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(uti_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))

## ---- save A$pt LAST --------------------------------------------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"uti_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient); print(A$dx_group)
cat("inpatient pyelonephritis prevalent 2024:\n"); print(A$pyelo_year[A$pyelo_year$yr==2024,])
cat("inpatient UTI admissions/yr:\n"); print(A$inp_episode_year)
cat("total UTI cost (miliar FKL48):", A$cost_total_bil, " inpatient (miliar):", A$inp_cost_total_bil, "\n")
print(A$cost_2024); print(A$ses_gradient_sex); print(A$fktp_before_inp)
cat("DONE\n")
