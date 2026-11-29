## ==========================================================================
## INF-H-02  UTI and pyelonephritis in JKN: read the aggregate bundle and prepare it for the report.
##
## Reads : uti_jkn_aggregates.rds  (analysis/ root; the 64-object bundle written by R/sql_engine/engine_uti.R on 21 June 2026.
##         It stays at this path because the INF flagship builders and paper-build read it from here.)
##         data/frozen/published_2026-07-03/*.csv  the exhibits of the 3 July 2026 edition whose source objects are not in the bundle.
## Makes : A   the bundle as a list of data frames, with
##                * every integer64 column (PostgreSQL bigint) turned into an ordinary number, so a count prints as the count;
##                * the Indonesian category labels of the engine shown in English (translation only, values unchanged);
##                * the objects the published edition used and the bundle lacks (R/02_rebuilt_objects.R);
##                * the edition 3 corrections (R/03_corrections.R).
##         pt  the patient-level table (92,764 patients) of the bundle.
## No analytic decision is taken here: the numbers are the engine's.
## ==========================================================================
suppressPackageStartupMessages(library(bit64))   # needed so that as.numeric() reads integer64 as a count

BUNDLE <- "uti_jkn_aggregates.rds"
if (!file.exists(BUNDLE)) stop("Missing ", BUNDLE, ": the aggregate bundle of the engine (see README.md).")
A <- readRDS(BUNDLE)
fix64 <- function(x) {                       # integer64 -> numeric, recursively (data frames and lists of them)
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(A)

## --- English display labels (translation only; recode factor levels for legends/tables; values unchanged) ---
en_grp <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Pielonefritis / ISK atas (N10-N13)"="Pyelonephritis / upper UTI (N10-N13)",
  "Sistitis / ISK bawah (N30)"="Cystitis / lower UTI (N30)",
  "ISK tak spesifik (N39)"="Unspecified UTI (N39)",
  "Lainnya"="Other") }
en_lvl <- function(x){ x <- as.character(x); dplyr::recode(x,
  "FKTP (Primer)"="FKTP (Primary care)",
  "FKRTL Rawat Jalan"="FKRTL Outpatient",
  "FKRTL Rawat Inap"="FKRTL Inpatient") }
en_sex <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Perempuan"="Female","Laki-laki"="Male") }
en_pbi <- function(x){ x <- as.character(x); dplyr::recode(x,
  "PBI (disubsidi)"="PBI (subsidised)","Non-PBI"="Non-PBI") }
en_mortgrp <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Pielonefritis / ISK atas"="Pyelonephritis / upper UTI",
  "ISK bawah / tak spesifik"="Lower / unspecified UTI") }
en_owner <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Swasta"="Private","Publik"="Public","Lainnya"="Other") }
en_perujuk <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Rumah Sakit"="Hospital","Puskesmas"="Puskesmas","Klinik Pratama"="Primary clinic",
  "Dokter Umum"="General practitioner","Klinik Utama"="Specialist clinic",
  "Apotik"="Pharmacy","Laboratorium"="Laboratory","Lainnya"="Other") }
en_grpc <- function(x){ x <- as.character(x); dplyr::recode(x,
  "FKRTL saja"="FKRTL only","FKTP saja"="FKTP only","FKTP + FKRTL"="FKTP + FKRTL","Lainnya"="Other") }
en_setting <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Rawat inap"="Inpatient","Rawat jalan"="Outpatient") }
en_kategori <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Rawat inap ISK lain (N30/N39)"="Inpatient other UTI (N30/N39)",
  "Rawat inap pielonefritis (N10-13)"="Inpatient pyelonephritis (N10-13)",
  "Rawat jalan ISK"="Outpatient UTI") }
en_kelas <- function(x){ x <- as.character(x); dplyr::recode(x,
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B",
  "RS Kelas C"="Hospital Class C","RS Kelas D"="Hospital Class D",
  "RS Khusus/Lain"="Special/Other hospital") }
en_band <- function(x){ x <- as.character(x); dplyr::recode(x,
  "1 episode"="1 episode","2 episode"="2 episodes","3-4 episode"="3-4 episodes",
  "5+ episode (rekuren berat)"="5+ episodes (severe recurrence)") }
en_comorbid <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Hipertensi (I10-15)"="Hypertension (I10-15)",
  "Batu saluran kemih (N20-22)"="Urinary tract stones (N20-22)",
  "Diabetes (E10-14)"="Diabetes (E10-14)",
  "Anemia (D60-64)"="Anaemia (D60-64)",
  "Kehamilan terkait (O)"="Pregnancy-related (O)",
  "Penyakit Ginjal Kronik (N17-19)"="Chronic kidney disease (N17-19)",
  "Pembesaran prostat / BPH (N40)"="Prostatic enlargement / BPH (N40)",
  "Sepsis (A40/A41/R65)"="Sepsis (A40/A41/R65)") }
en_segmen <- function(x){ x <- as.character(x); dplyr::recode(x,
  "PBPU (Mandiri)"="PBPU (informal self-paying)","PPU"="PPU (formal-sector employee)",
  "Bukan Pekerja"="Non-worker (BP)","PBI APBN"="PBI central-subsidised","PBI APBD"="PBI regional-subsidised") }
en_char <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age group","Segmentasi (Membership)"="Segment (Membership)",
  "Kelas Rawat"="Ward class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic group") }
en_level1 <- function(x){ x <- as.character(x); dplyr::recode(x,
  "Perempuan"="Female","Laki-laki"="Male",
  "Kelas III"="Class III","Kelas II"="Class II","Kelas I"="Class I",
  "Sumatera"="Sumatra","Bali-Nusra"="Bali-Nusra","Maluku-Papua"="Maluku-Papua",
  "PBPU (Mandiri)"="PBPU (informal self-paying)","PPU"="PPU (formal-sector employee)",
  "Bukan Pekerja"="Non-worker (BP)","PBI APBN"="PBI central-subsidised","PBI APBD"="PBI regional-subsidised",
  "Pielonefritis / ISK atas (N10-N13)"="Pyelonephritis / upper UTI (N10-N13)",
  "Sistitis / ISK bawah (N30)"="Cystitis / lower UTI (N30)",
  "ISK tak spesifik (N39)"="Unspecified UTI (N39)") }
en_ncomorbid <- function(x){ x <- as.character(x); dplyr::recode(x, "3+"="3+") }
## apply to each table that carries these factor columns
for(nm in names(A)){
  d <- A[[nm]]
  if(is.data.frame(d)){
    if("grp"       %in% names(d)) d$grp       <- factor(en_grp(d$grp))
    if("grpc"      %in% names(d)) d$grpc      <- en_grpc(d$grpc)
    if("level"     %in% names(d)) d$level     <- en_lvl(d$level)
    if("sex_lab"   %in% names(d)) d$sex_lab   <- en_sex(d$sex_lab)
    if("pbi"       %in% names(d)) d$pbi       <- en_pbi(d$pbi)
    if("grp2"      %in% names(d)) d$grp2      <- en_mortgrp(d$grp2)
    if("owner"     %in% names(d)) d$owner     <- en_owner(d$owner)
    if("perujuk"   %in% names(d)) d$perujuk   <- en_perujuk(d$perujuk)
    if("setting"   %in% names(d)) d$setting   <- en_setting(d$setting)
    if("kategori"  %in% names(d)) d$kategori  <- en_kategori(d$kategori)
    if("kelas_rs"  %in% names(d)) d$kelas_rs  <- en_kelas(d$kelas_rs)
    if("band"      %in% names(d)) d$band      <- factor(en_band(d$band), levels=en_band(c("1 episode","2 episode","3-4 episode","5+ episode (rekuren berat)")))
    if("komorbid"  %in% names(d)) d$komorbid  <- en_comorbid(d$komorbid)
    if("segmen"    %in% names(d)) d$segmen    <- en_segmen(d$segmen)
    if("seg"       %in% names(d)) d$seg       <- en_segmen(d$seg)
    if("group"     %in% names(d)) d$group     <- en_segmen(d$group)
    if("char"      %in% names(d)) d$char      <- en_char(d$char)
    if("level"     %in% names(d) && nm=="repr_index") d$level <- en_level1(d$level)
    A[[nm]] <- d
  }
}
## table1 carries char + level (both need translation); handle explicitly (level collides with en_lvl name)
if(is.data.frame(A$table1)){
  A$table1$char  <- en_char(A$table1$char)
  A$table1$level <- en_level1(A$table1$level)
}
if(is.data.frame(A$repr_index)){
  A$repr_index$char  <- en_char(A$repr_index$char)
  A$repr_index$level <- en_level1(A$repr_index$level)
}

## English display names of the 4-character diagnoses (Table A.6) and the INA-CBG groups (Table H.2, chart): the bundle carries them
## in Indonesian. One to one, translation only; names that are not shown are left as they are.
EN_DX <- c("Infeksi saluran kemih, lokasi tak ditentukan" = "Urinary tract infection, site not specified", "Lainnya" = "Other",
  "Hidronefrosis lain dan tak spesifik" = "Other and unspecified hydronephrosis", "Sistitis, tak spesifik" = "Cystitis, unspecified",
  "Hidronefrosis dengan obstruksi batu ginjal & ureter" = "Hydronephrosis with renal & ureteral calculus obstruction",
  "Gangguan sistem saluran kemih, tak spesifik" = "Disorder of urinary system, unspecified",
  "Gangguan lain sistem saluran kemih" = "Other disorders of urinary system",
  "Hidronefrosis dengan striktur ureter" = "Hydronephrosis with ureteral stricture", "Sistitis akut" = "Acute cystitis",
  "Pielonefritis akut" = "Acute pyelonephritis", "Sistitis" = "Cystitis",
  "Kinking & striktur ureter tanpa hidronefrosis" = "Kinking & stricture of ureter without hydronephrosis",
  "Hidronefrosis dengan obstruksi ureteropelvic" = "Hydronephrosis with ureteropelvic junction obstruction",
  "Sistitis lain" = "Other cystitis", "Gangguan saluran kemih lain yang ditentukan" = "Other specified disorders of urinary system")
EN_CBG <- c("PROSEDUR PADA URETRA DAN TRANSURETRA RINGAN" = "MINOR URETHRAL & TRANSURETHRAL PROCEDURES",
  "INFEKSI GINJAL DAN SALURAN URIN RINGAN" = "MINOR KIDNEY & URINARY TRACT INFECTIONS",
  "PROSEDUR SALURAN URIN ATAS RINGAN" = "MINOR UPPER URINARY TRACT PROCEDURES", "PROSEDUR DIALISIS" = "DIALYSIS PROCEDURES",
  "BATU URIN RINGAN" = "MINOR URINARY CALCULI", "PROSEDUR SALURAN URIN ATAS SEDANG" = "MODERATE UPPER URINARY TRACT PROCEDURES",
  "PENYAKIT KRONIS KECIL LAIN-LAIN" = "OTHER MINOR CHRONIC DISEASES",
  "INFEKSI GINJAL DAN SALURAN URIN SEDANG" = "MODERATE KIDNEY & URINARY TRACT INFECTIONS",
  "VENTILASI MEKANIKAL LONG TERM TANPA TRAKEOSTOMI BERAT" = "SEVERE LONG-TERM MECHANICAL VENTILATION WITHOUT TRACHEOSTOMY",
  "PENGANGKATAN PROSTAT MELALUI URETRA SEDANG" = "MODERATE TRANSURETHRAL PROSTATE REMOVAL",
  "PROSEDUR PADA URETRA DAN TRANSURETRA SEDANG" = "MODERATE URETHRAL & TRANSURETHRAL PROCEDURES",
  "PROSEDUR ULTRASOUND LAIN-LAIN" = "OTHER ULTRASOUND PROCEDURES")
tr1 <- function(x, map) { x <- as.character(x); hit <- x %in% names(map); x[hit] <- unname(map[x[hit]]); x }
A$dx4$name_id <- tr1(A$dx4$name_id, EN_DX)
## Edition 4: the names of the 4-character codes of Table A.6 are the official English names of the WHO ICD-10 (version 2019), read from the
## WHO classification browser on 19 November 2026. The bundle holds a name for some codes only; names that were missing ("Other") or left
## in Indonesian are replaced. A label change only: no count changes.
ICD_NAMES <- c(N390 = "Urinary tract infection, site not specified", N119 = "Chronic tubulo-interstitial nephritis, unspecified",
  N133 = "Other and unspecified hydronephrosis", N309 = "Cystitis, unspecified", N132 = "Hydronephrosis with renal and ureteral calculous obstruction",
  N399 = "Disorder of urinary system, unspecified", N39 = "Other disorders of urinary system (code N39 without a fourth character)",
  N131 = "Hydronephrosis with ureteral stricture, not elsewhere classified", N300 = "Acute cystitis", N10 = "Acute tubulo-interstitial nephritis, acute pyelonephritis (code N10)",
  N30 = "Cystitis (code N30 without a fourth character)", N135 = "Kinking and stricture of ureter without hydronephrosis",
  N130 = "Hydronephrosis with ureteropelvic junction obstruction", N394 = "Other specified urinary incontinence", N308 = "Other cystitis",
  N398 = "Other specified disorders of urinary system", N136 = "Pyonephrosis", N302 = "Other chronic cystitis",
  N12 = "Tubulo-interstitial nephritis, not specified as acute or chronic", N138 = "Other obstructive and reflux uropathy")
hit <- A$dx4$code4 %in% names(ICD_NAMES); A$dx4$name_id[hit] <- unname(ICD_NAMES[A$dx4$code4[hit]])
A$cbg_top$cbg <- tr1(A$cbg_top$cbg, EN_CBG)
## province and island names: the unknown category
for (nm in names(A)) { d <- A[[nm]]
  if (is.data.frame(d)) { for (cn in intersect(c("prov_name", "island"), names(d))) d[[cn]] <- tr1(d[[cn]], c("Tidak diketahui" = "Unknown")); A[[nm]] <- d } }

## ---- objects the published edition used and the bundle on disk lacks; then the edition 3 corrections --------------------------
pt <- A$pt
source("R/02_rebuilt_objects.R")
source("R/03_corrections.R")
