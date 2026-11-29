## ==========================================================================
## INF-H-02  UTI and pyelonephritis in JKN: DATABASE STEP (one SELECT, one row per hospital patient, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME). The report does NOT need it:
## it renders from the frozen bundle. What this step adds is the per-patient condition flags (diabetes, hypertension, CKD, stones,
## BPH, pregnancy, anaemia, sepsis) that the bundle lacks, so that Table G.2 (number of comorbidities per patient) can be built
## without the "3+" fault of the engine of 21 June 2026 (a missing diagnosis field was counted as a condition). As soon as
## data/extract/comorbid_flags.csv exists the report builds Table G.2 from it.
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults the database host, $BPJS_DB_PORT,
## $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass; this script never reads, prints
## or stores it. The only statement is a SELECT: nothing is written to the database.
##
## Which patients: schema reguler, table fkrtl, years 2015-2024; the patients with at least one FKRTL claim coded N10-N13, N30 or N39
## in FKL15A, FKL16, FKL17A, FKL18 or SDX (the engine's UTI_DX_BOOL). Which flags: the engine's pillar G, on the hospital
## diagnosis fields FKL15A and SDX of all FKRTL claims of those patients (upper-case match; SDX may hold several codes).
## Expected from the engine run of 21 June 2026: 55,661 patients; hypertension 16,258, stones 13,014, diabetes 9,058, anaemia 6,953,
## pregnancy-related 6,366, CKD 5,985, BPH 5,294, sepsis 1,506. The step stops if they differ (set ARC_ALLOW_DRIFT=1 to continue
## after a data refresh and report the new counts to the PI).
##
## Writes data/extract/comorbid_flags.csv with columns pid, dm, ht, ckd, stone, bph, preg, anemia, sepsis (0/1, no weights).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is ---------------------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!(dir.exists(file.path(d, "data")) && dir.exists(file.path(d, "R")))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of INF-H-02 (it holds data/ and R/).")
    d <- p
  }
  d
})
setwd(ROOT)
dir.create(file.path("data", "extract"), recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass ------------------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))

## UTI case definition, copied from R/sql_engine/engine_uti.R (RX and UTI_DX_BOOL)
RX <- "^(N1[0123]|N3[09])"
UTI_DX_BOOL <- sprintf("(upper(\"FKL15A\") ~ '%1$s' OR upper(\"FKL16\") ~ '%1$s' OR upper(\"FKL17A\") ~ '%1$s' OR upper(\"FKL18\") ~ '%1$s' OR upper(\"SDX\") ~ '(^|[^A-Z])(N1[0123]|N3[09])')", RX)
## a condition flag: 1 when FKL15A starts with the code or SDX holds it; a missing field is not a diagnosis (COALESCE to false)
flag <- function(rx) sprintf("COALESCE(max((COALESCE(dx ~ '^%1$s', false) OR COALESCE(sdx ~ '(^|[^A-Z])%1$s', false))::int), 0)::int", rx)

sql <- sprintf("WITH uti AS (
    SELECT DISTINCT (\"PSTV01\"::bigint)::text AS pid
    FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s),
  cl AS (
    SELECT (f.\"PSTV01\"::bigint)::text AS pid, upper(f.\"FKL15A\") AS dx, upper(f.\"SDX\") AS sdx
    FROM reguler.fkrtl f JOIN uti u ON (f.\"PSTV01\"::bigint)::text = u.pid
    WHERE f.year BETWEEN 2015 AND 2024)
  SELECT pid, %s AS dm, %s AS ht, %s AS ckd, %s AS stone, %s AS bph, %s AS preg, %s AS anemia, %s AS sepsis
  FROM cl GROUP BY pid ORDER BY pid", UTI_DX_BOOL,
  flag("E1[0-4]"), flag("I1[0-5]"), flag("N1[789]"), flag("N2[012]"), flag("N40"), flag("O"), flag("D6[0-4]"), flag("(A41|A40|R65)"))
fl <- dbGetQuery(con, sql)
dbDisconnect(con)

exp_n <- 55661
exp_c <- c(ht = 16258, stone = 13014, dm = 9058, anemia = 6953, preg = 6366, ckd = 5985, bph = 5294, sepsis = 1506)
got <- colSums(fl[, names(exp_c)])
message(sprintf("Hospital UTI patients: %s (engine run of 21 Jun 2026: %s)", format(nrow(fl), big.mark = ","), format(exp_n, big.mark = ",")))
message(paste(sprintf("%s %s (%s)", names(exp_c), got, exp_c), collapse = "; "))
if ((nrow(fl) != exp_n || any(got != exp_c)) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the engine run of 21 Jun 2026. Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")

write.csv(fl, file.path("data", "extract", "comorbid_flags.csv"), row.names = FALSE)
message("Done. Re-render analysis/report_uti_EN.qmd: Table G.2 is now built from the per-patient flags.")
