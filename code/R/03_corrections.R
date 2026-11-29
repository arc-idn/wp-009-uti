## ==========================================================================
## INF-H-02  Edition 3 corrections: the co-condition shares (Table G.1) and the number of comorbidities per patient (Table G.2).
##
## The engine (R/sql_engine/engine_uti.R, pillar G) reads the hospital diagnosis fields FKL15A and SDX of the FKRTL claims of the
## cohort, so a patient with only primary-care (FKTP) contacts has nothing scanned. It nevertheless divided every count by all
## 92,764 patients of the analytic cohort (FKTP and/or FKRTL). The shares are now over the 55,661 patients with a hospital claim,
## the patients whose diagnoses were scanned. No patient count changes.
##
## The "number of comorbidities" table had a second fault: the five yes/no terms of the engine were added without handling a
## missing diagnosis field (NULL OR NULL stays NULL in SQL), and every patient whose sum was NULL fell into the "3+" row, so
## "3+" held patients with no recorded condition (8,423 patients, 15.1%; the five conditions total 49,609 patient-condition
## pairs, which cannot give 8,423 patients with three or more plus 22,511 with one or two). The frozen bundle cannot be repaired
## (it holds no per-patient condition flags), so the table is built from data/extract/comorbid_flags.csv, written by
## R/00_extract.R (one SELECT, run by an authorised person). Until that file exists the report prints a note instead of the table.
## Reads : A$comorbid, A$cohort_flow, pt (R/01_bundle.R); data/extract/comorbid_flags.csv when present.
## Makes : A$comorbid (shares over the hospital patients, pct_old = the printed edition 2 value), A$comorbid_count (or NULL),
##         N_HOSP, N_COHORT, HAVE_CC.
## ==========================================================================
N_COHORT <- as.numeric(A$n_uti_pts)                    # analytic cohort, FKTP and/or FKRTL (the old denominator)
N_HOSP <- as.numeric(A$cohort_flow$uti_dx_pts)         # patients with a hospital (FKRTL) UTI diagnosis, whose claims were scanned
stopifnot(N_HOSP == sum(pt$any_fkrtl))                 # the same patients counted two ways

co <- A$comorbid
co$pct_old <- co$pct
co$pct <- round(100 * co$n_pts / N_HOSP, 1)
A$comorbid <- co

CC_FILE <- file.path("data", "extract", "comorbid_flags.csv")
HAVE_CC <- file.exists(CC_FILE)
A$comorbid_count <- NULL
if (HAVE_CC) {
  fl <- read.csv(CC_FILE, stringsAsFactors = FALSE)       # one row per hospital patient: pid and 0/1 flags dm, ht, ckd, stone, bph, preg, anemia, sepsis
  ## the extract must reproduce the patient counts the engine printed (Table G.1), or the step stops
  eng <- setNames(c(co$n_pts[match("Hypertension (I10-15)", co$komorbid)], co$n_pts[match("Diabetes (E10-14)", co$komorbid)],
                    co$n_pts[match("Chronic kidney disease (N17-19)", co$komorbid)], co$n_pts[match("Urinary tract stones (N20-22)", co$komorbid)],
                    co$n_pts[match("Prostatic enlargement / BPH (N40)", co$komorbid)]), c("ht", "dm", "ckd", "stone", "bph"))
  got <- colSums(fl[, names(eng)])
  if (nrow(fl) != N_HOSP || any(got != eng[names(got)]))
    stop("data/extract/comorbid_flags.csv does not reproduce the engine counts (rows ", nrow(fl), " vs ", N_HOSP, "; flags ",
         paste(names(got), got, sep = "=", collapse = " "), "). Report this to the PI.")
  ncc <- fl$dm + fl$ht + fl$ckd + fl$stone + fl$bph
  cc <- table(factor(ifelse(ncc >= 3, "3+", as.character(ncc)), levels = c("0", "1", "2", "3+")))
  A$comorbid_count <- data.frame(n_komorbid = names(cc), n_pts = as.numeric(cc), pct = round(100 * as.numeric(cc) / sum(cc), 1))
}
