## ==========================================================================
## INF-H-02  Objects the 3 July 2026 edition printed that the bundle on disk (21 June 2026, 64 objects) does not hold.
##
## The published edition was rendered from a later bundle that was not kept. Ten of its objects are missing; this script makes
## them again so that the report prints every exhibit of the published edition:
##   * rebuilt from the bundle and checked against the published table (service deserts, SES gradient test, validator,
##     latest-year cost);
##   * frozen from the published tables, because the source rows or constants are not in this folder (raw in-sample spending per year, FKP02 gate by
##     setting, unit cost per claim, age-standardised ratio by segment: the SP2020 age weights are not in the folder;
##     the three concentration indices: the published values are kept and the locked-method comparison is a note for the PI).
## Reads : A and pt (R/01_bundle.R, labels already in English), data/frozen/published_2026-07-03/*.csv
## Makes : A$cost_year$cost_bil_insample, A$cost_latest, A$ref_gate_setting, A$service_deserts, A$unit_cost_grp, A$ses_gradient_test, A$ci_visits, A$ci_inp,
##         A$ci_pyelo, A$age_std_seg, A$validator.  The validator row on the comorbidity denominator is new in edition 3.
## ==========================================================================
PUB <- file.path("data", "frozen", "published_2026-07-03")
rd <- function(f) read.csv(file.path(PUB, f), check.names = FALSE, stringsAsFactors = FALSE)

## ---- latest-year cost (rebuilt: the last row of the cost-per-year table) ---------------------------------------------------
cy <- A$cost_year
if (!"cost_bil_insample" %in% names(cy)) {          # raw in-sample spending (billion Rp): the later bundle carried it as a column; frozen from Table H.1 (one decimal)
  ins <- rd("H1_cost_insample.csv"); cy$cost_bil_insample <- ins$cost_bil_insample[match(cy$yr, ins$yr)]; A$cost_year <- cy
  stopifnot(all(abs(cy$cost_bil_insample - cy$n_claims * cy$mean_cost / 1e9) < 0.06))   # equals claims x mean cost per claim to rounding
}
A$cost_latest <- list(year = max(cy$yr), bil_proj = cy$total_bil_idr[cy$yr == max(cy$yr)])

## ---- frozen from the published tables --------------------------------------------------------------------------------------
g <- rd("D4_ref_gate_setting.csv")              # Table D.4: FKRTL episodes with an FKP02 referral link, by year and setting
A$ref_gate_setting <- data.frame(yr = g$yr, lvl = g$lvl, n = g$n, n_gate = g$n_gate, pct_gate = g$pct_gate)
A$unit_cost_grp <- rd("H3_unit_cost_grp.csv")   # Table H.3: unit cost per claim by group and setting (FKL48)
A$age_std_seg <- rd("I5_age_std_seg.csv")       # Table I.5: age-standardised ratio by segment (SP2020 weights not in the folder)
ci <- rd("I4_ci_published.csv")                 # Table I.4: concentration indices as printed (three decimals)
A$ci_visits <- list(CI = ci[[2]][1]); A$ci_inp <- list(CI = ci[[2]][2]); A$ci_pyelo <- list(CI = ci[[2]][3])

## ---- rebuilt from the bundle -----------------------------------------------------------------------------------------------
## Service deserts: served UTI patients per 1,000 JKN members of the province; ratio to the best province; bottom quartile flagged.
sd <- A$served_rate_prov[!grepl("diketahui|unknown", A$served_rate_prov$prov_name, ignore.case = TRUE), ]
sd$served_wt <- sd$uti_wt; sd$member_wt <- sd$genpop_wt
sd$per_1000 <- sd$uti_wt / sd$genpop_wt * 1000
sd$ratio_vs_best <- max(sd$per_1000) / sd$per_1000
sd$desert <- sd$per_1000 <= quantile(sd$per_1000, 0.25)
A$service_deserts <- sd[, c("prov_name", "island", "served_wt", "member_wt", "per_1000", "ratio_vs_best", "desert")]

## SES gradient: patients ever admitted, by JKN segment (weighted share), and the unweighted chi-square of segment x ever-inpatient.
seg5 <- c("Bukan Pekerja", "PBI APBD", "PBI APBN", "PBPU (Mandiri)", "PPU")      # canonical segment labels; "Missing" is not a segment
p5 <- pt[pt$seg_lab %in% seg5, ]
tab5 <- table(factor(p5$seg_lab, levels = seg5), p5$any_inp)
ct <- suppressWarnings(chisq.test(tab5, correct = FALSE))
sgt <- do.call(rbind, lapply(seg5, function(s) { d <- p5[p5$seg_lab == s, ]
  data.frame(seg = en_segmen(s), n = nrow(d), pct_pos = round(100 * sum(d$w * d$any_inp) / sum(d$w), 1)) }))
A$ses_gradient_test <- list(table = sgt, chisq = as.numeric(ct$statistic), df = as.numeric(ct$parameter), p_value = ct$p.value,
                            cramers_v = sqrt(as.numeric(ct$statistic) / sum(tab5)))

## Numerical consistency validator (arithmetic checks over the bundle).
strata_raw_sum <- sum(A$strata_patient$raw); cohort_n <- A$cohort_flow$analytic_cohort
wge <- as.integer(all(A$strata_patient$weighted >= A$strata_patient$raw))
t1o <- A$table1; t1o$Overall <- suppressWarnings(as.numeric(t1o$Overall))
t1_min <- min(tapply(t1o$Overall, t1o$char, sum, na.rm = TRUE))
inp_pts <- sum(pt$any_inp)
pareto_ok <- as.integer(all(A$pareto$spend_share >= 0 & A$pareto$spend_share <= 100) && all(diff(A$pareto$spend_share) >= 0))
dxg_sum <- sum(A$strata_patient$pct_w)
femr <- A$ses_gradient_sex$rate_per1000[A$ses_gradient_sex$sex_lab == "Female"]
malr <- A$ses_gradient_sex$rate_per1000[A$ses_gradient_sex$sex_lab == "Male"]
cfr <- A$cfr_inp$cfr_pct
n_hosp <- sum(pt$any_fkrtl); n_hosp_used <- as.numeric(A$cohort_flow$uti_dx_pts)   # patients with a hospital claim, two ways
A$validator <- data.frame(
  check = c("Patients by stratum add up to the cohort", "Weighted counts are at least the sample counts",
            "Percentages of each characteristic in the table of patient characteristics add up to about 100",
            "The analytic cohort is at least the number of inpatient patients",
            "Cumulative shares of spending lie between 0 and 100 and never fall", "Percentages of the diagnostic groups add up to about 100",
            "The rate for women is higher than the rate for men, the expected direction for urinary tract infection",
            "The in-hospital case fatality in per cent lies between 0 and 100",
            "The denominator of the shares of coexisting conditions equals the patients with a hospital claim"),
  observed = c(as.character(strata_raw_sum), as.character(wge), sprintf("%.0f", t1_min), as.character(cohort_n),
               as.character(pareto_ok), sprintf("%.0f", dxg_sum), sprintf("%.1f", femr), sprintf("%.2f", cfr), as.character(n_hosp_used)),
  expected = c(as.character(cohort_n), "1", "100", as.character(inp_pts), "1", "100", sprintf("%.2f", malr), "100", as.character(n_hosp)),
  status = c(ifelse(strata_raw_sum == cohort_n, "OK", "FLAG"), ifelse(wge == 1, "OK", "FLAG"), ifelse(abs(t1_min - 100) < 1, "OK", "FLAG"),
             ifelse(cohort_n >= inp_pts, "OK", "FLAG"), ifelse(pareto_ok == 1, "OK", "FLAG"), ifelse(abs(dxg_sum - 100) < 1, "OK", "FLAG"),
             ifelse(femr > malr, "OK", "FLAG"), ifelse(cfr >= 0 && cfr <= 100, "OK", "FLAG"), ifelse(n_hosp_used == n_hosp, "OK", "FLAG")),
  stringsAsFactors = FALSE)
