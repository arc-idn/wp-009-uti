# Step 9 of the paper. Every data table of the paper as a function t_<name>() that returns a pipe table (the chunks in sections/ only call it).
# Reads the list A (R/01_bundle.R) and the house helpers (R/05_house.R); a table whose numbers are not already in the file of a figure writes them
# to outputs/tables/ under the name of the exhibit of the earlier edition (data/exhibit_map.csv) before any formatting. Tables carry no cell colouring.

.pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")

# ---- cohort and diagnostic groups ---------------------------------------------------------------------------------------------
t_cohort <- function() {
  cf <- A$cohort_flow
  flow <- data.frame(
    Stage = c("Members of the regular sample (JKN members sampled)", "Members with at least one hospital (FKRTL) claim of any cause",
              "Patients with at least one UTI diagnosis (N10-N13, N30, N39) in a hospital claim",
              "Patients with at least one pyelonephritis or upper-tract diagnosis (N10-N13)", "Patients with at least one admission coded UTI",
              "Patients seen in primary care (FKTP) with a UTI diagnosis (FKP15)", "Analytic cohort: UTI patients in primary care, hospital care or both"),
    `Patients (sample)` = as.numeric(c(cf$member_cohort, cf$any_fkrtl_claim, cf$uti_dx_pts, cf$pyelo_pts, cf$inp_pts, cf$fktp_uti_pts, cf$analytic_cohort)),
    check.names = FALSE)
  ex_tab(flow, "L0_cohort_flow")
}
t_strata <- function() {
  sp <- A$strata_patient |> filter(grp != "Other") |>
    transmute(`Diagnostic Group` = as.character(grp), `Patients (sample)` = raw, `Patients (weighted)` = weighted, `% (weighted)` = pct_w)
  ex_tab(sp, "L0_strata", digits = c(`% (weighted)` = 1))
}
t_table1 <- function() {
  t1 <- A$table1 |> mutate(across(c(FKTP, FKRTL, Overall, GeneralPop), ~ ifelse(is.na(.x), 0, .x)))
  ex_tab(t1, "Table1_characteristics", labels = list(char = "Characteristic", level = "Group", FKTP = "FKTP, %", FKRTL = "FKRTL, %", Overall = "Overall, %", GeneralPop = "General population, %"),
         digits = c(FKTP = 1, FKRTL = 1, Overall = 1, GeneralPop = 1))
}
t_table1_n <- function() {
  addXL("Table1_n", A$table1_n)                       # the file keeps the engine column names, as in the earlier edition
  ex_tab(A$table1_n |> transmute(Column = kolom, `Patients (weighted)` = wt, `Patients (sample)` = raw))
}
t_fktp_before <- function() {
  fb <- A$fktp_before_inp
  pp <- round(100 * fb$n_with_prior_fktp / fb$n_inp_pts, 1); pn <- round(100 * fb$n_no_prior_fktp / fb$n_inp_pts, 1)
  fbt <- data.frame(Category = c("UTI admission with prior FKTP UTI contact", "UTI admission without prior FKTP UTI contact", "Total UTI inpatients"),
                    `Patients (sample)` = as.numeric(c(fb$n_with_prior_fktp, fb$n_no_prior_fktp, fb$n_inp_pts)), `%` = c(pp, pn, 100), check.names = FALSE)
  ex_tab(fbt, "B_fktp_before_inp", digits = c(`%` = 1))
}

# ---- companion tables of the figures (numbers already in the files of the figures) ----------------------------------------------
t_prev_total <- function() ex_tab(A$prev_year_total |> transmute(Year = yr, `Patients (sample)` = raw_pts, `Patients (weighted)` = wt_pts))
t_prev_grp <- function() ex_tab(A$prev_year |> filter(grp != "Other") |> transmute(Year = yr, Group = as.character(grp), `Patients (sample)` = raw_pts, `Patients (weighted)` = wt_pts))
t_prev_rate <- function() {
  d <- A$prev_year_total |> left_join(denom, by = "yr") |> mutate(rate = round(wt_pts / jkn * 1e5))
  ex_tab(d |> transmute(Year = yr, `Patients (weighted)` = wt_pts, `JKN members` = jkn, `Rate per 100k` = rate))
}
t_inp_pts <- function() ex_tab(A$inp_year |> transmute(Year = yr, `Patients (sample)` = raw_pts, `Patients (weighted)` = wt_pts))
t_inp_adm <- function() ex_tab(A$inp_episode_year |> transmute(Year = yr, `Admissions (sample)` = raw_adm, `Admissions (weighted)` = wt_adm))
t_dx4 <- function() {
  d <- A$dx4 |> filter(!is.na(code4)) |> head(15) |>
    transmute(`ICD-10 code` = code4, `Diagnosis name` = name_id, `Claims (sample)` = raw_claims, `Claims (weighted)` = wt_claims, `% claims` = pct)
  ex_tab(d, "A_dx4", digits = c(`% claims` = 1))
}
t_agesex <- function() ex_tab(A$age_sex |> filter(sex_lab %in% c("Male", "Female")) |>
  transmute(Age = as.character(age_kat), `Sex` = sex_lab, `Patients (sample)` = raw_pts, `Patients (weighted)` = wt_pts))
t_geo_prov <- function() ex_tab(A$geo_prov |> filter(prov_name != "Unknown") |> head(20) |>
  transmute(Province = prov_name, Island = island, `Patients (sample)` = raw_pts, `Patients (weighted)` = wt_pts, `%` = pct), digits = c(`%` = 1))
t_los_grp <- function() ex_tab(A$los |> filter(grp != "Other", n_inp > 0) |>
  transmute(Group = as.character(grp), `Inpatient episodes (sample)` = n_inp, `Mean stay, days` = mean_los, `Median stay, days` = median_los, Q1 = q1, Q3 = q3),
  digits = c(`Mean stay, days` = 1, `Median stay, days` = 1, Q1 = 1, Q3 = 1))
t_gate <- function() ex_tab(A$ref_gate_setting |> filter(!is.na(pct_gate)) |>
  transmute(Year = yr, Setting = recode(lvl, out = "Outpatient", inp = "Inpatient"), `Episodes (sample)` = n, `With FKP02` = n_gate, `% with referral` = pct_gate),
  digits = c(`% with referral` = 1))
t_deserts <- function() ex_tab(A$service_deserts |> filter(!is.na(prov_name) & !is.na(per_1000) & per_1000 > 0) |> arrange(per_1000) |> head(12) |>
  transmute(Province = prov_name, Island = island, `Served (weighted)` = served_wt, `JKN members (weighted)` = member_wt, `Per 1,000` = per_1000, `Ratio to the best province` = ratio_vs_best),
  digits = c(`Per 1,000` = 1, `Ratio to the best province` = 1))
t_comorbid <- function() ex_tab(A$comorbid |> transmute(Comorbidity = komorbid, `Patients (sample)` = n_pts, `% of patients with a hospital claim` = pct),
  digits = c(`% of patients with a hospital claim` = 1))
t_comorbid_count <- function() ex_tab(A$comorbid_count |> transmute(`Number of comorbidities` = n_komorbid, `Patients (sample)` = n_pts, `% of patients with a hospital claim` = pct),
  digits = c(`% of patients with a hospital claim` = 1))
t_cost_year <- function() ex_tab(A$cost_year |> transmute(Year = yr, `National projection (billion Rp)` = total_bil_idr, `Raw in-sample (billion Rp)` = cost_bil_insample, `Mean per claim (Rp)` = mean_cost, `Median (Rp)` = median_cost),
  digits = c(`National projection (billion Rp)` = 1, `Raw in-sample (billion Rp)` = 1))
t_cbg <- function() ex_tab(A$cbg_top |> head(12) |> transmute(`INA-CBG` = stringr::str_trunc(cbg, 55), `Claims (sample)` = n_claims, `Total (billion Rp)` = total_bil_idr, `Mean per claim (Rp)` = mean_cost),
  digits = c(`Total (billion Rp)` = 2))
t_unit <- function() ex_tab(A$unit_cost_grp |> filter(grp != "Other") |>
  transmute(Group = as.character(grp), Setting = setting, `Claims (sample)` = n_claims, `Mean (Rp)` = mean_cost, `Median (Rp)` = median_cost, `P90 (Rp)` = p90_cost))
t_prov_rate <- function() ex_tab(A$served_rate_prov |> head(25) |> transmute(Province = prov_name, Island = island, `UTI patients (weighted)` = uti_wt, `Rate per 100k` = rate_per100k))
t_sex_rate <- function() ex_tab(A$ses_gradient_sex |> transmute(`Sex` = sex_lab, `UTI patients (weighted)` = uti_wt, `Members (weighted)` = genpop_wt, `Rate per 1,000` = rate_per1000),
  digits = c(`Rate per 1,000` = 2))
t_ses <- function() ex_tab(A$ses_gradient_test$table |> transmute(Segment = seg, `Sample` = n, `% ever inpatient` = pct_pos), digits = c(`% ever inpatient` = 1))
t_ci <- function() ex_tab(ci_data() |> rename(`Outcome measure` = Measure, `Concentration index` = CI), digits = c(`Concentration index` = 3))
t_agestd <- function() ex_tab(A$age_std_seg |> filter(!is.na(std_ratio), group != "Missing") |>
  transmute(Segment = group, `Patients (weighted)` = crude_n, `Age-std ratio` = std_ratio), digits = c(`Age-std ratio` = 3))

# ---- validator and revision tables -----------------------------------------------------------------------------------------------
t_validator <- function() {
  qv <- A$validator
  qv <- qv |> transmute(Check = check, Observed = observed, Expected = expected, Status = status)
  addXL("Q_validator", qv)
  # in the paper the check on the characteristics names the table that holds them
  qv$Check <- sub("the table of patient characteristics", "@tbl-table1", qv$Check, fixed = TRUE)
  ex_tab(qv, NULL, digits = c(Observed = 2, Expected = 2))
}
t_comorbid_rev <- function() {
  old <- c("Hypertension (I10-15)" = 17.5, "Urinary tract stones (N20-22)" = 14.0, "Diabetes (E10-14)" = 9.8, "Anaemia (D60-64)" = 7.5,
           "Pregnancy-related (O)" = 6.9, "Chronic kidney disease (N17-19)" = 6.5, "Prostatic enlargement / BPH (N40)" = 5.7, "Sepsis (A40/A41/R65)" = 1.6)
  stopifnot(all(abs(old - A$comorbid$pct_old[match(names(old), A$comorbid$komorbid)]) < 1e-9))
  rv <- data.frame(Measure = paste0("Share of patients with ", tolower(substr(names(old), 1, 1)), substring(names(old), 2), " (%)"),
                   `Edition 2` = sprintf("%.1f", old), `Edition 3` = sprintf("%.1f", A$comorbid$pct[match(names(old), A$comorbid$komorbid)]), check.names = FALSE)
  rv <- rbind(rv, data.frame(Measure = "Denominator of the shares (patients)", `Edition 2` = fmt(N_COHORT), `Edition 3` = fmt(N_HOSP), check.names = FALSE))
  addXL("R1_comorbid_shares_revision", rv)
  knitr::kable(rv, format = "pipe", align = c("l", "r", "r"), row.names = FALSE)
}
