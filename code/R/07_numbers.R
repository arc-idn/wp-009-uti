# Step 7 of the paper. Registers every number quoted in the text, once, with its key: num(key, value, text). A key that is not registered stops the
# render. Numbers of the study are computed from the list A (R/01_bundle.R); numbers from outside the data carry their source on the same line.
# Reads A and pt (R/01_bundle.R) and the helpers of R/06_text_helpers.R; writes nothing (outputs/_numbers.csv is written at the end of the render).

# ---- small accessors -------------------------------------------------------------------------------------------------------
yv   <- function(df, y, col) df[[col]][df$yr == y]
nm   <- function(key, v, d = 0) num(key, v, f(v, d))                    # a number with d decimals
np   <- function(key, v, d = 1) num(key, v, pct(v, d))                  # a percentage (v in per cent)
invisible(NULL)

# ---- cohort ------------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
nm("n_members_s", cf$member_cohort); nm("n_hosp_any_s", cf$any_fkrtl_claim); nm("n_hosp_uti_s", cf$uti_dx_pts); nm("n_pyelo_s", cf$pyelo_pts)
nm("n_inp_pts_s", cf$inp_pts); nm("n_fktp_pts_s", cf$fktp_uti_pts); nm("n_cohort_s", cf$analytic_cohort)
t1n <- A$table1_n
nm("n_wt_pt", t1n$wt[t1n$kolom == "Overall"]); nm("n_wt_hosp", t1n$wt[t1n$kolom == "FKRTL"]); nm("n_wt_fktp", t1n$wt[t1n$kolom == "FKTP"])
nm("n_wt_members", t1n$wt[t1n$kolom == "GeneralPop"] / 1e6, 1)
stopifnot(A$n_uti_pts == cf$analytic_cohort, cf$uti_dx_pts == sum(pt$any_fkrtl))
cv <- A$coverage
np("cov_hosp_only", cv$pct[cv$grpc == "FKRTL only"]); np("cov_fktp_only", cv$pct[cv$grpc == "FKTP only"]); np("cov_both", cv$pct[cv$grpc == "FKTP + FKRTL"])
t1v <- function(ch, lv, col) A$table1[[col]][A$table1$char == ch & A$table1$level == lv]
st <- A$strata_patient; gs <- function(g, col) st[[col]][st$grp == g]
np("g_pyelo_fkrtl", t1v("Diagnostic group", "Pyelonephritis / upper UTI (N10-N13)", "FKRTL")); np("g_pyelo_fktp", t1v("Diagnostic group", "Pyelonephritis / upper UTI (N10-N13)", "FKTP"))
np("g_pyelo", gs("Pyelonephritis / upper UTI (N10-N13)", "pct_w")); np("g_cyst", gs("Cystitis / lower UTI (N30)", "pct_w")); np("g_n39", gs("Unspecified UTI (N39)", "pct_w"))
nm("g_pyelo_n", gs("Pyelonephritis / upper UTI (N10-N13)", "weighted")); nm("g_pyelo_s", gs("Pyelonephritis / upper UTI (N10-N13)", "raw"))
nm("g_n39_n", gs("Unspecified UTI (N39)", "weighted"))
# patients without a member-file record: no province, sex or date of birth, so they drop out of the age, sex and island tables
nm("unk_s", sum(is.na(pt$prov))); nm("unk_wt", sum(pt$w[is.na(pt$prov)])); np("unk_pct", 100 * sum(pt$w[is.na(pt$prov)]) / sum(pt$w))
stopifnot(sum(is.na(pt$prov)) == sum(is.na(pt$sex)), abs(sum(A$sex_dist$wt_pts) + sum(pt$w[is.na(pt$sex)]) - sum(pt$w)) < 1)
# men among patients with an upper-tract code, from the patient table of the bundle (weighted; patients with known sex)
kn <- !is.na(pt$sex); np("ut_male", 100 * sum(pt$w[kn & pt$any_pyelo & pt$sex == 1]) / sum(pt$w[kn & pt$any_pyelo]))
np("all_male", 100 * sum(pt$w[kn & pt$sex == 1]) / sum(pt$w[kn]))
stopifnot(abs(100 * sum(pt$w[kn & pt$sex == 1]) / sum(pt$w[kn]) - A$sex_dist$pct[A$sex_dist$sex_lab == "Male"]) < 0.06)

# ---- RQ1: patients per year, rate, new patients, admissions --------------------------------------------------------------
pyt <- A$prev_year_total
for (y in 2015:2024) nm(paste0("y", y), yv(pyt, y, "wt_pts"))
nm("raw2015", yv(pyt, 2015, "raw_pts")); nm("raw2019", yv(pyt, 2019, "raw_pts")); nm("raw2024", yv(pyt, 2024, "raw_pts"))
rt <- pyt |> left_join(denom, by = "yr") |> mutate(rate = wt_pts / jkn * 1e5)
for (y in c(2015, 2019, 2021, 2024)) nm(paste0("rate", y), rt$rate[rt$yr == y])
nm("gain1524", yv(pyt, 2024, "wt_pts") / yv(pyt, 2015, "wt_pts"), 1)
np("fall1920", 100 * (1 - yv(pyt, 2020, "wt_pts") / yv(pyt, 2019, "wt_pts"))); np("fall1921", 100 * (1 - yv(pyt, 2021, "wt_pts") / yv(pyt, 2019, "wt_pts")))
np("gain1924", 100 * (yv(pyt, 2024, "wt_pts") / yv(pyt, 2019, "wt_pts") - 1))
np("rategain1924", 100 * (rt$rate[rt$yr == 2024] / rt$rate[rt$yr == 2019] - 1))
np("rategain1524", 100 * (rt$rate[rt$yr == 2024] / rt$rate[rt$yr == 2015] - 1))
nm("memgain", denom$jkn[10] / denom$jkn[1], 1); nm("ratex", rt$rate[rt$yr == 2024] / rt$rate[rt$yr == 2015], 1)
stopifnot(which.max(pyt$wt_pts) == 10, which.min(pyt$wt_pts[pyt$yr >= 2019]) == 3)             # 2024 is the highest year; 2021 the lowest since 2019
py <- A$prev_year
nm("y_pyelo2015", py$wt_pts[py$yr == 2015 & py$grank == 1]); nm("y_pyelo2024", py$wt_pts[py$yr == 2024 & py$grank == 1])
np("sh_pyelo2015", 100 * py$wt_pts[py$yr == 2015 & py$grank == 1] / yv(pyt, 2015, "wt_pts")); np("sh_pyelo2024", 100 * py$wt_pts[py$yr == 2024 & py$grank == 1] / yv(pyt, 2024, "wt_pts"))
np("sh_n39_2015", 100 * py$wt_pts[py$yr == 2015 & py$grank == 3] / yv(pyt, 2015, "wt_pts")); np("sh_n39_2024", 100 * py$wt_pts[py$yr == 2024 & py$grank == 3] / yv(pyt, 2024, "wt_pts"))
inc <- A$incidence
nm("new2016", yv(inc, 2016, "wt_new")); nm("new2019", yv(inc, 2019, "wt_new")); nm("new2021", yv(inc, 2021, "wt_new")); nm("new2024", yv(inc, 2024, "wt_new"))
np("newsh2016", 100 * yv(inc, 2016, "wt_new") / yv(pyt, 2016, "wt_pts")); np("newsh2024", 100 * yv(inc, 2024, "wt_new") / yv(pyt, 2024, "wt_pts"))
ip <- A$inp_year; ia <- A$inp_episode_year
for (y in c(2015, 2019, 2021, 2024)) { nm(paste0("ip", y), yv(ip, y, "wt_pts")); nm(paste0("ad", y), yv(ia, y, "wt_adm")) }
nm("adgain1524", yv(ia, 2024, "wt_adm") / yv(ia, 2015, "wt_adm"), 1); np("adgain1924", 100 * (yv(ia, 2024, "wt_adm") / yv(ia, 2019, "wt_adm") - 1))
np("ipsh2015", 100 * yv(ip, 2015, "wt_pts") / yv(pyt, 2015, "wt_pts")); np("ipsh2019", 100 * yv(ip, 2019, "wt_pts") / yv(pyt, 2019, "wt_pts"))
np("ipsh2021", 100 * yv(ip, 2021, "wt_pts") / yv(pyt, 2021, "wt_pts")); np("ipsh2024", 100 * yv(ip, 2024, "wt_pts") / yv(pyt, 2024, "wt_pts"))
nm("ipraw2024", yv(ip, 2024, "raw_pts")); nm("adraw2024", yv(ia, 2024, "raw_adm"))

# ---- RQ2: groups, codes, age, sex, place -----------------------------------------------------------------------------------
d4 <- A$dx4; cd <- function(k) d4$pct[d4$code4 == k]
nm("dx4_n", sum(d4$raw_claims)); np("c_n390", cd("N390")); np("c_n133", cd("N133")); np("c_n309", cd("N309")); np("c_n132", cd("N132")); np("c_n10", cd("N10")); np("c_n119", cd("N119"))
np("c_n13_all", sum(d4$pct[grepl("^N13", d4$code4)])); np("c_n39_other", sum(d4$pct[d4$code4 %in% c("N399", "N39", "N394", "N398")]))
nm("n_dx4_codes", nrow(d4))
ad <- A$age_dist; ag <- function(k) ad$pct[ad$age_kat == k]
np("a_0_4", ag("0-4")); np("a_5_17", ag("5-17")); np("a_18_44", ag("18-44")); np("a_45_64", ag("45-64")); np("a_65", ag(">=65"))
np("a_18_64", ag("18-44") + ag("45-64"))
ri <- A$repr_index; rp <- function(ch, lv, col) ri[[col]][ri$char == ch & ri$level == lv]
np("m_5_17", rp("Age group", "5-17", "GeneralPop")); nm("r_5_17", rp("Age group", "5-17", "repr"), 2); nm("r_45_64", rp("Age group", "45-64", "repr"), 2)
np("m_45_64", rp("Age group", "45-64", "GeneralPop"))
sx <- A$sex_dist
np("f_pct", sx$pct[sx$sex_lab == "Female"]); np("m_pct", sx$pct[sx$sex_lab == "Male"]); np("mem_f_pct", rp("Sex", "Female", "GeneralPop"))
nm("f_wt", sx$wt_pts[sx$sex_lab == "Female"]); nm("m_wt", sx$wt_pts[sx$sex_lab == "Male"])
as_ <- A$age_sex |> select(age_kat, sex_lab, wt_pts) |> tidyr::pivot_wider(names_from = sex_lab, values_from = wt_pts)
fr <- function(k) as_$Female[as_$age_kat == k] / as_$Male[as_$age_kat == k]
nm("fm_5_17", fr("5-17"), 1); nm("fm_18_44", fr("18-44"), 1); nm("fm_45_64", fr("45-64"), 1); nm("fm_65", 1 / fr(">=65"), 1); nm("fm_0_4", 1 / fr("0-4"), 1)
np("f18_44_pct", 100 * as_$Female[as_$age_kat == "18-44"] / (as_$Female[as_$age_kat == "18-44"] + as_$Male[as_$age_kat == "18-44"]))
np("m65_pct", 100 * as_$Male[as_$age_kat == ">=65"] / (as_$Female[as_$age_kat == ">=65"] + as_$Male[as_$age_kat == ">=65"]))
stopifnot(fr("18-44") > fr("45-64"), fr(">=65") < 1, fr("0-4") < 1)
gi <- A$geo_island; np("island_java", gi$pct[gi$island == "Jawa"]); np("island_sumatra", gi$pct[gi$island == "Sumatera"]); np("island_mp", gi$pct[gi$island == "Maluku-Papua"])
np("mem_java", rp("Island", "Jawa", "GeneralPop")); np("mem_mp", rp("Island", "Maluku-Papua", "GeneralPop"))
gp <- A$geo_prov; gpv <- function(p) gp$pct[gp$prov_name == p]
np("p_jateng", gpv("Jawa Tengah")); np("p_jabar", gpv("Jawa Barat")); np("p_jatim", gpv("Jawa Timur")); np("p_3java", gpv("Jawa Tengah") + gpv("Jawa Barat") + gpv("Jawa Timur"))

# ---- RQ3: primary care ----------------------------------------------------------------------------------------------------
fy <- A$fktp_year
nm("fk2015", yv(fy, 2015, "wt")); nm("fk2024", yv(fy, 2024, "wt")); nm("fkgain", yv(fy, 2024, "wt") / yv(fy, 2015, "wt"), 1)
fd <- A$fktp_dx
np("fk_n39", 100 * fd$wt[fd$grank == 3] / sum(fd$wt)); np("fk_cyst", 100 * fd$wt[fd$grank == 2] / sum(fd$wt)); np("fk_pyelo", 100 * fd$wt[fd$grank == 1] / sum(fd$wt))
nm("fk_raw_total", sum(fy$raw))
fb <- A$fktp_before_inp
np("prior_pct", 100 * fb$n_with_prior_fktp / fb$n_inp_pts); np("noprior_pct", 100 * fb$n_no_prior_fktp / fb$n_inp_pts)
nm("prior_n", fb$n_with_prior_fktp); nm("noprior_n", fb$n_no_prior_fktp); nm("inp_pts_n", fb$n_inp_pts)
stopifnot(fb$n_inp_pts == cf$inp_pts)
uy <- A$util_year |> select(yr, lvl, wt_visits) |> tidyr::pivot_wider(names_from = lvl, values_from = wt_visits)
nm("u_out2019", uy$fkrtl_out[uy$yr == 2019]); nm("u_out2020", uy$fkrtl_out[uy$yr == 2020]); nm("u_inp2019", uy$fkrtl_inp[uy$yr == 2019]); nm("u_inp2020", uy$fkrtl_inp[uy$yr == 2020])
np("u_out_fall", 100 * (1 - uy$fkrtl_out[uy$yr == 2020] / uy$fkrtl_out[uy$yr == 2019])); np("u_inp_fall", 100 * (1 - uy$fkrtl_inp[uy$yr == 2020] / uy$fkrtl_inp[uy$yr == 2019]))
np("u_fk_fall", 100 * (1 - uy$fktp[uy$yr == 2020] / uy$fktp[uy$yr == 2019]))
np("u_inpsh2015", 100 * uy$fkrtl_inp[uy$yr == 2015] / (uy$fkrtl_inp[uy$yr == 2015] + uy$fkrtl_out[uy$yr == 2015]))
np("u_inpsh2024", 100 * uy$fkrtl_inp[uy$yr == 2024] / (uy$fkrtl_inp[uy$yr == 2024] + uy$fkrtl_out[uy$yr == 2024]))
nm("u_out2015", uy$fkrtl_out[uy$yr == 2015]); nm("u_out2024", uy$fkrtl_out[uy$yr == 2024]); nm("u_inp2015", uy$fkrtl_inp[uy$yr == 2015]); nm("u_inp2024", uy$fkrtl_inp[uy$yr == 2024])
np("u_fksh2015", 100 * uy$fktp[uy$yr == 2015] / (uy$fktp[uy$yr == 2015] + uy$fkrtl_inp[uy$yr == 2015] + uy$fkrtl_out[uy$yr == 2015]))
np("u_fksh2020", 100 * uy$fktp[uy$yr == 2020] / (uy$fktp[uy$yr == 2020] + uy$fkrtl_inp[uy$yr == 2020] + uy$fkrtl_out[uy$yr == 2020]))
np("u_fksh2024", 100 * uy$fktp[uy$yr == 2024] / (uy$fktp[uy$yr == 2024] + uy$fkrtl_inp[uy$yr == 2024] + uy$fkrtl_out[uy$yr == 2024]))
nm("u_out_x", uy$fkrtl_out[uy$yr == 2024] / uy$fkrtl_out[uy$yr == 2015], 1); nm("u_inp_x", uy$fkrtl_inp[uy$yr == 2024] / uy$fkrtl_inp[uy$yr == 2015], 1)
nm("u_hosp2024", uy$fkrtl_out[uy$yr == 2024] + uy$fkrtl_inp[uy$yr == 2024]); nm("u_fk2024", uy$fktp[uy$yr == 2024])

# ---- RQ4: hospital care, referral ---------------------------------------------------------------------------------------------
ss <- A$setting_split
np("set_out", 100 * ss$wt[grepl("Outpatient", ss$setting)] / sum(ss$wt)); np("set_inp", 100 * ss$wt[grepl("Inpatient", ss$setting)] / sum(ss$wt))
nm("set_inp_s", ss$raw[grepl("Inpatient", ss$setting)]); np("set_inp_s_pct", 100 * ss$raw[grepl("Inpatient", ss$setting)] / sum(ss$raw)); nm("set_all_s", sum(ss$raw))
lo <- A$los; lg_ <- function(k, col) lo[[col]][lo$grank == k]
nm("los_pyelo", lg_(1, "mean_los"), 1); nm("los_cyst", lg_(2, "mean_los"), 1); nm("los_n39", lg_(3, "mean_los"), 1); nm("los_med", lg_(1, "median_los"))
stopifnot(all(lo$median_los == 3))
lc <- A$los_class; lcv <- function(k, col) lc[[col]][lc$kelas_rs == k]
nm("lc_a", lcv("Hospital Class A", "mean_los"), 1); nm("lc_a_med", lcv("Hospital Class A", "median_los")); nm("lc_b", lcv("Hospital Class B", "mean_los"), 1)
nm("lc_c", lcv("Hospital Class C", "mean_los"), 1); nm("lc_d", lcv("Hospital Class D", "mean_los"), 1); nm("lc_a_n", lcv("Hospital Class A", "n_inp"))
np("lc_a_sh", 100 * lcv("Hospital Class A", "n_inp") / sum(lc$n_inp)); nm("lc_a_cost", A$cost_per_adm$mean_cost[A$cost_per_adm$kelas_rs == "Hospital Class A"] / 1e6, 1)
nm("lc_c_cost", A$cost_per_adm$mean_cost[A$cost_per_adm$kelas_rs == "Hospital Class C"] / 1e6, 1)
ow <- A$ownership; np("own_priv", 100 * ow$wt[ow$owner == "Private"] / sum(ow$wt)); np("own_pub", 100 * ow$wt[ow$owner == "Public"] / sum(ow$wt))
em <- A$emergency_year
np("igd2015", yv(em, 2015, "pct_igd")); np("igd2019", yv(em, 2019, "pct_igd")); np("igd2024", yv(em, 2024, "pct_igd")); np("igd_max", max(em$pct_igd))
stopifnot(em$yr[which.max(em$pct_igd)] == 2019)
rc <- A$recurrence; rcv <- function(i) rc$pct[i]
np("rec1", rcv(1)); np("rec2", rcv(2)); np("rec34", rcv(3)); np("rec5", rcv(4)); np("rec_multi", 100 - rcv(1)); nm("rec5_n", rc$n_pts[4])
rr <- A$referral_rate_year
np("rr2017", yv(rr, 2017, "pct_via_fktp")); np("rr2018", yv(rr, 2018, "pct_via_fktp")); np("rr2019", yv(rr, 2019, "pct_via_fktp")); np("rr2021", yv(rr, 2021, "pct_via_fktp"))
np("rr2024", yv(rr, 2024, "pct_via_fktp")); np("rr_max", max(rr$pct_via_fktp))
rg <- A$ref_gate_setting; gv <- function(y, l) rg$pct_gate[rg$yr == y & rg$lvl == l]
np("gate_out2018", gv(2018, "out")); np("gate_out2019", gv(2019, "out")); np("gate_out2024", gv(2024, "out")); np("gate_inp2018", gv(2018, "inp")); np("gate_inp2024", gv(2024, "inp"))
np("gate_inp_max", max(rg$pct_gate[rg$lvl == "inp"])); np("gate_out_min_2020_24", min(rg$pct_gate[rg$lvl == "out" & rg$yr >= 2019]))
nm("gate_inp_n2024", rg$n[rg$yr == 2024 & rg$lvl == "inp"]); nm("gate_inp_g2024", rg$n_gate[rg$yr == 2024 & rg$lvl == "inp"])
rf <- A$referrer_type; rfv <- function(k) rf$pct[rf$perujuk == k]
np("ref_hosp", rfv("Hospital")); np("ref_pusk", rfv("Puskesmas")); np("ref_clin", rfv("Primary clinic")); np("ref_gp", rfv("General practitioner")); nm("ref_n", sum(rf$raw)); np("ref_primary", rfv("Puskesmas") + rfv("Primary clinic") + rfv("General practitioner"))
rgg <- A$referral_geo
np("rg_same", 100 * rgg$same_kab / rgg$tot); np("rg_cross_kab", 100 * rgg$cross_kab / rgg$tot); np("rg_cross_prov", 100 * rgg$cross_prov / rgg$tot); nm("rg_tot", rgg$tot)
stopifnot(rgg$tot == sum(rf$raw))
mg <- A$mf_geo; nm("mf_tot", mg$tot); np("mf_prov", mg$same_prov); np("mf_kab", mg$same_kab)
mgp <- A$mf_geo_prov |> filter(members > 1000) |> left_join(PROV_NAMES, by = "prov")
np("mf_jkt", mgp$pct_same_kab[mgp$prov == 31]); stopifnot(which.min(mgp$pct_same_kab) == which(mgp$prov == 31))

# ---- RQ5: death -----------------------------------------------------------------------------------------------------------------
ci <- A$cfr_inp
nm("cfr_n", ci$n_inp); nm("cfr_d", ci$n_death); nm("cfr", ci$cfr_pct, 2)
cg <- A$cfr_by_grp; cgv <- function(k, col) cg[[col]][cg$grank == k]
nm("cfr_pyelo", cgv(1, "cfr_pct"), 2); nm("cfr_cyst", cgv(2, "cfr_pct"), 2); nm("cfr_n39", cgv(3, "cfr_pct"), 2)
nm("cfr_pyelo_d", cgv(1, "n_death")); nm("cfr_n39_d", cgv(3, "n_death"))
ca <- A$cfr_by_age; cav <- function(k, col) ca[[col]][ca$age_kat == k]
nm("cfr_u18", cav("<18", "cfr_pct"), 2); nm("cfr_18_44", cav("18-44", "cfr_pct"), 2); nm("cfr_45_64", cav("45-64", "cfr_pct"), 2); nm("cfr_65", cav(">=65", "cfr_pct"), 2)
nm("cfr_65_d", cav(">=65", "n_death")); nm("cfr_65_n", cav(">=65", "n_inp")); nm("cfr_45_64_d", cav("45-64", "n_death"))
nm("cfr_ratio_65", cav(">=65", "cfr_pct") / cav("18-44", "cfr_pct"), 1)
mo <- A$mort_overall; nm("mort_d", mo$deaths_pstv18); np("mort_pct", mo$crude_pct, 2); nm("mort_n", mo$n_pts)
mb <- A$mort_by_grp; mbv <- function(g, col) mb[[col]][mb$grp2 == g]
np("mort_pyelo", mbv("Pyelonephritis / upper UTI", "mort_pct")); np("mort_low", mbv("Lower / unspecified UTI", "mort_pct"))
nm("mort_pyelo_d", mbv("Pyelonephritis / upper UTI", "deaths")); nm("mort_pyelo_n", mbv("Pyelonephritis / upper UTI", "n_pts"))
nm("mort_low_d", mbv("Lower / unspecified UTI", "deaths")); nm("mort_low_n", mbv("Lower / unspecified UTI", "n_pts"))
mp <- A$mort_pstv18; nm("md_2017", mp$wt_deaths[mp$dyear == 2017]); nm("md_2024", mp$wt_deaths[mp$dyear == 2024]); num("md_first", min(mp$dyear), as.character(min(mp$dyear))); nm("md_n", nrow(mp))
nm("md_raw_2017", mp$raw_deaths[mp$dyear == 2017]); nm("md_raw_2024", mp$raw_deaths[mp$dyear == 2024])

# ---- RQ6: comorbidity -----------------------------------------------------------------------------------------------------------
N_COHORT <- as.numeric(A$n_uti_pts); N_HOSP <- as.numeric(A$cohort_flow$uti_dx_pts)
nm("hosp_n", N_HOSP); nm("cohort_n", N_COHORT); nm("fktp_only_n", N_COHORT - N_HOSP)
cm <- A$comorbid; cmv <- function(k, col = "pct") cm[[col]][cm$komorbid == k]
np("co_ht", cmv("Hypertension (I10-15)")); np("co_stone", cmv("Urinary tract stones (N20-22)")); np("co_dm", cmv("Diabetes (E10-14)")); np("co_anaemia", cmv("Anaemia (D60-64)"))
np("co_preg", cmv("Pregnancy-related (O)")); np("co_ckd", cmv("Chronic kidney disease (N17-19)")); np("co_bph", cmv("Prostatic enlargement / BPH (N40)")); np("co_sepsis", cmv("Sepsis (A40/A41/R65)"))
nm("co_ht_n", cmv("Hypertension (I10-15)", "n_pts")); nm("co_sepsis_n", cmv("Sepsis (A40/A41/R65)", "n_pts"))
np("co_ht_old", cmv("Hypertension (I10-15)", "pct_old")); np("co_sepsis_old", cmv("Sepsis (A40/A41/R65)", "pct_old"))
cc <- A$comorbid_count; ccv <- function(k) cc$pct[cc$n_komorbid == k]
np("cc0", ccv("0")); np("cc1", ccv("1")); np("cc2", ccv("2")); np("cc3", ccv("3+")); np("cc_any", 100 - ccv("0"))
nm("cc_pairs", sum(cm$n_pts[cm$komorbid %in% c("Hypertension (I10-15)", "Diabetes (E10-14)", "Chronic kidney disease (N17-19)", "Urinary tract stones (N20-22)", "Prostatic enlargement / BPH (N40)")]))
nm("cc_old3", 8423); np("cc_old3_pct", 15.1); np("old_cc0", 44.4); np("old_cc1", 25.6); np("old_cc2", 14.8)                                                   # the faulty "3+" row of edition 2, printed then

# ---- RQ7: cost (FKL48) ---------------------------------------------------------------------------------------------------------
cy <- A$cost_year
for (y in c(2015, 2016, 2017, 2019, 2021, 2024)) nm(paste0("c", y), yv(cy, y, "total_bil_idr"), 0)
nm("c_total", A$cost_total_bil, 0); nm("c_inp_total", A$inp_cost_total_bil, 0); np("c_inp_sh", 100 * A$inp_cost_total_bil / A$cost_total_bil)
nm("cx1524", yv(cy, 2024, "total_bil_idr") / yv(cy, 2015, "total_bil_idr"), 1); nm("cx1924", yv(cy, 2024, "total_bil_idr") / yv(cy, 2019, "total_bil_idr"), 1)
np("c_gain2224", 100 * (yv(cy, 2024, "total_bil_idr") / yv(cy, 2022, "total_bil_idr") - 1))
nm("mean2015", yv(cy, 2015, "mean_cost") / 1e6, 2); nm("mean2024", yv(cy, 2024, "mean_cost") / 1e6, 2); nm("mean2019", yv(cy, 2019, "mean_cost") / 1e6, 2)
nm("med2015", yv(cy, 2015, "median_cost")); nm("med2017", yv(cy, 2017, "median_cost")); nm("med2019", yv(cy, 2019, "median_cost")); nm("med2024", yv(cy, 2024, "median_cost"))
nm("cl2024", yv(cy, 2024, "n_claims")); nm("cl2015", yv(cy, 2015, "n_claims")); nm("cl_all", sum(cy$n_claims))
stopifnot(abs(sum(cy$total_bil_idr) - A$cost_total_bil) < 0.01, abs(A$cost_latest$bil_proj - yv(cy, 2024, "total_bil_idr")) < 0.01)
cs <- A$cost_setting; csv_ <- function(k, col) cs[[col]][cs$kategori == k]
nm("cs_pyelo", csv_("Inpatient pyelonephritis (N10-13)", "total_bil_idr"), 0); nm("cs_inp_other", csv_("Inpatient other UTI (N30/N39)", "total_bil_idr"), 0); nm("cs_out", csv_("Outpatient UTI", "total_bil_idr"), 0)
np("cs_pyelo_sh", 100 * csv_("Inpatient pyelonephritis (N10-13)", "total_bil_idr") / sum(cs$total_bil_idr)); np("cs_inp_other_sh", 100 * csv_("Inpatient other UTI (N30/N39)", "total_bil_idr") / sum(cs$total_bil_idr))
np("cs_out_sh", 100 * csv_("Outpatient UTI", "total_bil_idr") / sum(cs$total_bil_idr))
nm("cs_pyelo_mean", csv_("Inpatient pyelonephritis (N10-13)", "mean_cost") / 1e6, 1); nm("cs_inp_other_mean", csv_("Inpatient other UTI (N30/N39)", "mean_cost") / 1e6, 1)
nm("cs_out_mean", csv_("Outpatient UTI", "mean_cost") / 1e3, 0); nm("cs_pyelo_n", csv_("Inpatient pyelonephritis (N10-13)", "n_claims")); nm("cs_out_n", csv_("Outpatient UTI", "n_claims"))
stopifnot(abs(sum(cs$total_bil_idr[grepl("^Inpatient", cs$kategori)]) - A$inp_cost_total_bil) < 0.05)
cgp <- A$cost_by_grp; cgp_ <- function(k, col) cgp[[col]][cgp$grank == k]
np("cg_pyelo", 100 * cgp_(1, "total_bil_idr") / sum(cgp$total_bil_idr)); np("cg_cyst", 100 * cgp_(2, "total_bil_idr") / sum(cgp$total_bil_idr)); np("cg_n39", 100 * cgp_(3, "total_bil_idr") / sum(cgp$total_bil_idr))
nm("cg_pyelo_mean", cgp_(1, "mean_cost") / 1e6, 2); nm("cg_cyst_mean", cgp_(2, "mean_cost") / 1e6, 2); nm("cg_n39_mean", cgp_(3, "mean_cost") / 1e6, 2)
cb <- A$cbg_top
nm("cbg1", cb$total_bil_idr[1], 0); np("cbg1_sh", 100 * cb$total_bil_idr[1] / A$cost_total_bil); nm("cbg2", cb$total_bil_idr[2], 0); nm("cbg3", cb$total_bil_idr[3], 0); nm("cbg4", cb$total_bil_idr[4], 0)
np("cbg12_sh", 100 * sum(cb$total_bil_idr[1:12]) / A$cost_total_bil); nm("cbg_vent", cb$mean_cost[grepl("VENTILATION", cb$cbg)] / 1e6, 1); nm("cbg_vent_n", cb$n_claims[grepl("VENTILATION", cb$cbg)])
np("cbg_cheap_sh", 100 * cb$total_bil_idr[grepl("OTHER MINOR CHRONIC", cb$cbg)] / A$cost_total_bil); nm("cbg_cheap_n", cb$n_claims[grepl("OTHER MINOR CHRONIC", cb$cbg)])
pa <- A$pareto; pav <- function(k) pa$spend_share[pa$top_pct == k]
np("par1", pav(1)); np("par5", pav(5)); np("par10", pav(10)); np("par20", pav(20))
uc <- A$unit_cost_grp; ucv <- function(g, s, col) uc[[col]][uc$grp == g & uc$setting == s]
nm("uc_pyelo_inp", ucv("Pyelonephritis / upper UTI (N10-N13)", "Inpatient", "mean_cost") / 1e6, 2); nm("uc_cyst_inp", ucv("Cystitis / lower UTI (N30)", "Inpatient", "mean_cost") / 1e6, 2)
nm("uc_n39_inp", ucv("Unspecified UTI (N39)", "Inpatient", "mean_cost") / 1e6, 2); nm("uc_pyelo_p90", ucv("Pyelonephritis / upper UTI (N10-N13)", "Inpatient", "p90_cost") / 1e6, 1)
nm("uc_pyelo_out", ucv("Pyelonephritis / upper UTI (N10-N13)", "Outpatient", "mean_cost") / 1e3, 0); nm("uc_n39_out", ucv("Unspecified UTI (N39)", "Outpatient", "mean_cost") / 1e3, 0)
nm("uc_ratio", ucv("Pyelonephritis / upper UTI (N10-N13)", "Inpatient", "mean_cost") / ucv("Pyelonephritis / upper UTI (N10-N13)", "Outpatient", "mean_cost"), 0)
c24 <- A$cost_2024; nm("c24_inp", c24$inp_bil, 0); np("c24_inp_sh", 100 * c24$inp_bil / c24$all_bil); nm("c24_inp_mean", c24$mean_inp_cost / 1e6, 2)
stopifnot(abs(c24$all_bil - yv(cy, 2024, "total_bil_idr")) < 0.01)

# ---- RQ8: equity ---------------------------------------------------------------------------------------------------------------
sr <- A$ses_gradient_sex; srv <- function(s) sr$rate_per1000[sr$sex_lab == s]
nm("sr_f", srv("Female"), 1); nm("sr_m", srv("Male"), 1); nm("sr_ratio", srv("Female") / srv("Male"), 1)
sg <- A$ses_gradient; sgv <- function(s) sg$rate_per1000[sg$segmen == s]
nm("seg_pbpu", sgv("PBPU (informal self-paying)"), 1); nm("seg_ppu", sgv("PPU (formal-sector employee)"), 1); nm("seg_bp", sgv("Non-worker (BP)"), 1)
nm("seg_apbn", sgv("PBI central-subsidised"), 1); nm("seg_apbd", sgv("PBI regional-subsidised"), 1)
nm("seg_ratio", sgv("PPU (formal-sector employee)") / sgv("PBI central-subsidised"), 1); nm("seg_ratio_pbpu", sgv("PBPU (informal self-paying)") / sgv("PBI regional-subsidised"), 1)
np("pt_ppu", rp("Segment (Membership)", "PPU (formal-sector employee)", "Overall")); np("mem_ppu", rp("Segment (Membership)", "PPU (formal-sector employee)", "GeneralPop"))
np("pt_apbn", rp("Segment (Membership)", "PBI central-subsidised", "Overall")); np("mem_apbn", rp("Segment (Membership)", "PBI central-subsidised", "GeneralPop"))
np("pt_apbd", rp("Segment (Membership)", "PBI regional-subsidised", "Overall")); np("mem_apbd", rp("Segment (Membership)", "PBI regional-subsidised", "GeneralPop"))
nm("r_apbd", rp("Segment (Membership)", "PBI regional-subsidised", "repr"), 2); nm("r_apbn", rp("Segment (Membership)", "PBI central-subsidised", "repr"), 2)
nm("r_ppu", rp("Segment (Membership)", "PPU (formal-sector employee)", "repr"), 2); nm("r_pbpu", rp("Segment (Membership)", "PBPU (informal self-paying)", "repr"), 2)
np("pt_cls3", rp("Ward class", "Class III", "Overall")); np("mem_cls3", rp("Ward class", "Class III", "GeneralPop"))
sv <- A$served_rate_prov |> filter(prov_name != "Unknown")
nm("pr_max", sv$rate_per100k[1]); nm("pr_min", sv$rate_per100k[nrow(sv)]); nm("pr_ratio", sv$rate_per100k[1] / sv$rate_per100k[nrow(sv)], 1)
stopifnot(sv$prov_name[1] == "DI Yogyakarta", sv$prov_name[nrow(sv)] == "Papua")
nm("pr_2", sv$rate_per100k[2]); nm("pr_3", sv$rate_per100k[3]); nm("pr_maluku", sv$rate_per100k[sv$prov_name == "Maluku"]); nm("pr_sumsel", sv$rate_per100k[sv$prov_name == "Sumatera Selatan"])
nm("pr_jateng", sv$rate_per100k[sv$prov_name == "Jawa Tengah"]); nm("pr_jabar", sv$rate_per100k[sv$prov_name == "Jawa Barat"]); nm("pr_jatim", sv$rate_per100k[sv$prov_name == "Jawa Timur"])
si <- A$served_rate_island; siv <- function(k) si$rate_per100k[si$island == k]
nm("si_sul", siv("Sulawesi")); nm("si_bali", siv("Bali-Nusra")); nm("si_java", siv("Jawa")); nm("si_sumatra", siv("Sumatera")); nm("si_mp", siv("Maluku-Papua"))
sd_ <- A$service_deserts; nm("desert_n", sum(sd_$desert)); nm("desert_all", nrow(sd_))
stopifnot(all(sd_$prov_name[sd_$desert] %in% c("Papua Barat", "Sumatera Utara", "Sumatera Barat", "Kalimantan Barat", "Kalimantan Tengah", "Lampung", "Sumatera Selatan", "Maluku", "Papua")))
nm("desert_max_ratio", max(sd_$ratio_vs_best), 1)
st_ <- A$ses_gradient_test; stt <- st_$table; stv <- function(s) stt$pct_pos[stt$seg == s]
np("ses_bp", stv("Non-worker (BP)")); np("ses_ppu", stv("PPU (formal-sector employee)")); np("ses_apbn", stv("PBI central-subsidised")); np("ses_apbd", stv("PBI regional-subsidised")); np("ses_pbpu", stv("PBPU (informal self-paying)"))
nm("ses_chi", st_$chisq, 0); nm("ses_df", st_$df); nm("ses_v", st_$cramers_v, 3)
nm("ci_vis", A$ci_visits$CI, 3); nm("ci_inp", A$ci_inp$CI, 3); nm("ci_pyelo", A$ci_pyelo$CI, 3)
as2 <- A$age_std_seg; asv <- function(k) as2$std_ratio[as2$group == k]
nm("as_ppu", asv("PPU (formal-sector employee)"), 2); nm("as_bp", asv("Non-worker (BP)"), 2); nm("as_apbn", asv("PBI central-subsidised"), 2); nm("as_apbd", asv("PBI regional-subsidised"), 2); nm("as_pbpu", asv("PBPU (informal self-paying)"), 2)

# ---- data checks ------------------------------------------------------------------------------------------------------------------
nm("val_n", nrow(A$validator)); nm("val_ok", sum(A$validator$status == "OK"))
nm("member_total", t1n$wt[t1n$kolom == "GeneralPop"] / 1e6, 1)
nm("sample_members_s", t1n$raw[t1n$kolom == "GeneralPop"])
nm("d_jkn2015", denom$jkn[1] / 1e6, 1); nm("d_jkn2024", denom$jkn[10] / 1e6, 1)
nm("ins2015", yv(cy, 2015, "cost_bil_insample"), 1); nm("ins2024", yv(cy, 2024, "cost_bil_insample"), 1)

# ---- numbers from outside the data (each with its source) ------------------------------------------------------------------------
num("zeng_n", 404.6, "404.6 million")           # Zeng 2022, World J Urol: more than 404.6 million people with UTI worldwide in 2019 (95% UI 359.4-446.5 million)
num("zeng_d", 236786, "236,786")                # Zeng 2022: nearly 236,786 deaths from UTI in 2019
num("zeng_dalys", 5.2, "5.2 million")           # Zeng 2022: 5.2 million DALYs in 2019
num("foxman_amb", 0.9, "0.9%")                  # Foxman 2014: UTI accounts for 0.9% of all ambulatory visits in the United States
num("foxman_third", "1 in 3", "nearly 1 in 3")  # Foxman 2002, Am J Med: nearly 1 in 3 women have had at least one UTI needing antibiotics by the age of 24
num("foxman_half", "half", "almost half")       # Foxman 2002: almost half of all women have one UTI in a lifetime
num("simm_n", 400000, "400,000")                # Simmering 2017: about 400,000 hospitalisations for UTI in the United States in 2011
num("simm_cost", 2.8, "USD 2.8 billion")        # Simmering 2017: estimated cost USD 2.8 billion in 2011
num("simm_inc", 52, "52%")                      # Simmering 2017: incidence of UTI hospitalisation rose by 52% from 1998 to 2011
num("sug_n", 3380, "3,380")                     # Sugianli 2017, J Antimicrob Chemother: 3,380 patients in the final analysis, two Indonesian islands, 2014-2015
num("sug_pos", 840, "840")                      # Sugianli 2017: 840 positive cultures
num("agu_cov", 203, "203 million")              # Agustina 2019, Lancet: UHC system covers 203 million people, the largest single-payer scheme in the world
num("ros_n", 51, "51")                          # Rosano 2013, Eur J Public Health: 51 papers in the review
num("ros_pct", 72.5, "72.5%")                   # Rosano 2013: 72.5% of the papers found an inverse association between primary care access and avoidable hospitalisation
num("haas_or", 1.29, "29%")                     # Haas 2020, J Urol: delayed decompression raised the odds of in-hospital death by 29% (OR 1.29, 95% CI 1.03-1.63)
num("ans_uti", "2% to 15%", "2% to 15%")        # Ansaldi 2023, Clin Microbiol Infect: all UTI estimated to affect about 2% to 15% of women in pregnancy
num("ans_asb", "2% to 7%", "2% to 7%")          # Ansaldi 2023: asymptomatic bacteriuria affects 2% to 7% of pregnant women
num("pop2024", 283487931 / 1e6, f(283487931 / 1e6, 1))   # World Bank, SP.POP.TOTL, Indonesia 2024 (API read 19 November 2026)
