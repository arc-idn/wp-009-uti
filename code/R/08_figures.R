# Step 8 of the paper. Every figure of the paper as a function f_<name>() that returns a ggplot (the chunks in sections/ only call it).
# Reads the list A (R/01_bundle.R) and the house objects (R/05_house.R); each function writes the numbers it draws to outputs/tables/ under the
# name of the exhibit of the earlier edition (data/exhibit_map.csv). Title, unit, limit and source are in the caption of the chunk,
# not in the chart. Black axis lines come from theme_arc().

# ---- small helpers shared by the figures -----------------------------------------------------------------------------
LBLS <- function(lim = NULL) scale_y_continuous(labels = fmt, limits = lim, expand = expansion(mult = c(0, .12)))
bar_end <- function(d, v) c(0, max(d[[v]], na.rm = TRUE) * 1.2)     # room for the label at the end of a horizontal bar

# ---- the framework diagram (conceptual: no arrow was estimated) ---------------------------------------------------------
f_framework <- function() {
  steps <- data.frame(x = 1:5, lab = c("Bladder infection\n(lower UTI)", "Symptoms and\ncare seeking", "First contact:\nprimary care or\nprivate provider",
                                       "Spread to the\nkidney or\nobstruction", "Hospital\nadmission: stay,\ncost, death"))
  recs <- data.frame(x = c(3, 4, 5), lab = c("Primary-care contact\nwith a UTI code\n(FKTP)", "Hospital claim with\nN10-N13, N30 or N39,\nstay and amount", "Death in hospital\n(not death at home)"))
  out <- data.frame(x = c(1, 2, 3, 5), lab = c("Self-care,\nno care sought", "Urine test and\nantibiotic not\nrecorded in claims", "Private care paid\nout of pocket,\nno claim", "Death outside\nhospital"))
  ggplot() +
    geom_rect(data = steps, aes(xmin = x - .40, xmax = x + .40, ymin = 2.6, ymax = 3.6), fill = BLUE, colour = "black", linewidth = .3) +
    geom_text(data = steps, aes(x, 3.1, label = lab), size = 3.1, colour = "black", lineheight = .95) +
    geom_segment(data = data.frame(x = 1:4), aes(x = x + .41, xend = x + .59, y = 3.1, yend = 3.1), colour = "black", linewidth = .5, arrow = arrow(length = grid::unit(.12, "in"))) +
    geom_segment(data = recs, aes(x = x, xend = x, y = 2.58, yend = 2.08), linetype = "dashed", colour = "black", linewidth = .35) +
    geom_segment(data = out, aes(x = x, xend = x, y = 3.62, yend = 3.93), linetype = "dashed", colour = GREY, linewidth = .35) +
    geom_rect(data = recs, aes(xmin = x - .44, xmax = x + .44, ymin = 1.1, ymax = 2.05), fill = "white", colour = NAVY, linewidth = .5) +
    geom_text(data = recs, aes(x, 1.575, label = lab), size = 2.9, colour = "black", lineheight = .95) +
    geom_rect(data = out, aes(xmin = x - .46, xmax = x + .46, ymin = 3.95, ymax = 4.9), fill = "white", colour = GREY, linewidth = .4, linetype = "dashed") +
    geom_text(data = out, aes(x, 4.425, label = lab), size = 2.9, colour = "black", lineheight = .95) +
    annotate("text", x = 0.55, y = 5.2, label = "Outside claims", hjust = 0, size = 3.2, fontface = "bold") +
    annotate("text", x = 0.55, y = 0.85, label = "Inside claims", hjust = 0, size = 3.2, fontface = "bold", colour = NAVY) +
    scale_x_continuous(limits = c(0.4, 5.6)) + scale_y_continuous(limits = c(0.7, 5.4)) + theme_void() +
    theme(plot.margin = margin(6, 6, 6, 6), plot.background = element_rect(fill = "white", colour = NA))
}

# ---- cohort, diagnostic groups ----------------------------------------------------------------------------------------
f_strata <- function() {
  d <- A$strata_patient |> filter(grp != "Other")
  ggplot(d, aes(reorder(grp, weighted), weighted, fill = grp)) +
    geom_col(width = .62) +
    geom_text(aes(label = paste0(fmt(weighted), " (", pct_w, "%)")), hjust = -.05, size = 3.4, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$weighted) * 1.18), labels = fmt) +
    labs(x = NULL, y = "Patients (national projection)") + th()
}

# ---- A. burden, demographics, geography --------------------------------------------------------------------------------
f_prev_total <- function() {
  d <- A$prev_year_total
  addXL("A_prev_year_total", d |> transmute(Year = yr, `Patients (sample)` = raw_pts, `Patients (weighted)` = wt_pts))
  ggplot(d, aes(yr, wt_pts)) +
    geom_col(fill = BLUE, width = .66) +
    geom_text(aes(label = fmt(wt_pts)), vjust = -.6, size = 3, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$wt_pts) * 1.12), labels = fmt) +
    labs(x = "Year", y = "Patients (national projection)") + th()
}
f_prev_grp <- function() {
  d <- A$prev_year |> filter(grp != "Other")
  addXL("A_prev_year_grp", d |> transmute(Year = yr, Group = as.character(grp), `Patients (weighted)` = wt_pts))
  ggplot(d, aes(yr, wt_pts, fill = grp)) +
    geom_col(width = .7) + scale_fill_manual(values = GRP_COLS, name = NULL) +
    yrx() + scale_y_continuous(labels = fmt) +
    labs(x = "Year", y = "Patients (national projection)") +
    th() + theme(legend.position = "bottom")
}
f_prev_rate <- function() {
  d <- A$prev_year_total |> left_join(denom, by = "yr") |> mutate(rate = round(wt_pts / jkn * 1e5))
  addXL("A_prev_rate100k", d |> transmute(Year = yr, `Rate per 100k` = rate))
  ggplot(d, aes(yr, rate)) +
    geom_line(color = NAVY, linewidth = 1.1) + geom_point(color = RED, size = 2.6) +
    geom_text(aes(label = fmt(rate)), vjust = -.9, size = 3, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$rate) * 1.15), labels = fmt) +
    labs(x = "Year", y = "Per 100,000 members") + th()
}
f_incidence <- function() {
  d <- A$incidence
  addXL("A_incidence", d |> transmute(Year = yr, `New (sample)` = raw_new, `New (weighted)` = wt_new))
  ggplot(d, aes(yr, wt_new)) + geom_col(fill = TEAL, width = .66) +
    geom_text(aes(label = fmt(wt_new)), vjust = -.6, size = 3, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$wt_new) * 1.12), labels = fmt) +
    labs(x = "Year", y = "New patients (national projection)") + th()
}
f_inp_pts <- function() {
  d <- A$inp_year
  addXL("A_inp_pts_year", d |> transmute(Year = yr, `UTI inpatients (weighted)` = wt_pts))
  ggplot(d, aes(yr, wt_pts)) + geom_col(fill = RED, width = .66) +
    geom_text(aes(label = fmt(wt_pts)), vjust = -.6, size = 3, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$wt_pts) * 1.13), labels = fmt) +
    labs(x = "Year", y = "Patients (national projection)") + th()
}
f_inp_adm <- function() {
  d <- A$inp_episode_year
  addXL("A_inp_adm_year", d |> transmute(Year = yr, `Admissions (sample)` = raw_adm, `Admissions (weighted)` = wt_adm))
  ggplot(d, aes(yr, wt_adm)) + geom_col(fill = NAVY, width = .66) +
    geom_text(aes(label = fmt(wt_adm)), vjust = -.6, size = 3, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$wt_adm) * 1.13), labels = fmt) +
    labs(x = "Year", y = "Admissions (national projection)") + th()
}
f_agesex <- function() {
  d <- A$age_sex |> filter(sex_lab %in% c("Male", "Female"))
  addXL("A_age_sex", d |> transmute(Age = as.character(age_kat), `Sex` = sex_lab, `Patients (sample)` = raw_pts, `Patients (weighted)` = wt_pts))
  dd <- d |> mutate(val = ifelse(sex_lab == "Male", -wt_pts, wt_pts))
  ggplot(dd, aes(age_kat, val, fill = sex_lab)) +
    geom_col(width = .72) + coord_flip() +
    scale_fill_manual(values = SEX_COLS, name = NULL) +
    scale_y_continuous(labels = function(x) fmt(abs(x)), expand = expansion(mult = 0.1)) +   # room for the end labels of both sides
    labs(x = "Age group", y = "Patients (national projection)") +
    th() + theme(legend.position = "bottom")
}
f_sex <- function() {
  d <- A$sex_dist
  addXL("A_sex_dist", d |> transmute(`Sex` = sex_lab, `Patients (weighted)` = wt_pts, `%` = pct))
  ggplot(d, aes(reorder(sex_lab, wt_pts), wt_pts, fill = sex_lab)) +
    geom_col(width = .55) + geom_text(aes(label = paste0(fmt(wt_pts), " (", pct, "%)")), hjust = -.05, size = 3.4, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = SEX_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$wt_pts) * 1.2), labels = fmt) +
    labs(x = NULL, y = "Patients (national projection)") + th()
}
f_age <- function() {
  d <- A$age_dist
  addXL("A_age_dist", d |> transmute(Age = as.character(age_kat), `Patients (weighted)` = wt_pts, `%` = pct))
  ggplot(d, aes(age_kat, wt_pts, fill = age_kat)) +
    geom_col(width = .7) + geom_text(aes(label = paste0(pct, "%")), vjust = -.5, size = 3.2, color = NAVY) +
    scale_fill_manual(values = colorRampPalette(COLS6)(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$wt_pts) * 1.12), labels = fmt) +
    labs(x = "Age group", y = "Patients (national projection)") + th()
}
f_geo_prov <- function() {
  d <- A$geo_prov |> filter(prov_name != "Unknown") |> head(15)
  addXL("A_geo_prov", A$geo_prov |> filter(prov_name != "Unknown") |>
          transmute(Province = prov_name, Island = island, `Patients (weighted)` = wt_pts, `%` = pct))
  ggplot(d, aes(reorder(prov_name, wt_pts), wt_pts, fill = island)) +
    geom_col(width = .74) + coord_flip() +
    scale_fill_manual(values = colorRampPalette(COLS6)(length(unique(d$island))), name = NULL) +
    scale_y_continuous(labels = fmt, expand = expansion(mult = c(0.02, 0.1))) +   # room for the last axis label
    labs(x = NULL, y = "Patients (national projection)") +
    th() + theme(legend.position = "bottom", plot.margin = margin(6, 40, 6, 6))
}
f_geo_island <- function() {
  d <- A$geo_island
  addXL("A_geo_island", d |> transmute(Island = island, `Patients (weighted)` = wt_pts, `%` = pct))
  ggplot(d, aes(reorder(island, wt_pts), wt_pts, fill = island)) +
    geom_col(width = .66) + geom_text(aes(label = paste0(pct, "%")), hjust = -.1, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = colorRampPalette(COLS6)(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$wt_pts) * 1.15), labels = fmt) +
    labs(x = NULL, y = "Patients (national projection)") + th()
}

# ---- B. primary care ---------------------------------------------------------------------------------------------------
f_fktp_year <- function() {
  d <- A$fktp_year
  addXL("B_fktp_year", d |> transmute(Year = yr, `Contacts (sample)` = raw, `Contacts (weighted)` = wt))
  ggplot(d, aes(yr, wt)) + geom_col(fill = TEAL, width = .66) +
    geom_text(aes(label = fmt(wt)), vjust = -.6, size = 2.9, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$wt) * 1.12), labels = fmt) +
    labs(x = "Year", y = "Contacts (national projection)") + th()
}
f_fktp_dx <- function() {
  d <- A$fktp_dx |> filter(grp != "Other")
  addXL("B_fktp_dx", d |> transmute(Group = as.character(grp), `Contacts (weighted)` = wt))
  ggplot(d, aes(reorder(grp, wt), wt, fill = grp)) + geom_col(width = .6) +
    geom_text(aes(label = fmt(wt)), hjust = -.05, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$wt) * 1.2), labels = fmt) +
    labs(x = NULL, y = "Contacts (national projection)") + th()
}
f_coverage <- function() {
  d <- A$coverage |> filter(grpc != "Other")
  addXL("B_coverage", d |> transmute(Layer = grpc, `Patients (weighted)` = wt, `%` = pct))
  ggplot(d, aes(reorder(grpc, wt), wt, fill = grpc)) + geom_col(width = .6) +
    geom_text(aes(label = paste0(fmt(wt), " (", pct, "%)")), hjust = -.05, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = colorRampPalette(COLS6)(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$wt) * 1.22), labels = fmt) +
    labs(x = NULL, y = "Patients (national projection)") + th()
}

# ---- C. hospital care ---------------------------------------------------------------------------------------------------
f_util <- function() {
  d <- A$util_year
  addXL("C_util_year", d |> transmute(Year = yr, Layer = level, `Visits (weighted)` = wt_visits))
  ggplot(d, aes(yr, wt_visits, color = level)) +
    geom_line(linewidth = 1) + geom_point(size = 2) +
    scale_color_manual(values = LVL_COLS, name = NULL) +
    yrx() + scale_y_continuous(limits = c(0, NA), labels = fmt) +
    labs(x = "Year", y = "Visits (national projection)") +
    th() + theme(legend.position = "bottom")
}
f_los_grp <- function() {
  d <- A$los |> filter(grp != "Other", n_inp > 0)
  addXL("C_los_grp", d |> transmute(Group = as.character(grp), `n inpatient` = n_inp, `Mean LOS (days)` = mean_los, `Median LOS` = median_los))
  ggplot(d, aes(reorder(grp, mean_los), mean_los, fill = grp)) + geom_col(width = .6) +
    geom_text(aes(label = paste0(mean_los, " d")), hjust = -.1, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$mean_los) * 1.2)) +
    labs(x = NULL, y = "Mean stay (days)") + th()
}
f_los_class <- function() {
  d <- A$los_class |> filter(n_inp > 0)
  addXL("C_los_class", d |> transmute(`Hospital class` = kelas_rs, `n inpatient` = n_inp, `Mean LOS` = mean_los, `Median LOS` = median_los))
  ggplot(d, aes(reorder(kelas_rs, mean_los), mean_los, fill = kelas_rs)) + geom_col(width = .62) +
    geom_text(aes(label = paste0(mean_los, " d")), hjust = -.1, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = colorRampPalette(COLS6)(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$mean_los) * 1.2)) +
    labs(x = NULL, y = "Mean stay (days)") + th()
}
f_setting <- function() {
  d <- A$setting_split
  addXL("C_setting", d |> transmute(Setting = setting, `Claims (weighted)` = wt))
  ggplot(d, aes(reorder(setting, wt), wt, fill = setting)) + geom_col(width = .5) +
    geom_text(aes(label = fmt(wt)), hjust = -.05, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c(NAVY, BLUE), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$wt) * 1.2), labels = fmt) +
    labs(x = NULL, y = "Claims (national projection)") + th()
}
f_own <- function() {
  d <- A$ownership |> filter(owner != "Other")
  addXL("C_ownership", d |> transmute(Ownership = owner, `Claims (weighted)` = wt))
  ggplot(d, aes(reorder(owner, wt), wt, fill = owner)) + geom_col(width = .5) +
    geom_text(aes(label = fmt(wt)), hjust = -.05, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c(TEAL, AMBER), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$wt) * 1.2), labels = fmt) +
    labs(x = NULL, y = "Claims (national projection)") + th()
}
f_igd <- function() {
  d <- A$emergency_year
  addXL("C_emergency_year", d |> transmute(Year = yr, `% via ED` = pct_igd))
  ggplot(d, aes(yr, pct_igd)) + geom_col(fill = ORANGE, width = .66) +
    geom_text(aes(label = paste0(pct_igd, "%")), vjust = -.5, size = 2.9, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$pct_igd) * 1.2)) +
    labs(x = "Year", y = "% via the emergency department") + th()
}
f_recur <- function() {
  d <- A$recurrence
  addXL("C_recurrence", d |> transmute(`Number of episodes` = band, `Patients (sample)` = n_pts, `%` = pct))
  ggplot(d, aes(band, n_pts, fill = band)) + geom_col(width = .66) +
    geom_text(aes(label = paste0(pct, "%")), vjust = -.5, size = 3, color = NAVY) +
    scale_fill_manual(values = colorRampPalette(c(BLUE, RED))(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$n_pts) * 1.12), labels = fmt) +
    labs(x = "Number of episodes", y = "Patients (sample)") + th()
}

# ---- D. referral ---------------------------------------------------------------------------------------------------------
f_refrate <- function() {
  d <- A$referral_rate_year
  addXL("D_referral_rate", d |> transmute(Year = yr, `% via FKTP` = pct_via_fktp))
  ggplot(d, aes(yr, pct_via_fktp)) + geom_line(color = NAVY, linewidth = 1) + geom_point(color = RED, size = 2.4) +
    geom_text(aes(label = paste0(pct_via_fktp, "%")), vjust = -.9, size = 2.9, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$pct_via_fktp) * 1.2)) +
    labs(x = "Year", y = "% with an FKTP referral") + th()
}
f_reftype <- function() {
  d <- A$referrer_type |> filter(perujuk != "Other") |> head(8)
  addXL("D_referrer_type", d |> transmute(Referrer = perujuk, `Claims (sample)` = raw, `%` = pct))
  ggplot(d, aes(reorder(perujuk, raw), raw, fill = perujuk)) + geom_col(width = .66) +
    geom_text(aes(label = paste0(pct, "%")), hjust = -.1, size = 3, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = colorRampPalette(COLS6)(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$raw) * 1.18), labels = fmt) +
    labs(x = NULL, y = "Claims (sample)") + th()
}
f_refgeo <- function() {
  g <- A$referral_geo
  d <- data.frame(Category = c("Within the same district/city", "Cross-district/city (within province)", "Cross-province"),
                  n = as.numeric(c(g$same_kab, g$cross_kab, g$cross_prov)))
  d$pct <- round(100 * d$n / sum(d$n), 1)
  addXL("D_referral_geo", d)
  ggplot(d, aes(reorder(Category, n), n, fill = Category)) + geom_col(width = .6) +
    geom_text(aes(label = paste0(pct, "%")), hjust = -.1, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c(TEAL, AMBER, RED), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$n) * 1.2), labels = fmt) +
    labs(x = NULL, y = "Claims (sample)") + th()
}
f_gate <- function() {
  rg <- A$ref_gate_setting |> filter(!is.na(pct_gate)) |>
    mutate(Setting = recode(lvl, out = "Outpatient (RJTL)", inp = "Inpatient (RITL)"))
  addXL("D_ref_gate_setting", rg |> transmute(Year = yr, Setting, `Episodes (sample)` = n, `With FKP02 link` = n_gate, `% with referral` = pct_gate))
  ggplot(rg, aes(yr, pct_gate, color = Setting, group = Setting)) +
    geom_line(linewidth = 1) + geom_point(size = 2.2) +
    geom_text(aes(label = formatC(pct_gate, format = "f", digits = 0)), vjust = -.7, size = 2.6, color = NAVY, show.legend = FALSE) +
    scale_color_manual(values = c("Outpatient (RJTL)" = TEAL, "Inpatient (RITL)" = RED), name = NULL) +
    yrx() + scale_y_continuous(limits = c(0, max(rg$pct_gate, na.rm = TRUE) * 1.25 + 1)) +
    labs(x = "Year", y = "% of episodes with a referral link") + th()
}

# ---- E. member-facility geography -----------------------------------------------------------------------------------------
f_mfgeo <- function() {
  d <- A$mf_geo_prov |> left_join(PROV_NAMES, by = "prov") |>
    filter(!is.na(prov_name)) |> arrange(desc(pct_same_kab)) |> head(20)
  addXL("E_mf_geo_prov", d |> transmute(Province = prov_name, Members = members, `% same district` = pct_same_kab))
  ggplot(d, aes(reorder(prov_name, pct_same_kab), pct_same_kab, fill = pct_same_kab)) + geom_col(width = .74) +
    geom_text(aes(label = paste0(pct_same_kab, "%")), hjust = -.1, size = 2.9, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_gradient(low = AMBER, high = NAVY, guide = "none") +
    scale_y_continuous(limits = c(0, 105)) +
    labs(x = NULL, y = "% in the district or city of residence") + th()
}
f_deserts <- function() {
  ed <- A$service_deserts |> filter(!is.na(prov_name) & !is.na(per_1000) & per_1000 > 0) |>
    arrange(per_1000) |> head(12)
  addXL("E_service_deserts", A$service_deserts |> filter(!is.na(prov_name) & !is.na(per_1000) & per_1000 > 0) |>
    transmute(Province = prov_name, Island = island, `Served (weighted)` = served_wt, `JKN members (weighted)` = member_wt,
      `Per 1000` = per_1000, `Ratio vs best` = ratio_vs_best, `Service desert` = desert))
  ggplot(ed, aes(reorder(prov_name, -per_1000), per_1000, fill = per_1000)) + geom_col(width = .72) +
    geom_text(aes(label = paste0(formatC(per_1000, format = "f", digits = 1), " (", formatC(ratio_vs_best, format = "f", digits = 1), "x)")),
      hjust = -.05, size = 2.7, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_gradient(low = RED, high = NAVY, guide = "none") +
    scale_y_continuous(limits = c(0, max(ed$per_1000) * 1.32)) +
    labs(x = NULL, y = "Patients served per 1,000 provincial JKN members") + th()
}

# ---- F. outcome --------------------------------------------------------------------------------------------------------------
f_cfr_grp <- function() {
  d <- A$cfr_by_grp |> filter(grp != "Other", n_inp > 0)
  addXL("F_cfr_grp", d |> transmute(Group = as.character(grp), `n inpatient` = n_inp, `n deaths` = n_death, `CFR %` = cfr_pct))
  ggplot(d, aes(reorder(grp, cfr_pct), cfr_pct, fill = grp)) + geom_col(width = .6) +
    geom_text(aes(label = paste0(cfr_pct, "%")), hjust = -.1, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$cfr_pct) * 1.25)) +
    labs(x = NULL, y = "Deaths per 100 inpatient episodes") + th()
}
f_cfr_age <- function() {
  d <- A$cfr_by_age |> filter(n_inp > 0)
  addXL("F_cfr_age", d |> transmute(Age = age_kat, `n inpatient` = n_inp, `n deaths` = n_death, `CFR %` = cfr_pct))
  d$age_kat <- factor(d$age_kat, levels = c("<18", "18-44", "45-64", ">=65"))        # ages in order on the chart; the data file keeps the engine order
  ggplot(d, aes(age_kat, cfr_pct, fill = age_kat)) + geom_col(width = .66) +
    geom_text(aes(label = paste0(cfr_pct, "%")), vjust = -.5, size = 3, color = NAVY) +
    scale_fill_manual(values = colorRampPalette(c(TEAL, RED))(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$cfr_pct) * 1.2)) +
    labs(x = "Age group", y = "Deaths per 100 inpatient episodes") + th()
}
f_mort_grp <- function() {
  d <- A$mort_by_grp
  addXL("F_mort_by_grp", d |> transmute(Group = grp2, `Patients (sample)` = n_pts, `Deaths (sample)` = deaths, `Mortality %` = mort_pct))
  ggplot(d, aes(reorder(grp2, mort_pct), mort_pct, fill = grp2)) + geom_col(width = .55) +
    geom_text(aes(label = paste0(mort_pct, "%")), hjust = -.1, size = 3.4, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c("Pyelonephritis / upper UTI" = RED, "Lower / unspecified UTI" = BLUE), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$mort_pct) * 1.25)) +
    labs(x = NULL, y = "Deaths per 100 patients") + th()
}
f_mort_year <- function() {
  d <- A$mort_pstv18 |> filter(dyear >= 2015 & dyear <= 2024)
  addXL("F_mort_year", d |> transmute(Year = dyear, `Deaths (sample)` = raw_deaths, `Deaths (weighted)` = wt_deaths))
  ggplot(d, aes(dyear, wt_deaths)) + geom_col(fill = GREY, width = .66) +
    geom_text(aes(label = fmt(wt_deaths)), vjust = -.5, size = 2.8, color = NAVY) +
    scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4))) +
    scale_y_continuous(limits = c(0, max(d$wt_deaths) * 1.13), labels = fmt) +
    labs(x = "Year of death", y = "Deaths (national projection)") + th()
}

# ---- G. comorbidity ----------------------------------------------------------------------------------------------------------
f_comorbid <- function() {
  d <- A$comorbid
  addXL("G_comorbid", d |> transmute(Comorbidity = komorbid, `Patients (sample)` = n_pts, `% of UTI patients with a hospital claim` = pct))
  ggplot(d, aes(reorder(komorbid, n_pts), n_pts, fill = komorbid)) + geom_col(width = .7) +
    geom_text(aes(label = paste0(pct, "%")), hjust = -.1, size = 3, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = colorRampPalette(COLS6)(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$n_pts) * 1.18), labels = fmt) +
    labs(x = NULL, y = "Patients (sample)") + th()
}
f_comorbid_count <- function() {
  d <- A$comorbid_count
  addXL("G_comorbid_count", d |> transmute(`Number of comorbidities` = n_komorbid, `Patients (sample)` = n_pts, `% of UTI patients with a hospital claim` = pct))
  ggplot(d, aes(n_komorbid, n_pts, fill = n_komorbid)) + geom_col(width = .62) +
    geom_text(aes(label = paste0(pct, "%")), vjust = -.5, size = 3, color = NAVY) +
    scale_fill_manual(values = colorRampPalette(c(TEAL, RED))(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$n_pts) * 1.12), labels = fmt) +
    labs(x = "Number of comorbidities", y = "Patients (sample)") + th()
}

# ---- H. cost (FKL48) -----------------------------------------------------------------------------------------------------------
f_cost_year <- function() {
  d <- A$cost_year
  addXL("H_cost_year", d |> transmute(Year = yr, `National-projection spending (billion Rp)` = total_bil_idr,
    `Raw in-sample spending (billion Rp)` = cost_bil_insample, `Mean cost/claim (Rp)` = mean_cost, `Median (Rp)` = median_cost))
  ggplot(d, aes(yr, total_bil_idr)) + geom_col(fill = NAVY, width = .66) +
    geom_text(aes(label = bnf(total_bil_idr)), vjust = -.6, size = 2.9, color = NAVY) +
    yrx() + scale_y_continuous(limits = c(0, max(d$total_bil_idr) * 1.13), labels = bnf) +
    labs(x = "Year", y = "Billion Rp (national projection)") + th()
}
f_cost_meanmed <- function() {
  d <- A$cost_year |> select(yr, mean_cost, median_cost) |>
    tidyr::pivot_longer(c(mean_cost, median_cost), names_to = "stat", values_to = "val") |>
    mutate(stat = recode(stat, mean_cost = "Mean", median_cost = "Median"))
  ggplot(d, aes(yr, val / 1e6, color = stat)) + geom_line(linewidth = 1) + geom_point(size = 2) +
    scale_color_manual(values = c(Mean = RED, Median = BLUE), name = NULL) +
    yrx() + scale_y_continuous(limits = c(0, NA)) +
    labs(x = "Year", y = "Million Rp per claim") +
    th() + theme(legend.position = "bottom")
}
f_cost_setting <- function() {
  d <- A$cost_setting
  addXL("H_cost_setting", d |> transmute(Category = kategori, `Total (billion Rp)` = total_bil_idr, `Mean/claim (Rp)` = mean_cost))
  ggplot(d, aes(reorder(kategori, total_bil_idr), total_bil_idr, fill = kategori)) + geom_col(width = .62) +
    geom_text(aes(label = bnf(total_bil_idr)), hjust = -.05, size = 3.1, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c(RED, AMBER, BLUE), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$total_bil_idr) * 1.2), labels = bnf) +
    labs(x = NULL, y = "Billion Rp") + th()
}
f_cost_grp <- function() {
  d <- A$cost_by_grp |> filter(grp != "Other")
  addXL("H_cost_grp", d |> transmute(Group = as.character(grp), `Total (billion Rp)` = total_bil_idr, `Mean/claim (Rp)` = mean_cost, `Median (Rp)` = median_cost))
  ggplot(d, aes(reorder(grp, total_bil_idr), total_bil_idr, fill = grp)) + geom_col(width = .6) +
    geom_text(aes(label = bnf(total_bil_idr)), hjust = -.05, size = 3.1, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$total_bil_idr) * 1.2), labels = bnf) +
    labs(x = NULL, y = "Billion Rp") + th()
}
f_cbg <- function() {
  d <- A$cbg_top |> head(12)
  addXL("H_cbg_top", d |> transmute(`INA-CBG` = cbg, `Claims (sample)` = n_claims, `Total (billion Rp)` = total_bil_idr, `Mean (Rp)` = mean_cost))
  ggplot(d, aes(reorder(stringr::str_trunc(cbg, 42), total_bil_idr), total_bil_idr, fill = total_bil_idr)) +
    geom_col(width = .74) +
    geom_text(aes(label = bnf(total_bil_idr)), hjust = -.05, size = 2.8, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_gradient(low = BLUE, high = NAVY, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$total_bil_idr) * 1.22), labels = bnf) +
    labs(x = NULL, y = "Billion Rp") + th()
}
f_pareto <- function() {
  d <- A$pareto |> mutate(lab = paste0("Top ", top_pct, "%"))
  addXL("H_pareto", A$pareto |> transmute(`Top % of patients (highest cost)` = top_pct, `% of total spending` = spend_share))
  ggplot(d, aes(reorder(lab, top_pct), spend_share, fill = lab)) + geom_col(width = .6) +
    geom_text(aes(label = paste0(spend_share, "%")), vjust = -.5, size = 3.2, color = NAVY) +
    scale_fill_manual(values = colorRampPalette(c(AMBER, RED))(nrow(d)), guide = "none") +
    scale_y_continuous(limits = c(0, 100)) +
    labs(x = NULL, y = "% of total spending") + th()
}
f_unit <- function() {
  uc <- A$unit_cost_grp |> filter(grp != "Other", setting == "Inpatient")
  addXL("H_unit_cost_grp", A$unit_cost_grp |> filter(grp != "Other") |>
    transmute(Group = as.character(grp), Setting = setting, `Claims (sample)` = n_claims,
      `Mean (Rp)` = mean_cost, `Median (Rp)` = median_cost, `P90 (Rp)` = p90_cost))
  ggplot(uc, aes(reorder(grp, mean_cost), mean_cost / 1e6, fill = grp)) + geom_col(width = .6) +
    geom_text(aes(label = paste0("Rp ", formatC(mean_cost / 1e6, format = "f", digits = 1), " m")), hjust = -.05, size = 3, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(uc$mean_cost / 1e6) * 1.28)) +
    labs(x = NULL, y = "Mean cost per claim (million Rp)") + th()
}

# ---- I. equity -----------------------------------------------------------------------------------------------------------------
f_sex_rate <- function() {
  d <- A$ses_gradient_sex
  addXL("I_sex_rate", d |> transmute(`Sex` = sex_lab, `UTI patients (weighted)` = uti_wt, `Rate per 1000 members` = rate_per1000))
  ggplot(d, aes(reorder(sex_lab, rate_per1000), rate_per1000, fill = sex_lab)) + geom_col(width = .5) +
    geom_text(aes(label = rate_per1000), hjust = -.15, size = 3.6, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = SEX_COLS, guide = "none") +
    scale_y_continuous(limits = c(0, max(d$rate_per1000) * 1.2)) +
    labs(x = NULL, y = "Per 1,000 members") + th()
}
f_seg_rate <- function() {
  d <- A$ses_gradient |> filter(!is.na(segmen))
  addXL("I_seg_rate", d |> transmute(Segment = segmen, PBI = pbi, `UTI patients (weighted)` = uti_wt, `Rate per 1000` = rate_per1000))
  ggplot(d, aes(reorder(segmen, rate_per1000), rate_per1000, fill = pbi)) + geom_col(width = .66) +
    geom_text(aes(label = rate_per1000), hjust = -.1, size = 3.2, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c("PBI (subsidised)" = TEAL, "Non-PBI" = AMBER), name = NULL) +
    scale_y_continuous(limits = c(0, max(d$rate_per1000) * 1.2)) +
    labs(x = NULL, y = "Per 1,000 members") +
    th() + theme(legend.position = "bottom")
}
f_prov_rate <- function() {
  d <- A$served_rate_prov |> head(20)
  addXL("I_prov_rate", A$served_rate_prov |> transmute(Province = prov_name, Island = island, `UTI patients (weighted)` = uti_wt, `Rate per 100k` = rate_per100k))
  ggplot(d, aes(reorder(prov_name, rate_per100k), rate_per100k, fill = island)) + geom_col(width = .74) +
    geom_text(aes(label = fmt(rate_per100k)), hjust = -.1, size = 2.8, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = colorRampPalette(COLS6)(length(unique(d$island))), name = NULL) +
    scale_y_continuous(limits = c(0, max(d$rate_per100k) * 1.18), labels = fmt) +
    labs(x = NULL, y = "Per 100,000 members") +
    th() + theme(legend.position = "bottom")
}
f_repr <- function() {
  d <- A$repr_index |> filter(char %in% c("Sex", "Age group", "Segment (Membership)")) |>
    mutate(lab = paste0(level)) |> arrange(desc(repr))
  addXL("I_repr_index", d |> transmute(Characteristic = char, Level = level, `% UTI cohort` = Overall, `% General population` = GeneralPop, `Representation index` = repr))
  ggplot(d, aes(reorder(lab, repr), repr, fill = repr > 1)) + geom_col(width = .7) +
    geom_hline(yintercept = 1, linetype = "dashed", color = GREY) +
    geom_text(aes(label = repr), hjust = -.15, size = 2.9, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c(`TRUE` = RED, `FALSE` = BLUE), guide = "none") +
    scale_y_continuous(limits = c(0, max(d$repr) * 1.18)) +
    labs(x = NULL, y = "Representation index") + th()
}
f_ses <- function() {
  sg <- A$ses_gradient_test$table
  addXL("I_ses_gradient_test", sg |> transmute(Segment = seg, `Sample` = n, `% ever inpatient` = pct_pos))
  ggplot(sg, aes(reorder(seg, pct_pos), pct_pos, fill = seg)) + geom_col(width = .66) +
    geom_text(aes(label = paste0(pct_pos, "%")), hjust = -.08, size = 3, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = colorRampPalette(COLS6)(nrow(sg)), guide = "none") +
    scale_y_continuous(limits = c(0, max(sg$pct_pos) * 1.2)) +
    labs(x = NULL, y = "% of patients ever hospitalised (weighted)") + th()
}
ci_data <- function() {
  data.frame(Measure = c("CI utilisation (visits)", "CI ever inpatient", "CI pyelonephritis (upper-tract)"),
             CI = c(A$ci_visits$CI, A$ci_inp$CI, A$ci_pyelo$CI)) |> filter(!is.na(CI))
}
f_ci <- function() {
  cid <- ci_data()
  addXL("I_concentration_index", cid)
  ggplot(cid, aes(reorder(Measure, CI), CI, fill = CI > 0)) + geom_col(width = .6) +
    geom_hline(yintercept = 0, linetype = "dashed", color = GREY) +
    geom_text(aes(label = formatC(CI, format = "f", digits = 3), hjust = ifelse(CI > 0, -0.2, 1.2)), size = 3, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c(`TRUE` = RED, `FALSE` = BLUE), name = NULL,
      labels = c(`TRUE` = "Pro-rich (CI>0)", `FALSE` = "Pro-poor (CI<0)")) +
    scale_y_continuous(expand = expansion(mult = c(.18, .18))) +
    labs(x = NULL, y = "Concentration index (CI)") + th() + theme(legend.position = "bottom")
}
f_agestd <- function() {
  asg <- A$age_std_seg |> filter(!is.na(std_ratio), group != "Missing")
  addXL("I_age_std_seg", asg |> transmute(Segment = group, `Patients (weighted)` = crude_n, `Age-std ratio` = std_ratio))
  ggplot(asg, aes(reorder(group, std_ratio), std_ratio, fill = std_ratio > 1)) + geom_col(width = .66) +
    geom_hline(yintercept = 1, linetype = "dashed", color = GREY) +
    geom_text(aes(label = formatC(std_ratio, format = "f", digits = 2), hjust = ifelse(std_ratio > 1, -0.2, 1.2)), size = 3, color = NAVY) +
    coord_flip(clip = "off") + scale_fill_manual(values = c(`TRUE` = RED, `FALSE` = BLUE), name = NULL,
      labels = c(`TRUE` = "Above cohort composition", `FALSE` = "Below cohort composition")) +
    scale_y_continuous(expand = expansion(mult = c(0, .16))) +
    labs(x = NULL, y = "Age-standardised ratio (cohort = 1)") + th() + theme(legend.position = "bottom")
}
