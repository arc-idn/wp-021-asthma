# Step 10. Every number quoted in the text of the paper, registered once from the tables of the analysis (A, RK, SENS) and from the sources cited. The text
# prints the numbers from the register (N$key$text); no number of the analysis is typed by hand. Reads A, RK, SENS and pt (R/06_load.R) and the helpers of
# R/08_text_helpers.R; writes the register to outputs/_numbers.csv at the end of the render (write_numbers()).

reg <- function(key, value, text = NULL) { if (is.null(text)) text <- fx(value, 0); invisible(num(key, value, text)) }
YR <- 2015:2024
yv <- function(df, col, y, ycol = "yr") df[[col]][df[[ycol]] == y]
idr <- function(x) paste0("IDR ", fx(x, 0))
mil <- function(x, d = 2) paste0(fx(x / 1e6, d), " million")
bil <- function(x, d = 1) fx(x, d)

# ---- cohort and data ------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
reg("n_members", cf$member_cohort); reg("n_hosp_members", cf$any_fkrtl_claim); reg("n_cohort", cf$analytic_cohort); reg("n_fkrtl_pts", cf$ast_dx_pts)
reg("n_fktp_pts", cf$fktp_ast_pts); reg("n_j46_hosp", cf$j46_pts); reg("n_exac_pts", cf$exac_pts)
reg("wt_cohort", sum(pt$w)); reg("wt_members", A$table1_n$wt[4]); reg("n_members_sample", A$table1_n$raw[4])
reg("share_hosp_members", 100 * cf$any_fkrtl_claim / cf$member_cohort, pcx(100 * cf$any_fkrtl_claim / cf$member_cohort))
reg("share_fkrtl_pts", 100 * cf$ast_dx_pts / cf$analytic_cohort, pcx(100 * cf$ast_dx_pts / cf$analytic_cohort))
reg("share_exac_of_hosp", 100 * cf$exac_pts / cf$ast_dx_pts, pcx(100 * cf$exac_pts / cf$ast_dx_pts))
reg("n_fktp_rows", sum(A$fktp_dx$raw))
st <- A$strata_patient
reg("n_j45_pts", st$raw[grepl("J45", st$grp)]); reg("n_j46_pts", st$raw[grepl("J46", st$grp)])
reg("pct_j46_pts", st$pct_w[grepl("J46", st$grp)], pcx(st$pct_w[grepl("J46", st$grp)]))
reg("n_claims_hosp", SENS$dx_field$claims[1]); reg("n_claims_out", SENS$dx_field$claims[2]); reg("n_claims_inp", SENS$dx_field$claims[3])
reg("pct_claims_inp", 100 * SENS$dx_field$claims[3] / SENS$dx_field$claims[1], pcx(100 * SENS$dx_field$claims[3] / SENS$dx_field$claims[1]))
reg("pct_claims_out", 100 * SENS$dx_field$claims[2] / SENS$dx_field$claims[1], pcx(100 * SENS$dx_field$claims[2] / SENS$dx_field$claims[1]))
reg("n_unknown_demog", SENS$unknown_demog$n); reg("pct_unknown_demog", 100 * SENS$unknown_demog$n / nrow(pt), pcx(100 * SENS$unknown_demog$n / nrow(pt)))
fy <- SENS$fields_year
reg("empty_main_2015", yv(fy, "pct_empty_main", 2015), pcx(yv(fy, "pct_empty_main", 2015), 0)); reg("empty_main_2017", yv(fy, "pct_empty_main", 2017), pcx(yv(fy, "pct_empty_main", 2017)))
reg("empty_main_2018", yv(fy, "pct_empty_main", 2018), pcx(yv(fy, "pct_empty_main", 2018))); reg("empty_main_2019", yv(fy, "pct_empty_main", 2019), pcx(yv(fy, "pct_empty_main", 2019), 0))
reg("order_differ", SENS$order$differ); reg("order_claims", SENS$order$claims)

# ---- RQ1: patients served ----------------------------------------------------------------------------------------------------------
py <- A$prev_year_total; sr <- A$served_rate_year
for (y in YR) { reg(paste0("y", y), yv(py, "wt_pts", y)); reg(paste0("raw", y), yv(py, "raw_pts", y)); reg(paste0("rate", y), yv(sr, "rate_per100k", y), fx(yv(sr, "rate_per100k", y), 1)) }
reg("fold_24_15", yv(py, "wt_pts", 2024) / yv(py, "wt_pts", 2015), fx(yv(py, "wt_pts", 2024) / yv(py, "wt_pts", 2015), 2))
reg("fold_24_19", yv(py, "wt_pts", 2024) / yv(py, "wt_pts", 2019), fx(yv(py, "wt_pts", 2024) / yv(py, "wt_pts", 2019), 2))
reg("fall_2020", 100 * (1 - yv(py, "wt_pts", 2020) / yv(py, "wt_pts", 2019)), pcx(100 * (1 - yv(py, "wt_pts", 2020) / yv(py, "wt_pts", 2019))))
reg("fall_2021", 100 * (1 - yv(py, "wt_pts", 2021) / yv(py, "wt_pts", 2019)), pcx(100 * (1 - yv(py, "wt_pts", 2021) / yv(py, "wt_pts", 2019))))
reg("gain_23_19", 100 * (yv(py, "wt_pts", 2023) / yv(py, "wt_pts", 2019) - 1), pcx(100 * (yv(py, "wt_pts", 2023) / yv(py, "wt_pts", 2019) - 1)))
reg("gain_24_19", 100 * (yv(py, "wt_pts", 2024) / yv(py, "wt_pts", 2019) - 1), pcx(100 * (yv(py, "wt_pts", 2024) / yv(py, "wt_pts", 2019) - 1)))
reg("rate_peak_year", YR[which.max(sr$rate_per100k)], as.character(YR[which.max(sr$rate_per100k)])); reg("rate_peak", max(sr$rate_per100k), fx(max(sr$rate_per100k), 1))
reg("mem15", denom$jkn[1] / 1e6, fx(denom$jkn[1] / 1e6, 1)); reg("mem24", jkn24 / 1e6, fx(jkn24 / 1e6, 1))
reg("mem_fold", jkn24 / denom$jkn[1], fx(jkn24 / denom$jkn[1], 2))
inc <- A$incidence
for (y in 2016:2024) reg(paste0("inc", y), yv(inc, "wt_new", y))
reg("share_new24", 100 * yv(inc, "wt_new", 2024) / yv(py, "wt_pts", 2024), pcx(100 * yv(inc, "wt_new", 2024) / yv(py, "wt_pts", 2024)))
pg <- A$prev_year
j46y <- function(y) 100 * pg$wt_pts[pg$yr == y & pg$grank == 1] / sum(pg$wt_pts[pg$yr == y])
reg("j46_share15", j46y(2015), pcx(j46y(2015))); reg("j46_share24", j46y(2024), pcx(j46y(2024))); reg("j46_share18", j46y(2018), pcx(j46y(2018)))
reg("j46_n24", pg$wt_pts[pg$yr == 2024 & pg$grank == 1])
stb <- A$stable_prev
reg("stable_n", A$stable_n); reg("stable16", yv(stb, "wt_pts", 2016)); reg("stable19", yv(stb, "wt_pts", 2019)); reg("stable21", yv(stb, "wt_pts", 2021)); reg("stable23", yv(stb, "wt_pts", 2023))
reg("stable_fall21", 100 * (1 - yv(stb, "wt_pts", 2021) / yv(stb, "wt_pts", 2019)), pcx(100 * (1 - yv(stb, "wt_pts", 2021) / yv(stb, "wt_pts", 2019))))

ad <- A$age_dist
for (k in ad$age_kat) reg(paste0("age_", gsub("[^0-9a-z]", "", gsub(">=", "ge", k))), ad$pct[ad$age_kat == k], pcx(ad$pct[ad$age_kat == k]))
reg("paed_pct", A$paed_share$pct, pcx(A$paed_share$pct)); reg("n_paed", A$paed_share$n_paed); reg("n_age_known", A$paed_share$n_all)
sx <- A$sex_dist
reg("female_pct", sx$pct[sx$sex_lab == "Female"], pcx(sx$pct[sx$sex_lab == "Female"])); reg("male_pct", sx$pct[sx$sex_lab == "Male"], pcx(sx$pct[sx$sex_lab == "Male"]))
as_ <- A$age_sex; asp <- function(a, s) as_$pct[as_$age_kat == a & as_$sex_lab == s]
reg("male_04", asp("0-4", "Male"), pcx(asp("0-4", "Male"))); reg("male_514", asp("5-14", "Male"), pcx(asp("5-14", "Male")))
reg("female_1544", asp("15-44", "Female"), pcx(asp("15-44", "Female"))); reg("female_4564", asp("45-64", "Female"), pcx(asp("45-64", "Female")))
reg("male_65", asp(">=65", "Male"), pcx(asp(">=65", "Male")))
gi <- A$geo_island; gp <- A$geo_prov |> filter(!is.na(prov))
isl <- function(i) gi$pct[gi$island == i]
reg("isl_java", isl("Java"), pcx(isl("Java"))); reg("isl_sumatra", isl("Sumatra"), pcx(isl("Sumatra"))); reg("isl_mp", isl("Maluku-Papua"), pcx(isl("Maluku-Papua")))
reg("top3_prov", sum(gp$pct[1:3]), pcx(sum(gp$pct[1:3]))); reg("prov1", gp$pct[1], pcx(gp$pct[1])); reg("prov2", gp$pct[2], pcx(gp$pct[2])); reg("prov3", gp$pct[3], pcx(gp$pct[3]))
reg("prov1_name", 0, gp$prov_name[1]); reg("prov2_name", 0, gp$prov_name[2]); reg("prov3_name", 0, gp$prov_name[3])
t1 <- A$table1; t1v <- function(ch, lv, col) t1[[col]][t1$char == ch & t1$level == lv]
reg("t1_female_gp", t1v("Sex", "Female", "GeneralPop"), pcx(t1v("Sex", "Female", "GeneralPop"))); reg("t1_04_gp", t1v("Age group", "0-4", "GeneralPop"), pcx(t1v("Age group", "0-4", "GeneralPop")))
reg("t1_04_ov", t1v("Age group", "0-4", "Overall"), pcx(t1v("Age group", "0-4", "Overall"))); reg("t1_1544_ov", t1v("Age group", "15-44", "Overall"), pcx(t1v("Age group", "15-44", "Overall")))
reg("t1_1544_gp", t1v("Age group", "15-44", "GeneralPop"), pcx(t1v("Age group", "15-44", "GeneralPop")))
reg("fktp_pbi_apbn", t1v("Membership segment", "PBI APBN (central-subsidised)", "FKTP"), pcx(t1v("Membership segment", "PBI APBN (central-subsidised)", "FKTP")))
reg("fkrtl_pbi_apbn", t1v("Membership segment", "PBI APBN (central-subsidised)", "FKRTL"), pcx(t1v("Membership segment", "PBI APBN (central-subsidised)", "FKRTL")))
reg("fktp_ppu", t1v("Membership segment", "PPU (wage earners)", "FKTP"), pcx(t1v("Membership segment", "PPU (wage earners)", "FKTP")))
reg("fkrtl_ppu", t1v("Membership segment", "PPU (wage earners)", "FKRTL"), pcx(t1v("Membership segment", "PPU (wage earners)", "FKRTL")))
reg("fktp_c3", t1v("Care class", "Class III", "FKTP"), pcx(t1v("Care class", "Class III", "FKTP"))); reg("fkrtl_c3", t1v("Care class", "Class III", "FKRTL"), pcx(t1v("Care class", "Class III", "FKRTL")))
reg("fktp_04", t1v("Age group", "0-4", "FKTP"), pcx(t1v("Age group", "0-4", "FKTP"))); reg("fkrtl_04", t1v("Age group", "0-4", "FKRTL"), pcx(t1v("Age group", "0-4", "FKRTL")))
reg("n_t1_fktp", A$table1_n$wt[1]); reg("n_t1_fkrtl", A$table1_n$wt[2])

# ---- RQ2: where the patients receive care ------------------------------------------------------------------------------------------
cv <- A$coverage
cvv <- function(g, col) cv[[col]][cv$grpc == g]
reg("cov_fktp_only", cvv("FKTP saja", "pct"), pcx(cvv("FKTP saja", "pct"))); reg("cov_fkrtl_only", cvv("FKRTL saja", "pct"), pcx(cvv("FKRTL saja", "pct")))
reg("cov_both", cvv("FKTP + FKRTL", "pct"), pcx(cvv("FKTP + FKRTL", "pct")))
reg("n_cov_fktp_only", cvv("FKTP saja", "raw")); reg("n_cov_fkrtl_only", cvv("FKRTL saja", "raw")); reg("n_cov_both", cvv("FKTP + FKRTL", "raw"))
ut <- A$util_year; uty <- function(l, y, col = "raw_visits") ut[[col]][ut$lvl == l & ut$yr == y]
reg("fktp24", uty("fktp", 2024)); reg("out24", uty("fkrtl_out", 2024)); reg("inp24", uty("fkrtl_inp", 2024))
reg("fktp15", uty("fktp", 2015)); reg("out15", uty("fkrtl_out", 2015)); reg("inp15", uty("fkrtl_inp", 2015))
reg("wfktp24", uty("fktp", 2024, "wt_visits")); reg("wout24", uty("fkrtl_out", 2024, "wt_visits")); reg("winp24", uty("fkrtl_inp", 2024, "wt_visits"))
reg("wout20", uty("fkrtl_out", 2020, "wt_visits")); reg("wout19", uty("fkrtl_out", 2019, "wt_visits"))
reg("out_fall20", 100 * (1 - uty("fkrtl_out", 2020, "wt_visits") / uty("fkrtl_out", 2019, "wt_visits")), pcx(100 * (1 - uty("fkrtl_out", 2020, "wt_visits") / uty("fkrtl_out", 2019, "wt_visits"))))
reg("fktp_fold", uty("fktp", 2024, "wt_visits") / uty("fktp", 2015, "wt_visits"), fx(uty("fktp", 2024, "wt_visits") / uty("fktp", 2015, "wt_visits"), 2))
reg("out_fold", uty("fkrtl_out", 2024, "wt_visits") / uty("fkrtl_out", 2015, "wt_visits"), fx(uty("fkrtl_out", 2024, "wt_visits") / uty("fkrtl_out", 2015, "wt_visits"), 2))
reg("inp_fold", uty("fkrtl_inp", 2024, "wt_visits") / uty("fkrtl_inp", 2015, "wt_visits"), fx(uty("fkrtl_inp", 2024, "wt_visits") / uty("fkrtl_inp", 2015, "wt_visits"), 2))
ow <- A$ownership; owv <- function(o) 100 * ow$raw[ow$owner == o] / sum(ow$raw)
reg("own_private", owv("Private"), pcx(owv("Private"))); reg("own_public", owv("Public"), pcx(owv("Public")))
ig <- A$emergency_year
reg("ed15", yv(ig, "pct_igd", 2015), pcx(yv(ig, "pct_igd", 2015))); reg("ed24", yv(ig, "pct_igd", 2024), pcx(yv(ig, "pct_igd", 2024))); reg("ed21", yv(ig, "pct_igd", 2021), pcx(yv(ig, "pct_igd", 2021)))
rr <- A$referral_rate_year
for (y in c(2016, 2017, 2018, 2019, 2020, 2024)) reg(paste0("ref", y), yv(rr, "pct_via_fktp", y), pcx(yv(rr, "pct_via_fktp", y)))
rt <- A$referrer_type; rtv <- function(p) rt$pct[rt$perujuk == p]
reg("refby_hosp", rtv("Hospital"), pcx(rtv("Hospital"))); reg("refby_puskesmas", rtv("Community Health Centre (Puskesmas)"), pcx(rtv("Community Health Centre (Puskesmas)")))
reg("refby_clinic", rtv("Primary Clinic"), pcx(rtv("Primary Clinic"))); reg("refby_gp", rtv("General Practitioner"), pcx(rtv("General Practitioner")))
reg("n_referrer", sum(rt$raw))
rg <- A$referral_geo; mf <- A$mf_geo
reg("ref_same", 100 * rg$same_kab / rg$tot, pcx(100 * rg$same_kab / rg$tot)); reg("ref_cross_kab", 100 * rg$cross_kab / rg$tot, pcx(100 * rg$cross_kab / rg$tot))
reg("ref_cross_prov", 100 * rg$cross_prov / rg$tot, pcx(100 * rg$cross_prov / rg$tot)); reg("mf_prov", mf$same_prov, pcx(mf$same_prov)); reg("mf_kab", mf$same_kab, pcx(mf$same_kab)); reg("n_mf", mf$tot)
fk <- A$fktp_dx; reg("fktp_j46_pct", 100 * fk$raw[fk$grank == 1] / sum(fk$raw), pcx(100 * fk$raw[fk$grank == 1] / sum(fk$raw)))

# ---- RQ3: lung-function tests and respiratory therapy (claims proxies) ---------------------------------------------------------------
reg("n_spiro", A$spiro_coverage$n_spiro); reg("pct_spiro", A$spiro_coverage$pct, pcx(A$spiro_coverage$pct))
reg("n_neb", A$resp_ther_coverage$n); reg("pct_neb", A$resp_ther_coverage$pct, pcx(A$resp_ther_coverage$pct))
spy <- A$spiro_year; nby <- A$resp_ther_year
reg("spiro17", yv(spy, "raw_spiro", 2017)); reg("spiro24", yv(spy, "raw_spiro", 2024)); reg("spiro_pts24", yv(spy, "raw_pts", 2024)); reg("neb17", yv(nby, "raw_neb", 2017)); reg("neb24", yv(nby, "raw_neb", 2024)); reg("neb_pts24", yv(nby, "raw_pts", 2024))
reg("spiro_per_pt24", yv(spy, "raw_pts", 2024) / yv(py, "raw_pts", 2024) * 100, pcx(yv(spy, "raw_pts", 2024) / yv(py, "raw_pts", 2024) * 100))
reg("neb_per_pt24", yv(nby, "raw_pts", 2024) / yv(py, "raw_pts", 2024) * 100, pcx(yv(nby, "raw_pts", 2024) / yv(py, "raw_pts", 2024) * 100))
reg("code_only_2016", yv(fy, "pct_code_only_pkg", 2016), pcx(yv(fy, "pct_code_only_pkg", 2016), 0))

# ---- RQ4: admissions, stay, return to hospital and death ------------------------------------------------------------------------------
ea <- A$exac_admit_year
for (y in c(2015, 2019, 2020, 2021, 2024)) { reg(paste0("adm_raw", y), yv(ea, "raw_adm", y)); reg(paste0("adm_w", y), yv(ea, "wt_adm", y)) }
reg("adm_fold", yv(ea, "wt_adm", 2024) / yv(ea, "wt_adm", 2015), fx(yv(ea, "wt_adm", 2024) / yv(ea, "wt_adm", 2015), 2))
reg("adm_per_pt24", yv(ea, "adm_per_pt", 2024), fx(yv(ea, "adm_per_pt", 2024), 2)); reg("adm_pts24", yv(ea, "raw_pts", 2024)); reg("adm_wpts24", yv(A$exac_prev_year, "wt_pts", 2024)); reg("adm_wpts15", yv(A$exac_prev_year, "wt_pts", 2015))
reg("adm_share_pts24", 100 * yv(A$exac_prev_year, "wt_pts", 2024) / yv(py, "wt_pts", 2024), pcx(100 * yv(A$exac_prev_year, "wt_pts", 2024) / yv(py, "wt_pts", 2024)))
reg("adm_share_pts15", 100 * yv(A$exac_prev_year, "wt_pts", 2015) / yv(py, "wt_pts", 2015), pcx(100 * yv(A$exac_prev_year, "wt_pts", 2015) / yv(py, "wt_pts", 2015)))
reg("adm_fall20", 100 * (1 - yv(ea, "wt_adm", 2020) / yv(ea, "wt_adm", 2019)), pcx(100 * (1 - yv(ea, "wt_adm", 2020) / yv(ea, "wt_adm", 2019))))
lo <- A$los; lov <- function(g, col) lo[[col]][lo$grp == g]
reg("los_j45", lov("Asthma (J45)", "mean_los"), fx(lov("Asthma (J45)", "mean_los"), 1)); reg("los_j46", lov("Status Asthmaticus (J46)", "mean_los"), fx(lov("Status Asthmaticus (J46)", "mean_los"), 1))
reg("los_med", lov("Asthma (J45)", "median_los"), fx(lov("Asthma (J45)", "median_los"), 0)); reg("los_q1", lov("Asthma (J45)", "q1"), fx(lov("Asthma (J45)", "q1"), 0)); reg("los_q3", lov("Asthma (J45)", "q3"), fx(lov("Asthma (J45)", "q3"), 0))
reg("n_los", sum(lo$n_inp)); reg("n_los_j46", lov("Status Asthmaticus (J46)", "n_inp"))
lc <- A$los_class; lcv <- function(k) lc$mean_los[lc$kelas_rs == k]
reg("los_A", lcv("Class A hospital"), fx(lcv("Class A hospital"), 1)); reg("los_B", lcv("Class B hospital"), fx(lcv("Class B hospital"), 1)); reg("los_C", lcv("Class C hospital"), fx(lcv("Class C hospital"), 1)); reg("los_D", lcv("Class D hospital"), fx(lcv("Class D hospital"), 1))
reg("n_class_A", lc$n_inp[lc$kelas_rs == "Class A hospital"]); reg("n_class_C", lc$n_inp[lc$kelas_rs == "Class C hospital"])
rd <- A$readmit; rdy <- A$readmit_year
reg("re30", rd$pct_30d, pcx(rd$pct_30d)); reg("re90", rd$pct_90d, pcx(rd$pct_90d)); reg("n_index", rd$n_index)
reg("re30_15", yv(rdy, "pct_30d", 2015), pcx(yv(rdy, "pct_30d", 2015))); reg("re30_24", yv(rdy, "pct_30d", 2024), pcx(yv(rdy, "pct_30d", 2024)))
ci <- A$cfr_inp; reg("cfr", ci$cfr_pct, pcx(ci$cfr_pct, 2)); reg("n_deaths", ci$n_death); reg("n_inp", ci$n_inp)
ca <- A$cfr_age; cav <- function(a) ca$cfr_pct[ca$age_band == a]
reg("cfr_04", cav("0-4"), pcx(cav("0-4"), 2)); reg("cfr_514", cav("5-14"), pcx(cav("5-14"), 2)); reg("cfr_1544", cav("15-44"), pcx(cav("15-44"), 2)); reg("cfr_4564", cav("45-64"), pcx(cav("45-64"), 2)); reg("cfr_65", cav(">=65"), pcx(cav(">=65"), 2))
reg("n_deaths_65", ca$n_death[ca$age_band == ">=65"]); reg("n_inp_65", ca$n_inp[ca$age_band == ">=65"]); reg("n_deaths_514", ca$n_death[ca$age_band == "5-14"])
cd <- merge(A$mort_inhosp, ut[ut$lvl == "fkrtl_inp", c("yr", "wt_visits")], by = "yr"); cd$cfr <- 100 * cd$wt_deaths / cd$wt_visits
reg("cfr_y_min", min(cd$cfr), pcx(min(cd$cfr), 2)); reg("cfr_y_max", max(cd$cfr), pcx(max(cd$cfr), 2)); reg("cfr_y_min_year", cd$yr[which.min(cd$cfr)], as.character(cd$yr[which.min(cd$cfr)])); reg("cfr_y_max_year", cd$yr[which.max(cd$cfr)], as.character(cd$yr[which.max(cd$cfr)]))
reg("cfr_y24", cd$cfr[cd$yr == 2024], pcx(cd$cfr[cd$yr == 2024], 2)); reg("dth_raw_min", min(cd$raw_deaths)); reg("dth_raw_max", max(cd$raw_deaths))
reg("cfr24_sample", A$y2024$cfr$cfr_pct, pcx(A$y2024$cfr$cfr_pct, 2)); reg("deaths24_sample", A$y2024$cfr$n_death)
reg("cfr_main", SENS$cfr_main, pcx(SENS$cfr_main, 2)); reg("cfr_sec", SENS$cfr_secondary, pcx(SENS$cfr_secondary, 2))
dxf <- SENS$dx_field
reg("inp_main", dxf$main[3]); reg("inp_sec", dxf$secondary_only[3]); reg("inp_sec_pct", dxf$pct_secondary_only[3], pcx(dxf$pct_secondary_only[3]))
reg("dth_main", dxf$deaths_main[3]); reg("dth_sec", dxf$deaths_secondary_only[3]); reg("all_sec", dxf$secondary_only[1]); reg("all_sec_pct", dxf$pct_secondary_only[1], pcx(dxf$pct_secondary_only[1]))
mo <- A$mort_overall; reg("n_dyear", mo$deaths_pstv18); reg("pct_dyear", mo$crude_pct, pcx(mo$crude_pct, 2))

# ---- RQ5: other diseases --------------------------------------------------------------------------------------------------------------------
cm <- A$comorbid; cmv <- function(k) cm$pct[grepl(k, cm$komorbid, fixed = TRUE)]; cmn <- function(k) cm$n_pts[grepl(k, cm$komorbid, fixed = TRUE)]
for (k in c("J00-06", "I10-15", "J12-18", "A15-19", "I20-25", "E10-14", "K21", "J30", "L20", "E66")) { reg(paste0("co_", gsub("-", "", k)), cmv(k), pcx(cmv(k))); reg(paste0("con_", gsub("-", "", k)), cmn(k)) }
sc <- SENS$comorb; scv <- function(k) sc$pct_hosp[grepl(k, sc$komorbid, fixed = TRUE)]
for (k in c("J00-06", "I10-15", "J12-18", "A15-19", "J30")) reg(paste0("coh_", gsub("-", "", k)), scv(k), pcx(scv(k)))
cc <- A$comorbid_count; ccv <- function(k) cc$pct[cc$n_komorbid == k]
reg("cc0", ccv("0"), pcx(ccv("0"))); reg("cc1", ccv("1"), pcx(ccv("1"))); reg("cc2", ccv("2"), pcx(ccv("2"))); reg("cc3", ccv("3+"), pcx(ccv("3+"))); reg("cc3n", cc$n_pts[cc$n_komorbid == "3+"])
reg("cc_unknown", SENS$count$unknown); reg("cc_known3", SENS$count$known_3plus); reg("n_hosp_pts", SENS$n_hosp_pts)
reg("cc_unknown_share", 100 * SENS$count$unknown / cc$n_pts[cc$n_komorbid == "3+"], pcx(100 * SENS$count$unknown / cc$n_pts[cc$n_komorbid == "3+"]))
reg("cc_known3_pct", 100 * SENS$count$known_3plus / SENS$n_hosp_pts, pcx(100 * SENS$count$known_3plus / SENS$n_hosp_pts))
tx <- A$top_sdx
for (i in 1:4) { reg(paste0("sdx", i, "_code"), 0, tx$code[i]); reg(paste0("sdx", i, "_n"), tx$n_claims[i]); reg(paste0("sdx", i, "_name"), 0, tolower(tx$name[i])) }

# ---- RQ6: spending --------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year
for (y in c(2015, 2019, 2020, 2021, 2024)) reg(paste0("cost", y), yv(cy, "total_bil_idr", y), fx(yv(cy, "total_bil_idr", y), 1))
reg("cost_total", A$cost_total_bil, fx(A$cost_total_bil, 1)); reg("cost_total_tn", A$cost_total_bil / 1000, fx(A$cost_total_bil / 1000, 2))
reg("cost_fold", yv(cy, "total_bil_idr", 2024) / yv(cy, "total_bil_idr", 2015), fx(yv(cy, "total_bil_idr", 2024) / yv(cy, "total_bil_idr", 2015), 2))
reg("cost24_tn", yv(cy, "total_bil_idr", 2024) / 1000, fx(yv(cy, "total_bil_idr", 2024) / 1000, 2))
reg("n_paid", sum(cy$n_claims)); reg("claim_med24", yv(cy, "median_cost", 2024), idr(yv(cy, "median_cost", 2024))); reg("claim_mean24", yv(cy, "mean_cost", 2024), idr(yv(cy, "mean_cost", 2024)))
cs <- A$cost_setting
reg("cost_inp", cs$total_bil_idr[grepl("npatient", cs$kategori)], fx(cs$total_bil_idr[grepl("npatient", cs$kategori)], 1)); reg("cost_out", cs$total_bil_idr[grepl("utpatient", cs$kategori)], fx(cs$total_bil_idr[grepl("utpatient", cs$kategori)], 1))
reg("cost_inp_share", 100 * cs$total_bil_idr[grepl("npatient", cs$kategori)] / sum(cs$total_bil_idr), pcx(100 * cs$total_bil_idr[grepl("npatient", cs$kategori)] / sum(cs$total_bil_idr)))
reg("cost_inp_mean", cs$mean_cost[grepl("npatient", cs$kategori)], idr(cs$mean_cost[grepl("npatient", cs$kategori)])); reg("cost_out_mean", cs$mean_cost[grepl("utpatient", cs$kategori)], idr(cs$mean_cost[grepl("utpatient", cs$kategori)]))
reg("cost_ratio", cs$mean_cost[grepl("npatient", cs$kategori)] / cs$mean_cost[grepl("utpatient", cs$kategori)], fx(cs$mean_cost[grepl("npatient", cs$kategori)] / cs$mean_cost[grepl("utpatient", cs$kategori)], 1))
reg("cost_inp_claims_pct", 100 * cs$n_claims[grepl("npatient", cs$kategori)] / sum(cs$n_claims), pcx(100 * cs$n_claims[grepl("npatient", cs$kategori)] / sum(cs$n_claims)))
cb <- A$cbg_top
cbd <- rc(str_to_title(cb$cbg), display_map)
reg("cbg1_name", 0, tolower(cbd[1])); reg("cbg1_bil", cb$total_bil_idr[1], fx(cb$total_bil_idr[1], 1)); reg("cbg1_share", 100 * cb$total_bil_idr[1] / A$cost_total_bil, pcx(100 * cb$total_bil_idr[1] / A$cost_total_bil))
reg("cbg2_name", 0, tolower(cbd[2])); reg("cbg2_bil", cb$total_bil_idr[2], fx(cb$total_bil_idr[2], 1)); reg("cbg3_name", 0, tolower(cbd[3])); reg("cbg3_bil", cb$total_bil_idr[3], fx(cb$total_bil_idr[3], 1))
reg("cbg2_n", cb$n_claims[2]); reg("cbg2_mean", cb$mean_cost[2], idr(cb$mean_cost[2])); reg("cbg1_n", cb$n_claims[1]); reg("cbg1_mean", cb$mean_cost[1], idr(cb$mean_cost[1]))
cbi <- cb |> filter(grepl("^[0-9]+$", cbg)); reg("cbg_unnamed_n", nrow(cbi)); reg("cbg_unnamed_bil", sum(cbi$total_bil_idr), fx(sum(cbi$total_bil_idr), 1))
pa <- A$pareto; pav <- function(p) pa$spend_share[pa$top_pct == p]
reg("par1", pav(1), pcx(pav(1))); reg("par5", pav(5), pcx(pav(5))); reg("par10", pav(10), pcx(pav(10))); reg("par20", pav(20), pcx(pav(20)))
cii <- A$cost_inp_year; reg("inp_mean24", yv(cii, "mean_cost", 2024), idr(yv(cii, "mean_cost", 2024))); reg("inp_mean15", yv(cii, "mean_cost", 2015), idr(yv(cii, "mean_cost", 2015)))

# ---- RQ7: equity -----------------------------------------------------------------------------------------------------------------------------
se <- A$ses_gradient; sev <- function(k) se$rate_per1000[grepl(k, se$segmen, fixed = TRUE)]
reg("seg_ppu", sev("PPU"), fx(sev("PPU"), 1)); reg("seg_pbpu", sev("PBPU"), fx(sev("PBPU"), 1)); reg("seg_nw", sev("Non-worker"), fx(sev("Non-worker"), 1)); reg("seg_apbn", sev("APBN"), fx(sev("APBN"), 1)); reg("seg_apbd", sev("APBD"), fx(sev("APBD"), 1))
reg("seg_ratio", sev("PPU") / sev("APBD"), fx(sev("PPU") / sev("APBD"), 1))
si <- A$served_rate_island |> filter(island != "Unknown"); siv <- function(i) si$rate_per100k[si$island == i]
reg("sri_bali", siv("Bali-Nusra"), fx(siv("Bali-Nusra"), 0)); reg("sri_sumatra", siv("Sumatra"), fx(siv("Sumatra"), 0)); reg("sri_kal", siv("Kalimantan"), fx(siv("Kalimantan"), 0)); reg("sri_java", siv("Java"), fx(siv("Java"), 0))
reg("sri_sulawesi", siv("Sulawesi"), fx(siv("Sulawesi"), 0)); reg("sri_mp", siv("Maluku-Papua"), fx(siv("Maluku-Papua"), 0))
sp <- A$served_rate_prov |> filter(!grepl("nknown", prov_name)); nsp <- nrow(sp)
reg("n_prov_rate", nsp); for (i in 1:5) { reg(paste0("spr", i, "_name"), 0, sp$prov_name[i]); reg(paste0("spr", i), sp$rate_per100k[i]) }
reg("spr_last_name", 0, sp$prov_name[nsp]); reg("spr_last", sp$rate_per100k[nsp]); reg("spr_last2_name", 0, sp$prov_name[nsp - 1]); reg("spr_last2", sp$rate_per100k[nsp - 1])
reg("spr_ratio", sp$rate_per100k[1] / sp$rate_per100k[nsp], fx(sp$rate_per100k[1] / sp$rate_per100k[nsp], 1))
reg("spr_median", median(sp$rate_per100k), fx(median(sp$rate_per100k), 0))
ri <- A$repr_index; riv <- function(ch, lv) ri$repr[ri$char == ch & ri$level == lv]
reg("ri_04", riv("Age group", "0-4"), fx(riv("Age group", "0-4"), 2)); reg("ri_1544", riv("Age group", "15-44"), fx(riv("Age group", "15-44"), 2)); reg("ri_ppu", riv("Membership segment", "PPU (wage earners)"), fx(riv("Membership segment", "PPU (wage earners)"), 2))
reg("ri_apbn", riv("Membership segment", "PBI APBN (central-subsidised)"), fx(riv("Membership segment", "PBI APBN (central-subsidised)"), 2)); reg("ri_apbd", riv("Membership segment", "PBI APBD (local-subsidised)"), fx(riv("Membership segment", "PBI APBD (local-subsidised)"), 2))
reg("ri_pbpu", riv("Membership segment", "PBPU (self-paying)"), fx(riv("Membership segment", "PBPU (self-paying)"), 2)); reg("ri_c2", riv("Care class", "Class II"), fx(riv("Care class", "Class II"), 2)); reg("ri_c3", riv("Care class", "Class III"), fx(riv("Care class", "Class III"), 2))
reg("ri_female", riv("Sex", "Female"), fx(riv("Sex", "Female"), 2))

# ---- RQ8: community prevalence ------------------------------------------------------------------------------------------------------------
r18 <- RK$r2018; r23 <- RK$r2023
reg("rk18", r18$prev_all, pcx(r18$prev_all, 2)); reg("rk23", r23$prev_all, pcx(r23$prev_all, 2)); reg("rk18_n", r18$n_cases, mil(r18$n_cases)); reg("rk23_n", r23$n_cases, mil(r23$n_cases))
reg("rk18_raw", r18$n_raw); reg("rk23_raw", r23$n_raw)
reg("served_vs_rk", 100 * yv(py, "wt_pts", 2024) / r23$n_cases, pcx(100 * yv(py, "wt_pts", 2024) / r23$n_cases, 0)); reg("rk_over_served", r23$n_cases / yv(py, "wt_pts", 2024), fx(r23$n_cases / yv(py, "wt_pts", 2024), 1))
reg("rate24_pct", yv(sr, "rate_per100k", 2024) / 1000, pcx(yv(sr, "rate_per100k", 2024) / 1000, 2))
rkab <- function(r, a) r$ageband$prev[r$ageband$ab == a]
reg("rk23_65", rkab(r23, ">=65"), pcx(rkab(r23, ">=65"))); reg("rk23_04", rkab(r23, "0-4"), pcx(rkab(r23, "0-4"))); reg("rk18_65", rkab(r18, ">=65"), pcx(rkab(r18, ">=65"))); reg("rk18_1544", rkab(r18, "15-44"), pcx(rkab(r18, "15-44")))
reg("rk23_1544", rkab(r23, "15-44"), pcx(rkab(r23, "15-44"))); reg("rk23_514", rkab(r23, "5-14"), pcx(rkab(r23, "5-14")))
reg("rk23_f", r23$sex$prev[r23$sex$sex == "Perempuan"], pcx(r23$sex$prev[r23$sex$sex == "Perempuan"], 2)); reg("rk23_m", r23$sex$prev[r23$sex$sex == "Laki-laki"], pcx(r23$sex$prev[r23$sex$sex == "Laki-laki"], 2))
reg("rk23_urb", r23$urb$prev[r23$urb$urb == "Perkotaan"], pcx(r23$urb$prev[r23$urb$urb == "Perkotaan"], 2)); reg("rk23_rur", r23$urb$prev[r23$urb$urb == "Perdesaan"], pcx(r23$urb$prev[r23$urb$urb == "Perdesaan"], 2))
reg("rk18_urb", r18$urb$prev[r18$urb$urb == "Perkotaan"], pcx(r18$urb$prev[r18$urb$urb == "Perkotaan"], 2)); reg("rk18_rur", r18$urb$prev[r18$urb$urb == "Perdesaan"], pcx(r18$urb$prev[r18$urb$urb == "Perdesaan"], 2))
reg("rk23_paed", r23$paed$prev, pcx(r23$paed$prev, 2)); reg("rk23_adult", r23$paed$adult, pcx(r23$paed$adult, 2)); reg("rk18_paed", r18$paed$prev, pcx(r18$paed$prev, 2)); reg("rk18_adult", r18$paed$adult, pcx(r18$paed$adult, 2))
rp <- r23$prov
for (i in 1:3) { reg(paste0("rkp", i, "_name"), 0, as.character(rp$prov[i])); reg(paste0("rkp", i), rp$prev[i], pcx(rp$prev[i], 2)) }
reg("rkp_last_name", 0, as.character(rp$prov[nrow(rp)])); reg("rkp_last", rp$prev[nrow(rp)], pcx(rp$prev[nrow(rp)], 2)); reg("rkp_n", nrow(rp))
reg("rk18_over_23", r18$prev_all - r23$prev_all, fx(r18$prev_all - r23$prev_all, 2))

# ---- sources cited (value as printed in the abstract of the source) -------------------------------------------------------------------
reg("gbd_crd", 544.9, "544.9 million"); reg("gbd_death", 3.9, "3.9 million"); reg("aaron_n", 613); reg("aaron_pct", 33.1, "33.1%"); reg("aaron_test_out", 43.8, "43.8%"); reg("aaron_test_in", 55.6, "55.6%")
reg("williams", 24, "24%"); reg("nwaru_over", 30, "30%"); reg("nwaru_hr", 2.35, "2.35"); reg("ekstrom_n", 15691); reg("ekstrom_re", 12, "12%"); reg("ekstrom_hr", 2.80, "2.80"); reg("ekstrom_ics", 60, "60%")
reg("rosano_n", 51); reg("rosano_pct", 72.5, "72.5%"); reg("reddel_red", 60, "60%"); reg("nug_fall", 27.8, "27.8%")

# ---- ten-year rate of all patients (Methods) -----------------------------------------------------------------------------------------
reg("tenyear_rate", sum(pt$w) / A$table1_n$wt[4] * 1e5, fx(sum(pt$w) / A$table1_n$wt[4] * 1e5, 0))
reg("cost_fall20", 100 * (1 - yv(cy, "total_bil_idr", 2020) / yv(cy, "total_bil_idr", 2019)), pcx(100 * (1 - yv(cy, "total_bil_idr", 2020) / yv(cy, "total_bil_idr", 2019))))
reg("wdeath_mean", SENS$w_death, fx(SENS$w_death, 0)); reg("wother_mean", SENS$w_other, fx(SENS$w_other, 0))
reg("share_adm_all", 100 * cf$exac_pts / cf$analytic_cohort, pcx(100 * cf$exac_pts / cf$analytic_cohort))
reg("cfr_w_all", 100 * sum(cd$wt_deaths) / sum(cd$wt_visits), pcx(100 * sum(cd$wt_deaths) / sum(cd$wt_visits), 2))
reg("j46_min", min(sapply(YR, j46y)), pcx(min(sapply(YR, j46y)))); reg("j46_max", max(sapply(YR, j46y)), pcx(max(sapply(YR, j46y))))
