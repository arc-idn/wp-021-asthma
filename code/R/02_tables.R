# NCD-I-01: tabulate locally cleaned raw rows, in published pillar order.
# SQL-side round() uses pg_round(); original R-side round() remains unchanged.
# No database access and no read of the archived reference bundle.
comorb_count_table <- function() {
  flags <- as.data.frame(lapply(COMORBID_PATTERNS[COMORBID_COUNT_KEYS], function(rx) as.integer(comorb_flags(rx, uppercase = FALSE))))
  flags$pid <- comorb_raw$PSTV01
  z <- flags |>
    group_by(pid) |>
    summarise(across(everything(), pg_max), .groups = "drop")
  z$ncc <- rowSums(as.data.frame(z[COMORBID_COUNT_KEYS]))
  z |>
    mutate(n_komorbid = case_when(ncc == 0 ~ "0", ncc == 1 ~ "1", ncc == 2 ~ "2", TRUE ~ "3+")) |>
    count(n_komorbid, name = "n_pts") |>
    arrange(n_komorbid) |>
    as.data.frame()
}
A <- list()
A$meta <- readRDS(file.path(DATA, "published_metadata.rds"))
A$meta$built <- as.character(Sys.time())
A$meta$mh_rows <- nrow(mh)
A$meta$mh_pids <- length(mhpid)
A$meta$case_pids <- ncase
A$meta$fktp_tabs <- fktp_tabs

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
A$cohort_flow <- (data.frame(member_cohort = n_distinct(raw_member$PSTV01), any_fkrtl_claim = n_distinct(all_fkrtl_ids$PSTV01), ast_dx_pts = n_distinct(mh$pid[is_true(mh$ast_strict & mh$src == "FKRTL" & !is.na(mh$code))]), j46_pts = n_distinct(mh$pid[is_true(mh$j46 & mh$src == "FKRTL")]), exac_pts = n_distinct(mh$pid[is_true(mh$exac)]), fktp_ast_pts = n_distinct(mh$pid[mh$src == "FKTP"]), analytic_cohort = length(mhpid)))

A$strata_patient <- pt |>
  count(grp, wt = w, name = "weighted") |>
  left_join(count(pt, grp, name = "raw"), by = "grp") |>
  mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |>
  arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
A$prev_year <- (mh |> group_by(pid, yr) |> summarise(w = pg_max(w), grank = min(grank), .groups = "drop") |> group_by(yr, grank) |> summarise(raw_pts = n(), wt_pts = pg_round(pg_sum(w)), .groups = "drop") |> arrange(yr, grank) |> as.data.frame()) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$prev_year_total <- A$prev_year |>
  group_by(yr) |>
  summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
A$incidence <- pt |>
  filter(first_yr >= INCIDENCE_FIRST) |>
  count(first_yr, wt = w, name = "wt_new") |>
  left_join(count(filter(pt, first_yr >= INCIDENCE_FIRST), first_yr, name = "raw_new"), by = "first_yr") |>
  rename(yr = first_yr)
## status asthmaticus (inpatient/J46) prevalent & incident per year
A$exac_prev_year <- (mh |> filter(exac) |> group_by(pid, yr) |> summarise(w = pg_max(w), .groups = "drop") |> group_by(yr) |> summarise(raw_pts = n(), wt_pts = pg_round(pg_sum(w)), .groups = "drop") |> arrange(yr) |> as.data.frame())
A$exac_admit_year <- (rtl |> group_by(yr) |> summarise(raw_adm = sum(is_true(exac)), wt_adm = pg_round(pg_sum(w[is_true(exac)])), raw_pts = n_distinct(pid[is_true(exac)]), .groups = "drop") |> arrange(yr) |> as.data.frame()) |>
  mutate(adm_per_pt = round(raw_adm / pmax(raw_pts, 1), 2))
A$geo_prov <- pt |>
  count(prov, wt = w, name = "wt_pts") |>
  left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
  left_join(prov_lu, by = "prov") |>
  mutate(
    prov_name = coalesce(prov_name, "Tidak diketahui"),
    island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)
  ) |>
  arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |>
  filter(island != "Tidak diketahui") |>
  group_by(island) |>
  summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |>
  arrange(desc(wt_pts))
A$district_prev <- pt |>
  filter(!is.na(kab)) |>
  count(kab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |>
  arrange(desc(wt_pts))
## stable cohort (debias accrual)
A$stable_prev <- (mh |> filter(pid %in% stable_pids) |> group_by(pid, yr) |> summarise(w = pg_max(w), .groups = "drop") |> group_by(yr) |> summarise(raw_pts = n(), wt_pts = pg_round(pg_sum(w)), .groups = "drop") |> arrange(yr) |> as.data.frame())
A$stable_n <- as.numeric((data.frame(n = length(stable_pids)))$n)

## ---- AGE / SEX structure (asthma: paediatric/young skew; M>F children, F>M adult) ---
A$age_dist <- pt |>
  filter(!is.na(age_kat)) |>
  count(age_kat, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(age_kat)), age_kat, name = "raw_pts"), by = "age_kat") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))
A$sex_dist <- pt |>
  filter(sex %in% c(1, 2)) |>
  count(sex_lab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, sex %in% c(1, 2)), sex_lab, name = "raw_pts"), by = "sex_lab") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))
A$age_sex <- pt |>
  filter(!is.na(age_kat), sex %in% c(1, 2)) |>
  count(age_kat, sex_lab, wt = w, name = "wt_pts") |>
  group_by(age_kat) |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |>
  ungroup()
## paediatric share (key asthma metric)
A$paed_share <- list(
  n_paed = sum(pt$w[pt$age_kat %in% c("0-4", "5-14") & !is.na(pt$age_kat)], na.rm = TRUE),
  n_all  = sum(pt$w[!is.na(pt$age_kat)], na.rm = TRUE)
)
A$paed_share$pct <- round(100 * A$paed_share$n_paed / A$paed_share$n_all, 1)

## ---- INA-CBG severity proxy + spirometry/neb proxies -----------------------
A$cbg_sev_dist <- (severity_patient |> group_by(sev) |> summarise(raw_pts = n(), wt_pts = pg_round(pg_sum(w)), .groups = "drop") |> arrange(desc(sev)) |> mutate(severity = SEVERITY_LABELS[4 - sev]) |> select(severity, sev, raw_pts, wt_pts) |> as.data.frame()) |>
  select(-sev) |>
  mutate(pct = ifelse(sum(raw_pts) > 0, round(100 * raw_pts / sum(raw_pts), 1), NA))
## spirometry / lung-function coverage among asthma patients
A$spiro_year <- (rtl |> group_by(yr) |> summarise(raw_spiro = sum(is_true(spiro)), wt_spiro = pg_round(pg_sum(w[is_true(spiro)])), raw_pts = n_distinct(pid[is_true(spiro)]), .groups = "drop") |> arrange(yr) |> as.data.frame())
A$spiro_coverage <- list(
  n_pts = nrow(pt), n_spiro = sum(pt$any_spiro),
  pct = round(100 * mean(pt$any_spiro), 1)
)
## nebulisation / respiratory therapy proxy (reliever access)
A$resp_ther_coverage <- list(n_pts = nrow(pt), n = sum(pt$any_resp_ther), pct = round(100 * mean(pt$any_resp_ther), 1))
A$resp_ther_year <- (rtl |> group_by(yr) |> summarise(raw_neb = sum(is_true(resp_ther)), wt_neb = pg_round(pg_sum(w[is_true(resp_ther)])), raw_pts = n_distinct(pid[is_true(resp_ther)]), .groups = "drop") |> arrange(yr) |> as.data.frame())

## ---- PILLAR B: FKTP ---------------------------------------------------------
A$fktp_dx <- (mh |> filter(src == "FKTP") |> group_by(grank) |> summarise(raw = n(), wt = pg_round(pg_sum(w)), .groups = "drop") |> arrange(desc(wt)) |> as.data.frame()) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$fktp_year <- (mh |> filter(src == "FKTP") |> group_by(yr) |> summarise(raw = n(), wt = pg_round(pg_sum(w)), .groups = "drop") |> arrange(yr) |> as.data.frame())
ptc <- pt |> mutate(grpc = case_when(
  any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
  !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"
))
A$coverage <- ptc |>
  count(grpc, wt = w, name = "wt") |>
  left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |>
  arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
A$util_year <- (mh |> group_by(yr, lvl) |> summarise(raw_visits = n(), wt_visits = pg_round(pg_sum(w)), .groups = "drop") |> arrange(yr, lvl) |> as.data.frame()) |>
  mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
A$los <- (los_rows |> group_by(grank) |> summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = pg_quantile(los, .5), q1 = pg_quantile(los, .25), q3 = pg_quantile(los, .75), .groups = "drop") |> arrange(grank) |> as.data.frame()) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$los_class <- (los_rows |> group_by(kelas_rs) |> summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = pg_quantile(los, .5), .groups = "drop") |> arrange(desc(n_inp)) |> as.data.frame())
A$setting_split <- (rtl |> mutate(setting = if_else(lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)")) |> group_by(setting) |> summarise(raw = n(), wt = pg_round(pg_sum(w)), .groups = "drop") |> arrange(desc(wt)) |> as.data.frame())
A$ownership <- (rtl |> mutate(owner = case_when(own == 9 ~ "Swasta", between(own, 1, 8) ~ "Publik", TRUE ~ "Lainnya")) |> group_by(owner) |> summarise(raw = n(), wt = pg_round(pg_sum(w)), .groups = "drop") |> arrange(desc(wt)) |> as.data.frame())
A$emergency_year <- (rtl |> group_by(yr) |> summarise(raw_igd = sum(poli %in% EMERGENCY), tot_fkrtl = n(), wt_igd = pg_round(pg_sum(w[poli %in% EMERGENCY])), .groups = "drop") |> arrange(yr) |> as.data.frame()) |>
  mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))

## ---- READMISSION (30/90-day) after an asthma admission ---------------------
A$readmit <- (adm |> distinct(pid, d, dis, .keep_all = TRUE) |> summarise(n_index = n(), pct_30d = pg_round(100 * sum(is_true(between(gap, 0, READMIT_DAYS[1]))) / n(), 1), pct_90d = pg_round(100 * sum(is_true(between(gap, 0, READMIT_DAYS[2]))) / n(), 1)) |> as.data.frame())
A$readmit_year <- (adm |> group_by(yr) |> summarise(n_index = n(), pct_30d = pg_round(100 * sum(is_true(between(gap, 0, READMIT_DAYS[1]))) / n(), 1), .groups = "drop") |> arrange(yr) |> as.data.frame())

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
A$referral_rate_year <- (astrtl |> group_by(yr = as.integer(year)) |> summarise(pct_via_fktp = pg_round(100 * sum(is_true(!is.na(FKP02) & pg_trim(FKP02) != "")) / n(), 1), .groups = "drop") |> arrange(yr) |> as.data.frame())
A$referrer_type <- (astrtl |> filter(FKL10 == INPATIENT, !is.na(FKL28), FKL28 != REFERRER_EXCLUDED) |> count(code = as.integer(FKL28), name = "raw") |> arrange(desc(raw)) |> as.data.frame()) |>
  mutate(
    perujuk = recode(code,
      `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
      `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"
    ),
    pct = round(100 * raw / sum(raw), 1)
  )
A$referral_geo <- (referral_inp |> summarise(same_kab = sum(is_true(FKL05 == FKL25 & FKL06 == FKL26)), cross_kab = sum(is_true(FKL05 == FKL25 & FKL06 != FKL26)), cross_prov = sum(is_true(FKL05 != FKL25)), tot = n()) |> as.data.frame())

## ---- PILLAR E: member <-> facility geography -------------------------------
A$mf_geo <- (members_cohort |> summarise(tot = n(), same_prov = pg_round(100 * sum(is_true(PSTV09 == PSTV13)) / n(), 1), same_kab = pg_round(100 * sum(is_true(PSTV10 == PSTV14)) / n(), 1)) |> as.data.frame())

## ---- PILLAR F: process / outcome / mortality -------------------------------
A$mort_inhosp <- (rtl |> filter(fkl14 == DEATH) |> group_by(yr) |> summarise(raw_deaths = n(), wt_deaths = pg_round(pg_sum(w)), .groups = "drop") |> arrange(yr) |> as.data.frame())
A$mort_pstv18 <- pt |>
  filter(!is.na(dyear)) |>
  count(dyear, wt = w, name = "wt_deaths") |>
  left_join(count(filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
A$mort_overall <- list(
  n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2)
)
A$cfr_inp <- (inp |> summarise(n_inp = n(), n_death = sum(is_true(fkl14 == DEATH)), cfr_pct = pg_round(100 * sum(is_true(fkl14 == DEATH)) / n(), 2)) |> as.data.frame())
A$cfr_age <- (inp |> filter(!is.na(birth)) |> mutate(age = yr - year(birth)) |> filter(between(age, AGE_RANGE[1], AGE_RANGE[2])) |> mutate(age_band = age_band_sql(age)) |> group_by(age_band) |> summarise(n_inp = n(), n_death = sum(is_true(fkl14 == DEATH)), cfr_pct = pg_round(100 * sum(is_true(fkl14 == DEATH)) / n(), 2), .groups = "drop") |> arrange(age_band) |> as.data.frame())
## CFR by status asthmaticus vs other asthma admission
A$cfr_exac <- (inp |> mutate(grp = if_else(is_true(exac), "Status asthmaticus / RI asma (ACSC)", "RI asma lain")) |> group_by(grp) |> summarise(n_inp = n(), n_death = sum(is_true(fkl14 == DEATH)), cfr_pct = pg_round(100 * sum(is_true(fkl14 == DEATH)) / n(), 2), .groups = "drop") |> arrange(desc(cfr_pct)) |> as.data.frame())

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
N_AST <- nrow(pt)
A$n_ast_pts <- N_AST
A$comorbid <- (as.data.frame(as.list(vapply(COMORBID_PATTERNS, function(rx) n_distinct(comorb_raw$PSTV01[is_true(comorb_flags(rx))]), integer(1))))) |>
  tidyr::pivot_longer(everything(), names_to = "key", values_to = "n_pts") |>
  mutate(
    komorbid = recode(key,
      rhinitis = "Rinitis Alergi (J30)", pneumonia = "Pneumonia (J12-18)",
      urti = "ISPA Atas (J00-06)", ht = "Hipertensi (I10-15)", dm = "Diabetes (E10-14)",
      ihd = "Penyakit Jantung Iskemik (I20-25)", obesity = "Obesitas (E66)",
      gerd = "GERD (K21)", tb = "Tuberkulosis (A15-19)", eczema = "Dermatitis Atopik (L20)"
    ),
    n_pts = as.numeric(n_pts), pct = round(100 * n_pts / N_AST, 1)
  ) |>
  arrange(desc(n_pts)) |>
  select(komorbid, n_pts, pct)
A$comorbid_count <- (comorb_count_table()) |>
  mutate(n_pts = as.numeric(n_pts), pct = round(100 * n_pts / sum(n_pts), 1))
## top secondary dx among asthma claims (ICD code + name) - uses icd10 table for names
A$top_sdx <- (sdx_rows |> count(code, name = "n_claims") |> mutate(name = coalesce(icd10$icd10_description[match(code, icd10$key)], icd10$icd10_description[match(substr(code, 1, 3), icd10$key)])) |> arrange(desc(n_claims)) |> slice_head(n = TOP_N) |> select(code, name, n_claims) |> as.data.frame())
if (all(is.na(A$top_sdx$code))) {
  A$top_sdx <- (sdx_rows |> count(code, name = "n_claims") |> arrange(desc(n_claims)) |> slice_head(n = TOP_N) |> as.data.frame()) |> mutate(name = NA_character_)
}

## ---- PILLAR H: economics (FKL48 verified-paid) -----------------------------
A$cost_year <- (paid |> group_by(yr) |> summarise(n_claims = n(), total_bil_idr = pg_round(pg_sum(cost * w) / 1e9, 1), mean_cost = pg_round(mean(cost)), median_cost = pg_quantile(cost, .5), .groups = "drop") |> arrange(yr) |> as.data.frame())
A$cost_setting <- (paid |> mutate(kategori = case_when(exac ~ "Rawat inap status asthmaticus (ACSC)", lvl == "fkrtl_inp" ~ "Rawat inap asma lain", TRUE ~ "Rawat jalan asma")) |> group_by(kategori) |> summarise(n_claims = n(), total_bil_idr = pg_round(pg_sum(cost * w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |> arrange(desc(total_bil_idr)) |> as.data.frame())
A$cbg_top <- (paid |> filter(!is.na(cbg), cbg != "") |> group_by(cbg) |> summarise(n_claims = n(), total_bil_idr = pg_round(pg_sum(cost * w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |> arrange(desc(total_bil_idr)) |> slice_head(n = TOP_N) |> as.data.frame())
A$cost_inp_year <- (paid |> filter(lvl == "fkrtl_inp", ast_strict) |> group_by(yr) |> summarise(n_inp = n(), mean_cost = pg_round(mean(cost)), median_cost = pg_quantile(cost, .5), .groups = "drop") |> arrange(yr) |> as.data.frame())
pc <- pt |>
  filter(!is.na(total_cost) & total_cost > 0) |>
  arrange(desc(total_cost)) |>
  mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(
  top_pct = PARETO_SHARES * 100,
  spend_share = sapply(PARETO_SHARES, function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1))
)
A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
A$inp_cost_total_bil <- round(sum(pt$inp_cost * pt$w, na.rm = TRUE) / 1e9, 1)

## ===========================================================================
## Table 1 - sample characteristics + General Pop ============================
## ===========================================================================


gen <- (pop_long |> group_by(chr, level) |> summarise(w = pg_sum(w), n = n(), .groups = "drop") |> group_by(chr) |> mutate(pct = pg_round(100 * w / pg_sum(w), 1)) |> ungroup() |> select(chr, level, pct, n) |> as.data.frame())
A$genpop_dist <- gen |> rename(char = chr)
gp_n <- (data.frame(raw = nrow(genm), wt = pg_round(pg_sum(genm$w))))
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
wdist <- function(df, var, lab) {
  df |>
    filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |>
    select(char, level, pct)
}
col_long <- function(df, with_grp) {
  out <- bind_rows(
    wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau")
  )
  if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out
}
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o <- col_long(pt, TRUE) |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE) |> rename(FKTP = pct)
fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
gp <- gen |> transmute(char = chr, level, GeneralPop = pct)
A$table1 <- ff |>
  full_join(fr, by = c("char", "level")) |>
  full_join(o, by = c("char", "level")) |>
  full_join(gp, by = c("char", "level")) |>
  mutate(char = factor(char, levels = char_order)) |>
  arrange(char, desc(Overall)) |>
  select(char, level, FKTP, FKRTL, Overall, GeneralPop)
A$table1_n <- data.frame(
  kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
  wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw))
)

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
A$genpop_prov <- (genm |> filter(!is.na(prov)) |> group_by(prov) |> summarise(raw = n(), wt = pg_round(pg_sum(w)), .groups = "drop") |> as.data.frame())
A$genpop_seg <- (genm |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(raw = n(), wt = pg_round(pg_sum(w)), .groups = "drop") |> as.data.frame())
A$served_rate_prov <- A$geo_prov |>
  select(prov, prov_name, island, ast_wt = wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(ast_wt / genpop_wt * 1e5, 0)) |>
  arrange(desc(rate_per100k))
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
ast_seg <- pt |>
  filter(seg %in% 1:5) |>
  count(seg, wt = w, name = "ast_wt")
A$ses_gradient <- ast_seg |>
  left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(
    segmen = seg_lab_map[as.character(seg)],
    pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
    rate_per1000 = round(ast_wt / genpop_wt * 1000, 2)
  ) |>
  arrange(desc(rate_per1000))
A$repr_index <- A$table1 |>
  filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |>
  select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |>
  group_by(island) |>
  summarise(ast_wt = sum(ast_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(ast_wt / genpop_wt * 1e5, 0)) |>
  arrange(desc(rate_per100k))

## ===========================================================================
## LATEST-YEAR (2024) snapshot ===============================================
## ===========================================================================
A$y2024 <- list(
  prev = A$prev_year_total |> filter(yr == LATEST_YEAR),
  exac_adm = A$exac_admit_year |> filter(yr == LATEST_YEAR),
  cost = A$cost_year |> filter(yr == LATEST_YEAR),
  spiro = A$spiro_year |> filter(yr == LATEST_YEAR),
  cfr = (inp |> filter(yr == LATEST_YEAR) |> summarise(n_inp = n(), n_death = sum(is_true(fkl14 == DEATH)), cfr_pct = pg_round(100 * sum(is_true(fkl14 == DEATH)) / n(), 2)) |> as.data.frame()),
  readmit = A$readmit_year |> filter(yr == LATEST_YEAR),
  util = A$util_year |> filter(yr == LATEST_YEAR)
)
## 2024 served rate per 100k (national) -- DJSN JKN denominators
A$served_rate_year <- A$prev_year_total |>
  left_join(tibble::tibble(
    yr = YEARS,
    jkn = JKN_DENOMINATORS
  ), by = "yr") |>
  mutate(rate_per100k = round(wt_pts / jkn * 1e5, 1))


# Restore only the documented ordering of groups that SQL did not ORDER BY.
order_keys <- read.csv(file.path(DATA, "published_order.csv"), stringsAsFactors = FALSE)
for (k in unique(order_keys$object)) {
  rows <- order_keys[order_keys$object == k, ]
  cols <- strsplit(rows$columns[1], "|", fixed = TRUE)[[1]]
  keys <- do.call(paste, c(lapply(A[[k]][cols], as.character), sep = "|"))
  A[[k]] <- A[[k]][order(match(keys, rows$key), keys), , drop = FALSE]
  rownames(A[[k]]) <- NULL
}
A$pt <- as.data.frame(pt)
dir.create("outputs", showWarnings = FALSE)
saveRDS(A, "outputs/asthma_jkn_aggregates.rds")
writeLines(c("# Bundle contents", sprintf("- %s: %s", names(A), vapply(A, function(x) if (is.data.frame(x)) paste(nrow(x), "rows x", ncol(x), "columns") else class(x)[1], character(1)))), "outputs/BUNDLE_CONTENTS.md")
