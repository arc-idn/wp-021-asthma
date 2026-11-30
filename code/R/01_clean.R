# NCD-I-01: clean local raw rows, preserving every published decision.
# Run from analysis/; 02_tables.R consumes mh, pt, astrtl and genm.
required <- c("dplyr", "tidyr", "lubridate")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing), collapse = ", "), "))")
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
})
DATA <- "data"

## ---- 1. ALL ANALYTICAL DECISIONS -------------------------------------------
YEARS <- 2015:2024
LATEST_YEAR <- 2024
AST_PATTERN <- "^J4[56]"
AST_SDX_PATTERN <- "(^|[^A-Z])J4[56]"
AST_CODE_PATTERN <- "J4[56]" # Published code assignment has no SDX boundary.
J46_PATTERN <- "^J46"
J46_SDX_PATTERN <- "(^|[^A-Z])J46"
SPIRO_PATTERN <- "UJI FUNGSI PARU|FUNGSI PARU|SPIROMETRI"
RESP_PATTERN <- "TERAPI SALURAN PERNAF|TERAPI SALURAN PERNAP|NEBUL|REHABILITASI"
SEVERITY_PATTERNS <- c("ASMA.*BERAT|SALURAN NAPAS.*BERAT", "ASMA.*SEDANG|SALURAN NAPAS.*SEDANG", "ASMA.*RINGAN|SALURAN NAPAS.*RINGAN")
SEVERITY_LABELS <- c("Berat (INA-CBG)", "Sedang (INA-CBG)", "Ringan (INA-CBG)")
RANK_LAB <- c("Status Asthmaticus (J46)", "Asma (J45)", "Lainnya")
INPATIENT <- 2L
DEATH <- 3L
EMERGENCY <- c(7L, 14L)
LOS_RANGE <- c(0L, 365L)
AGE_RANGE <- c(0L, 110L)
AGE_BREAKS <- c(-Inf, 4, 14, 44, 64, Inf) # Original R cut is right-closed.
AGE_LABELS <- c("0-4", "5-14", "15-44", "45-64", ">=65")
SEX_LABELS <- c(`1` = "Laki-laki", `2` = "Perempuan")
SEG_LABELS <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
CLASS_LABELS <- c(`1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III")
PBI_CODES <- c(2L, 3L)
REFERRER_EXCLUDED <- 98L
REFERRER_LABELS <- c(`1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum", `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah")
STABLE_FIRST <- 2016L
STABLE_LAST <- 2023L
INCIDENCE_FIRST <- 2016L
READMIT_DAYS <- c(30L, 90L)
TOP_N <- 15L
PARETO_SHARES <- c(.01, .05, .10, .20)
JKN_DENOMINATORS <- c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6
# Verified cost is FKL48 strictly >0; FKTP cost is missing. Weight = PSTV15.
# FKTP diagnosis deliberately uses FKP15 in EVERY partition, not FKP14A.
# FKRTL match does not trim primary codes; code assignment DOES trim them.
# Code precedence is FKL15A, FKL17A, FKL16, FKL18, then first SDX match.
# Every asthma inpatient claim is an exacerbation, regardless of J46.
# Patient backbone uses maxima for demographics/weight, earliest birth/year,
# latest death/year and minimum diagnostic rank, not latest membership values.
# Missing patient logical flags become FALSE after SQL bool_or semantics.
# Population uses latest member_year per PID (NULLS LAST), age in 2024.
# Equal latest-year snapshots retain their raw source order.
# Comorbidity counts use uppercase FKL15A/SDX; comorbidity COUNT uses original
# case-sensitive strings and propagates NULL before categorising NULL as 3+.
COMORBID_PATTERNS <- c(rhinitis = "J30", pneumonia = "J1[2-8]", urti = "J0[0-6]", ht = "I1[0-5]", dm = "E1[0-4]", ihd = "I2[0-5]", obesity = "E6[6]", gerd = "K21", tb = "A1[5-9]", eczema = "L20")
COMORBID_COUNT_KEYS <- c("rhinitis", "pneumonia", "ht", "dm", "gerd")
SDX_FIRST_PATTERN <- "[A-Z][0-9]+" # Match original SDX before uppercasing.
# Readmission indices are DISTINCT (pid, admission, discharge[, year]), not
# visits. Next admission must be strictly after coalesced discharge/admission.
# Preserve SQL NULL, numeric half-away rounding, percentile_cont type 7.
is_true <- function(x) !is.na(x) & x
pg_match <- function(x, pattern) ifelse(is.na(x), NA, grepl(pattern, x))
pg_sum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
pg_max <- function(x) if (all(is.na(x))) x[NA_integer_] else max(x, na.rm = TRUE)
pg_min <- function(x) if (all(is.na(x))) x[NA_integer_] else min(x, na.rm = TRUE)
pg_any <- function(x) if (all(is.na(x))) NA else any(x, na.rm = TRUE)
pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + .5 + 1e-8) / 10^digits
pg_quantile <- function(x, p) if (all(is.na(x))) NA_real_ else unname(quantile(x, p, na.rm = TRUE, type = 7))
pg_extract <- function(x, pattern) {
  out <- rep(NA_character_, length(x))
  found <- !is.na(x) & grepl(pattern, x)
  out[found] <- regmatches(x[found], regexpr(pattern, x[found]))
  out
}
# PostgreSQL btrim(text) removes ordinary spaces, not arbitrary whitespace.
pg_trim <- function(x) gsub("^ +| +$", "", x)
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 2, RANK_LAB[r], "Lainnya")
age_band_sql <- function(age) case_when(age < 5 ~ "0-4", age < 15 ~ "5-14", age < 45 ~ "15-44", age < 65 ~ "45-64", TRUE ~ ">=65")
island_sql <- function(prov) case_when(between(prov, 11, 21) ~ "Sumatera", between(prov, 31, 36) ~ "Jawa", between(prov, 51, 53) ~ "Bali-Nusra", between(prov, 61, 65) ~ "Kalimantan", between(prov, 71, 76) ~ "Sulawesi", prov >= 81 ~ "Maluku-Papua")

# Survey context decisions preserve the published harmonised source exactly.
COMMUNITY_YEARS <- c(2018L, 2023L)
COMMUNITY_WEIGHT_PRIORITY <- c("weight_total", "weight_final")
COMMUNITY_SEX_PRIORITY <- c("gender", "sex")
COMMUNITY_YES <- "Yes"
COMMUNITY_NO <- "No"
COMMUNITY_PROV_MIN_N <- 200L
COMMUNITY_PAED_MAX <- 15L
COMMUNITY_WEIGHT_MIN <- 0
COMMUNITY_SEX_LABELS <- c("Male", "Female", "Laki-laki", "Perempuan")
COMMUNITY_URBAN_LABELS <- c("CITY", "DISTRICT")

## ---- 2. RAW INPUTS AND CLAIMS ----------------------------------------------
needed <- c("fkrtl_candidates_all_claims.rds", "member_raw.rds", "fkrtl_all_ids.rds", "icd10_raw.rds", "fktp_partitions.txt", "province_lookup.csv")
absent <- needed[!file.exists(file.path(DATA, needed))]
if (length(absent)) stop("Missing raw data in analysis/data/: ", paste(absent, collapse = ", "), "; see README.md")
raw_fkrtl <- readRDS(file.path(DATA, needed[1]))
raw_member <- readRDS(file.path(DATA, needed[2]))
all_fkrtl_ids <- readRDS(file.path(DATA, needed[3]))
icd10 <- readRDS(file.path(DATA, needed[4]))
fktp_tabs <- readLines(file.path(DATA, needed[5]))
prov_lu <- read.csv(file.path(DATA, needed[6]), stringsAsFactors = FALSE)
matches_fkrtl <- function(f, pattern, sdx_pattern) {
  pg_match(toupper(f$FKL15A), pattern) | pg_match(toupper(f$FKL16), pattern) |
    pg_match(toupper(f$FKL17A), pattern) | pg_match(toupper(f$FKL18), pattern) |
    pg_match(toupper(f$SDX), sdx_pattern)
}
case_rows <- is_true(matches_fkrtl(raw_fkrtl, AST_PATTERN, AST_SDX_PATTERN)) & raw_fkrtl$year %in% YEARS
case_pids <- unique(raw_fkrtl$PSTV01[case_rows])
ncase <- length(case_pids)
astrtl <- raw_fkrtl |> filter(PSTV01 %in% case_pids, year %in% YEARS)
f <- astrtl |> filter(matches_fkrtl(astrtl, AST_PATTERN, AST_SDX_PATTERN))
codes <- lapply(c("FKL15A", "FKL17A", "FKL16", "FKL18"), function(k) {
  x <- toupper(substr(pg_trim(f[[k]]), 1, 3))
  ifelse(is_true(pg_match(x, AST_PATTERN)), x, NA_character_)
})
code <- coalesce(codes[[1]], codes[[2]], codes[[3]], codes[[4]], pg_extract(toupper(f$SDX), AST_CODE_PATTERN))
j46 <- matches_fkrtl(f, J46_PATTERN, J46_SDX_PATTERN)
spiro <- pg_match(toupper(f$FKL19A), SPIRO_PATTERN)
resp_ther <- pg_match(toupper(f$FKL19A), RESP_PATTERN)
cbg_sev <- case_when(pg_match(toupper(f$FKL19A), SEVERITY_PATTERNS[1]) ~ SEVERITY_LABELS[1], pg_match(toupper(f$FKL19A), SEVERITY_PATTERNS[2]) ~ SEVERITY_LABELS[2], pg_match(toupper(f$FKL19A), SEVERITY_PATTERNS[3]) ~ SEVERITY_LABELS[3])
mh_rtl <- f |> transmute(
  pid = PSTV01, w = as.numeric(PSTV15), sex = as.integer(PSTV05), birth = as.Date(PSTV03),
  seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18),
  yr = as.integer(year), src = "FKRTL", lvl = if_else(is_true(FKL10 == INPATIENT), "fkrtl_inp", "fkrtl_out"),
  d = as.Date(FKL03), dis = as.Date(FKL04), cost = if_else(is_true(FKL48 > 0), as.numeric(FKL48), NA_real_),
  fkl14 = as.integer(FKL14), own = as.integer(FKL07), htype = as.integer(FKL09), poli = as.integer(FKL11), cbg = toupper(pg_trim(FKL19A)),
  code = .env$code, vtype = case_when(FKL10 == INPATIENT & .env$j46 ~ "Rawat inap status asthmaticus (J46/ACSC)", FKL10 == INPATIENT ~ "Rawat inap dgn dx asma", .env$spiro ~ "Uji fungsi paru (spirometri)", .env$resp_ther ~ "Terapi/nebulisasi pernapasan", TRUE ~ "Rawat jalan asma"),
  ast_strict = TRUE, exac = (.env$j46 | FKL10 == INPATIENT) & FKL10 == INPATIENT,
  spiro = .env$spiro, resp_ther = .env$resp_ther, cbg_sev = .env$cbg_sev, j46 = .env$j46
)
mh_tp <- bind_rows(lapply(fktp_tabs, function(tb) {
  path <- file.path(DATA, paste0(tb, "_candidates.rds"))
  if (!file.exists(path)) stop("Missing raw partition: ", path)
  readRDS(path) |>
    filter(year(date_kap) %in% YEARS, pg_match(toupper(substr(pg_trim(FKP15), 1, 3)), AST_PATTERN)) |>
    transmute(pid = PSTV01, w = as.numeric(PSTV15), sex = as.integer(PSTV05), birth = as.Date(PSTV03), seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = NA_integer_, yr = year(date_kap), src = "FKTP", lvl = "fktp", d = as.Date(date_kap), dis = as.Date(date_kap), cost = NA_real_, fkl14 = NA_integer_, own = NA_integer_, htype = NA_integer_, poli = NA_integer_, cbg = NA_character_, code = toupper(substr(pg_trim(FKP15), 1, 3)), vtype = "FKTP: layanan primer", ast_strict = TRUE, exac = FALSE, spiro = FALSE, resp_ther = FALSE, cbg_sev = NA_character_, j46 = FALSE)
}))
mh <- bind_rows(mh_rtl, mh_tp) |> mutate(grank = case_when(code == "J46" ~ 1L, code == "J45" ~ 2L, TRUE ~ 9L))
nmh <- data.frame(n = nrow(mh), p = n_distinct(mh$pid))
mhpid <- unique(mh$pid)

## ---- 3. PATIENT BACKBONE ---------------------------------------------------
pt <- mh |>
  group_by(pid) |>
  summarise(w = pg_max(w), sex = pg_max(sex), birth = pg_min(birth), seg = pg_max(seg), kelas = pg_max(kelas), prov = pg_max(prov), kab = pg_max(kab), dyear = pg_max(dyear), first_yr = min(yr), last_yr = max(yr), n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"), n_exac = sum(is_true(exac)), n_spiro = sum(is_true(spiro)), any_j46 = pg_any(j46), any_exac = pg_any(exac), any_spiro = pg_any(spiro), any_resp_ther = pg_any(resp_ther), any_inp_flag = pg_any(lvl == "fkrtl_inp"), total_cost = pg_sum(cost), inp_cost = pg_sum(cost[lvl == "fkrtl_inp"]), primary_rank = min(grank), .groups = "drop")
pt <- pt |> mutate(across(c(any_j46, any_exac, any_spiro, any_resp_ther, any_inp_flag), ~ coalesce(.x, FALSE)),
  n_exac = coalesce(n_exac, 0L), n_spiro = coalesce(n_spiro, 0L), grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - year(birth), age = ifelse(age < AGE_RANGE[1] | age > AGE_RANGE[2], NA, age), age_kat = cut(age, AGE_BREAKS, labels = AGE_LABELS),
  sex_lab = recode(sex, !!!SEX_LABELS, .default = "Tidak diketahui"), seg_lab = recode(seg, !!!SEG_LABELS, .default = "Missing"),
  pbi = case_when(seg %in% PBI_CODES ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, !!!CLASS_LABELS, .default = "Missing"), visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L), any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = n_rjtl + n_ritl > 0
)
# SQL GROUP BY had no row order. Preserve only its published PID ordering.
pid_order <- readLines(file.path(DATA, "published_pid_order.txt"))
pt <- pt |> arrange(match(pid, pid_order), pid)

## ---- 4. POPULATION AND OTHER DERIVED CLAIM FIELDS ---------------------------
genm <- raw_member |>
  arrange(PSTV01, desc(member_year)) |>
  distinct(PSTV01, .keep_all = TRUE) |>
  transmute(pid = PSTV01, w = as.numeric(PSTV15), sex = as.integer(PSTV05), seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), age = LATEST_YEAR - year(PSTV03))
los_rows <- mh |>
  filter(lvl == "fkrtl_inp", ast_strict, !is.na(dis), !is.na(d)) |>
  mutate(los = as.numeric(dis - d)) |>
  filter(between(los, LOS_RANGE[1], LOS_RANGE[2])) |>
  mutate(kelas_rs = case_when(htype %in% c(1, 5, 9) ~ "RS Kelas A", htype %in% c(2, 6, 10) ~ "RS Kelas B", htype %in% c(3, 7, 11) ~ "RS Kelas C", htype %in% c(4, 8, 12) ~ "RS Kelas D", htype == 25 ~ "Klinik", TRUE ~ "RS Khusus/Lain"))
stable_pids <- pt$pid[pt$first_yr <= STABLE_FIRST & pt$last_yr >= STABLE_LAST]
inp <- mh |> filter(lvl == "fkrtl_inp", ast_strict)
rtl <- mh |> filter(src == "FKRTL")
paid <- rtl |> filter(!is.na(cost))
members_cohort <- raw_member |> filter(PSTV01 %in% mhpid, !is.na(PSTV09), !is.na(PSTV13))
referral_inp <- astrtl |> filter(FKL10 == INPATIENT, !is.na(FKL25), FKL25 != REFERRER_EXCLUDED)
adm <- inp |>
  filter(!is.na(d)) |>
  distinct(pid, yr, d, dis) |>
  group_by(pid) |>
  mutate(next_d = as.Date(vapply(seq_len(n()), function(i) {
    later <- d[d > coalesce(dis[i], d[i])]
    if (!length(later)) NA_real_ else as.numeric(min(later))
  }, numeric(1)), origin = "1970-01-01")) |>
  ungroup() |>
  mutate(gap = as.numeric(next_d - coalesce(dis, d)))
comorb_raw <- astrtl |> filter(PSTV01 %in% mhpid)
comorb_flags <- function(rx, uppercase = TRUE) {
  dx <- comorb_raw$FKL15A
  sdx <- comorb_raw$SDX
  if (uppercase) {
    dx <- toupper(dx)
    sdx <- toupper(sdx)
  }
  pg_match(dx, paste0("^", rx)) | pg_match(sdx, paste0("(^|[^A-Z])", rx))
}
sdx_rows <- astrtl |>
  filter(!is.na(SDX), pg_trim(SDX) != "") |>
  mutate(code = toupper(pg_extract(SDX, SDX_FIRST_PATTERN))) |>
  filter(!pg_match(code, AST_PATTERN), !is.na(code))
icd10$key <- toupper(gsub(".", "", icd10$icd10_code, fixed = TRUE))
severity_patient <- rtl |>
  mutate(sev = case_when(cbg_sev == SEVERITY_LABELS[1] ~ 3L, cbg_sev == SEVERITY_LABELS[2] ~ 2L, cbg_sev == SEVERITY_LABELS[3] ~ 1L, TRUE ~ 0L)) |>
  group_by(pid) |>
  summarise(w = pg_max(w), sev = max(sev), .groups = "drop") |>
  filter(sev > 0)
pop_long <- bind_rows(
  genm |> filter(sex %in% 1:2) |> transmute(w, chr = "Jenis Kelamin", level = unname(SEX_LABELS[as.character(sex)])),
  genm |> filter(between(age, AGE_RANGE[1], AGE_RANGE[2])) |> transmute(w, chr = "Kelompok Usia", level = age_band_sql(age)),
  genm |> filter(seg %in% 1:5) |> transmute(w, chr = "Segmentasi (Membership)", level = unname(SEG_LABELS[as.character(seg)])),
  genm |> filter(kelas %in% 1:3) |> transmute(w, chr = "Kelas Rawat", level = unname(CLASS_LABELS[as.character(kelas)])),
  genm |> filter(!is.na(prov)) |> transmute(w, chr = "Pulau", level = island_sql(prov))
) |> filter(!is.na(level))
