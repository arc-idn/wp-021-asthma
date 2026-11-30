# Step 4b. Size of the data features that the case rule and the claim fields leave open (Appendix A.4 and the chapter on data). It reads objects that
# R/01_clean.R and R/02_tables.R leave in the calling environment (f, inp, pt, mh, comorb_raw, comorb_flags) and changes none of the tables of the
# analysis: every figure of this step is a count or a share of the same claims. Result: the list SENS.
SENS <- list()

# ---- 1. fields that are empty or hold codes only, by year of claim (hospital claims with an asthma code) ------------------
fy <- f |> mutate(yr = as.integer(year),
                  empty_main = is.na(FKL15A) | trimws(FKL15A) == "",
                  code_only_pkg = grepl("^[0-9]+$", trimws(FKL19A)))
SENS$fields_year <- fy |> group_by(yr) |>
  summarise(claims = n(), pct_empty_main = round(100 * mean(empty_main), 1), pct_code_only_pkg = round(100 * mean(code_only_pkg), 1),
            empty_main = sum(empty_main), code_only_pkg = sum(code_only_pkg), .groups = "drop") |>
  select(yr, claims, empty_main, pct_empty_main, code_only_pkg, pct_code_only_pkg) |> as.data.frame()

# ---- 2. asthma in a main-diagnosis field or in the secondary-diagnosis field only; in-hospital death in each group ------------
asthma_main <- is_true(pg_match(toupper(f$FKL15A), AST_PATTERN) | pg_match(toupper(f$FKL16), AST_PATTERN) |
                       pg_match(toupper(f$FKL17A), AST_PATTERN) | pg_match(toupper(f$FKL18), AST_PATTERN))
is_inp <- is_true(f$FKL10 == INPATIENT)
died <- is_true(f$FKL14 == DEATH)
dxrow <- function(label, sel) data.frame(group = label, claims = sum(sel), main = sum(sel & asthma_main), secondary_only = sum(sel & !asthma_main),
                                         deaths_main = sum(sel & asthma_main & died), deaths_secondary_only = sum(sel & !asthma_main & died))
SENS$dx_field <- rbind(dxrow("Hospital claims", rep(TRUE, nrow(f))), dxrow("Hospital outpatient claims", !is_inp), dxrow("Inpatient claims", is_inp))
SENS$dx_field$pct_secondary_only <- round(100 * SENS$dx_field$secondary_only / SENS$dx_field$claims, 1)
SENS$cfr_main <- round(100 * SENS$dx_field$deaths_main[3] / SENS$dx_field$main[3], 2)
SENS$cfr_secondary <- round(100 * SENS$dx_field$deaths_secondary_only[3] / SENS$dx_field$secondary_only[3], 2)

# ---- 3. effect of the order of the diagnosis fields on the group of the patient (J45 or J46) ------------------------------
codes_alt <- lapply(c("FKL15A", "FKL16", "FKL17A", "FKL18"), function(k) {
  x <- toupper(substr(pg_trim(f[[k]]), 1, 3)); ifelse(is_true(pg_match(x, AST_PATTERN)), x, NA_character_) })
code_alt <- coalesce(codes_alt[[1]], codes_alt[[2]], codes_alt[[3]], codes_alt[[4]], pg_extract(toupper(f$SDX), AST_CODE_PATTERN))
SENS$order <- list(claims = length(code), differ = sum(xor(is.na(code), is.na(code_alt)) | (!is.na(code) & !is.na(code_alt) & code != code_alt)))

# ---- 4. the count of recorded comorbidities: patients whose count is unknown, and the denominator of the comorbidity shares ----
cflags <- as.data.frame(lapply(COMORBID_PATTERNS[COMORBID_COUNT_KEYS], function(rx) as.integer(comorb_flags(rx, uppercase = FALSE))))
cflags$pid <- comorb_raw$PSTV01
cz <- cflags |> group_by(pid) |> summarise(across(everything(), pg_max), .groups = "drop")
cz$ncc <- rowSums(as.data.frame(cz[COMORBID_COUNT_KEYS]))
SENS$count <- list(patients = nrow(cz), unknown = sum(is.na(cz$ncc)), known_3plus = sum(cz$ncc >= 3, na.rm = TRUE))
SENS$n_hosp_pts <- n_distinct(comorb_raw$PSTV01)
SENS$comorb <- data.frame(komorbid = A$comorbid$komorbid, n_pts = A$comorbid$n_pts, pct_all = A$comorbid$pct,
                          pct_hosp = round(100 * A$comorbid$n_pts / SENS$n_hosp_pts, 1))

# ---- 5. patients without a recorded sex, age or province ------------------------------------------------------------------
SENS$unknown_demog <- list(n = sum(is.na(pt$age_kat)), n_sex = sum(!pt$sex %in% 1:2), n_prov = sum(is.na(pt$prov)))

# ---- 6. mean sample weight of the inpatient claims that end in death and of the other inpatient claims -----------------------------------
SENS$w_death <- mean(inp$w[is_true(inp$fkl14 == DEATH)])
SENS$w_other <- mean(inp$w[!is_true(inp$fkl14 == DEATH)])
