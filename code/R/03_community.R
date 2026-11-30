# Recompute Riskesdas/SKI contextual prevalence from local uncleaned columns.
# Decisions are in section 1 of 01_clean.R; haven labels are retained in inputs.
if (!requireNamespace("haven", quietly = TRUE)) stop('Install first: install.packages("haven")')
wprev <- function(flag, w) {
  ok <- !is.na(flag) & !is.na(w) & w > COMMUNITY_WEIGHT_MIN
  100 * sum(w[ok & flag], na.rm = TRUE) / sum(w[ok], na.rm = TRUE)
}
wn <- function(flag, w) {
  ok <- !is.na(flag) & !is.na(w) & w > COMMUNITY_WEIGHT_MIN
  sum(w[ok & flag], na.rm = TRUE)
}

mk <- function(F, year) {
  d <- readRDS(F)
  wv <- intersect(COMMUNITY_WEIGHT_PRIORITY, names(d))[1]
  sexvar <- intersect(COMMUNITY_SEX_PRIORITY, names(d))[1]
  d2 <- d |>
    transmute(
      w = as.numeric(.data[[wv]]),
      age = suppressWarnings(as.numeric(haven::zap_labels(age))),
      sex = if (!is.na(sexvar)) as.character(haven::as_factor(.data[[sexvar]])) else NA_character_,
      prov = as.character(province_gis_name),
      urb = as.character(haven::as_factor(district_type)),
      ast = as.character(haven::as_factor(asthma_dx))
    ) |>
    mutate(asthma = ifelse(ast == COMMUNITY_YES, TRUE, ifelse(ast == COMMUNITY_NO, FALSE, NA)))
  r <- list(
    year = year, wv = wv, n_raw = sum(!is.na(d2$asthma)),
    prev_all = wprev(d2$asthma, d2$w), n_cases = wn(d2$asthma, d2$w)
  )
  ## paediatric (<15) vs adult prevalence
  r$paed <- list(
    prev = wprev(d2$asthma[!is.na(d2$age) & d2$age < COMMUNITY_PAED_MAX], d2$w[!is.na(d2$age) & d2$age < COMMUNITY_PAED_MAX]),
    adult = wprev(d2$asthma[!is.na(d2$age) & d2$age >= COMMUNITY_PAED_MAX], d2$w[!is.na(d2$age) & d2$age >= COMMUNITY_PAED_MAX])
  )
  r$sex <- d2 |>
    filter(!is.na(asthma), sex %in% COMMUNITY_SEX_LABELS) |>
    group_by(sex) |>
    summarise(prev = wprev(asthma, w), n_raw = n(), .groups = "drop") |>
    mutate(sex = recode(sex, Male = "Laki-laki", Female = "Perempuan"))
  r$prov <- d2 |>
    filter(!is.na(asthma), !is.na(prov)) |>
    group_by(prov) |>
    summarise(prev = wprev(asthma, w), n_raw = n(), cases = wn(asthma, w), .groups = "drop") |>
    filter(n_raw >= COMMUNITY_PROV_MIN_N) |>
    arrange(desc(prev))
  r$urb <- d2 |>
    filter(!is.na(asthma), urb %in% COMMUNITY_URBAN_LABELS) |>
    group_by(urb) |>
    summarise(prev = wprev(asthma, w), n_raw = n(), .groups = "drop") |>
    mutate(urb = recode(urb, CITY = "Perkotaan", DISTRICT = "Perdesaan"))
  ## age-band prevalence
  r$ageband <- d2 |>
    filter(!is.na(asthma), !is.na(age)) |>
    mutate(ab = cut(age, AGE_BREAKS, labels = AGE_LABELS)) |>
    group_by(ab) |>
    summarise(prev = wprev(asthma, w), n_raw = n(), .groups = "drop")
  invisible(sprintf(
    "[riskesdas] %d self-reported asthma prevalence = %.2f%% (n=%d) cases=%.0f\n",
    year, r$prev_all, r$n_raw, r$n_cases
  ))
  r
}


RK <- list(r2018 = mk(file.path(DATA, "community_2018_raw.rds"), 2018), r2023 = mk(file.path(DATA, "community_2023_raw.rds"), 2023))
RK$meta <- readRDS(file.path(DATA, "published_community_metadata.rds"))
RK$meta$built <- as.character(Sys.time())
saveRDS(RK, "outputs/asthma_riskesdas.rds")
