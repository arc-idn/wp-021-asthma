# Copy uncleaned source columns for the survey context, without changing labels.
# Optional refresh; normal knitting uses these local files, not Dataverse.
DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
source_names <- c(`2018` = "Data Integrasi Stabil Riskesdas 2018.rds", `2023` = "Data Integrasi Stabil SKI 2023.rds")
for (yr in names(source_names)) {
  source_path <- file.path(DATAVERSE, "1. Population Based", "Riskesdas", "2. Data Hasil", source_names[[yr]])
  if (!file.exists(source_path)) stop("Missing Dataverse source: ", source_path, "; set ARC_DATAVERSE.")
  d <- readRDS(source_path)
  keep <- intersect(c("weight_total", "weight_final", "gender", "sex", "age", "province_gis_name", "district_type", "asthma_dx"), names(d))
  saveRDS(d[keep], file.path(DATA, paste0("community_", yr, "_raw.rds")))
  message(yr, ": ", nrow(d), " uncleaned source rows")
  rm(d)
  gc()
}
