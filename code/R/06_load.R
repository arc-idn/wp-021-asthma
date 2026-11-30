# Step 6. Load: cleans the raw extracts and builds every table of the analysis (R/01_clean.R, R/02_tables.R, R/03_community.R), measures the data features
# of Appendix A.4 (R/04b_sensitivity.R) and recodes the display labels to English (R/04_labels_en.R). Reads the raw extracts and lookups in data/ (no database);
# writes outputs/asthma_jkn_aggregates.rds, outputs/asthma_riskesdas.rds and outputs/BUNDLE_CONTENTS.md. Result: A (JKN tables), RK (survey tables),
# SENS (data features), pt (one row per patient), XL (list of exhibit numbers, filled by addXL() while the paper renders).
analysis <- local({
  source("R/01_clean.R", local = TRUE)
  source("R/02_tables.R", local = TRUE)
  source("R/03_community.R", local = TRUE)
  source("R/04b_sensitivity.R", local = TRUE)
  list(A = A, RK = RK, SENS = SENS)
})
A <- analysis$A
RK <- analysis$RK
SENS <- analysis$SENS
source("R/04_labels_en.R")
SENS$comorb <- relab(SENS$comorb, "komorbid", COM_MAP)
pt <- A$pt
XL <- list()
