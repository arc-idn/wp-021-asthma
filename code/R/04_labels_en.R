# Step 4. English display labels. The cleaning code (R/01_clean.R, R/02_tables.R) carries Indonesian category strings of the earlier engine; this step recodes
# only the strings of A (the list of tables) and of RK (the survey tables) for display. Counts, variable names and structure are unchanged. Reads
# data/display_translation_en.json; changes A and RK in place (called by R/06_load.R after the tables are built).
rc <- function(x, map) {
  x <- as.character(x)
  ifelse(x %in% names(map), unname(map[x]), x)
}
relab <- function(df, col, map) {
  if (!is.null(df) && col %in% names(df)) df[[col]] <- rc(df[[col]], map)
  df
}

GRP_MAP <- c(
  "Asma (J45)" = "Asthma (J45)", "Status Asthmaticus (J46)" = "Status Asthmaticus (J46)",
  "Lainnya" = "Other", "Status asthmaticus / RI asma (ACSC)" = "Status asthmaticus / asthma inpatient (ACSC)"
)
SEX_MAP <- c("Laki-laki" = "Male", "Perempuan" = "Female")
ISL_MAP <- c(
  "Jawa" = "Java", "Sumatera" = "Sumatra", "Sulawesi" = "Sulawesi", "Bali-Nusra" = "Bali-Nusra",
  "Kalimantan" = "Kalimantan", "Maluku-Papua" = "Maluku-Papua", "Tidak diketahui" = "Unknown"
)
SET_MAP <- c("Rawat Jalan (RJTL)" = "Outpatient (RJTL)", "Rawat Inap (RITL)" = "Inpatient (RITL)")
LVL_MAP <- c("FKTP (Primer)" = "FKTP (Primary)", "FKRTL Rawat Jalan" = "FKRTL Outpatient", "FKRTL Rawat Inap" = "FKRTL Inpatient")
OWN_MAP <- c("Publik" = "Public", "Swasta" = "Private", "Lainnya" = "Other", "Pemerintah" = "Government")
REF_MAP <- c(
  "Rumah Sakit" = "Hospital", "Puskesmas" = "Community Health Centre (Puskesmas)", "Klinik Pratama" = "Primary Clinic",
  "Dokter Umum" = "General Practitioner", "Klinik Utama" = "Main Clinic", "Apotik" = "Pharmacy",
  "Lainnya" = "Other", "Pemerintah" = "Government", "Dokter Gigi" = "Dentist"
)
KAT_MAP <- c(
  "Rawat inap status asthmaticus (ACSC)" = "Status asthmaticus inpatient (ACSC)",
  "Rawat jalan asma" = "Asthma outpatient"
)
COM_MAP <- c(
  "ISPA Atas (J00-06)" = "Upper respiratory infection (J00-06)", "Hipertensi (I10-15)" = "Hypertension (I10-15)",
  "Pneumonia (J12-18)" = "Pneumonia (J12-18)", "Tuberkulosis (A15-19)" = "Tuberculosis (A15-19)",
  "Penyakit Jantung Iskemik (I20-25)" = "Ischaemic heart disease (I20-25)", "Diabetes (E10-14)" = "Diabetes (E10-14)",
  "GERD (K21)" = "GERD (K21)", "Rinitis Alergi (J30)" = "Allergic rhinitis (J30)",
  "Dermatitis Atopik (L20)" = "Atopic dermatitis (L20)", "Obesitas (E66)" = "Obesity (E66)"
)
SEG_MAP <- c(
  "PPU" = "PPU (wage earners)", "PBPU (Mandiri)" = "PBPU (self-paying)", "Bukan Pekerja" = "Non-worker",
  "PBI APBN" = "PBI APBN (central-subsidised)", "PBI APBD" = "PBI APBD (local-subsidised)"
)
PBI_MAP <- c("Non-PBI" = "Non-PBI", "PBI (disubsidi)" = "PBI (subsidised)")
CHAR_MAP <- c(
  "Jenis Kelamin" = "Sex", "Kelompok Usia" = "Age group", "Segmentasi (Membership)" = "Membership segment",
  "Kelas Rawat" = "Care class", "Pulau" = "Island", "Kelompok Diagnostik" = "Diagnostic group"
)
CLASS_MAP <- c("Kelas III" = "Class III", "Kelas II" = "Class II", "Kelas I" = "Class I")
HOSP_MAP <- c(
  "RS Kelas A" = "Class A hospital", "RS Kelas B" = "Class B hospital",
  "RS Kelas C" = "Class C hospital", "RS Kelas D" = "Class D hospital",
  "RS Khusus/Lain" = "Specialty or other hospital"
)
CBG_MAP <- c(
  "Asthma & Bronkiolitis Ringan" = "Asthma and bronchiolitis, mild",
  "Asthma & Bronkiolitis Sedang" = "Asthma and bronchiolitis, moderate",
  "Asthma & Bronkiolitis Berat" = "Asthma and bronchiolitis, severe",
  "Penyakit Kronis Kecil Lain-Lain" = "Other minor chronic disease",
  "Gejala, Tanda Dan Diagnosis Sistem Pernafasan Lain-Lain (Ringan)" = "Other respiratory symptoms and signs, mild",
  "Penyakit Paru Obstruktif Kronis Ringan" = "Chronic obstructive pulmonary disease, mild",
  "Peradangan Dan Infeksi Pernafasan Ringan" = "Respiratory inflammation and infection, mild",
  "Prosedur Sistem Pernafasan Non Kompleks Berat" = "Severe non-complex respiratory procedure",
  "Prosedur Terapi Saluran Pernafasan" = "Respiratory tract therapy procedure",
  "Prosedur Uji Fungsi Paru" = "Pulmonary function test procedure",
  "Simple Pneumonia & Whooping Cough Ringan" = "Simple pneumonia and whooping cough, mild",
  "Simple Pneumonia & Whooping Cough Sedang" = "Simple pneumonia and whooping cough, moderate"
)
# level column mixes sex / age / segment / class / island / diag-group values
LEVEL_MAP <- c(SEX_MAP, SEG_MAP, ISL_MAP, CLASS_MAP, HOSP_MAP, GRP_MAP)

A$strata_patient <- relab(A$strata_patient, "grp", GRP_MAP)
A$prev_year <- relab(A$prev_year, "grp", GRP_MAP)
A$los <- relab(A$los, "grp", GRP_MAP)
A$cfr_exac <- relab(A$cfr_exac, "grp", GRP_MAP)
A$sex_dist <- relab(A$sex_dist, "sex_lab", SEX_MAP)
A$age_sex <- relab(A$age_sex, "sex_lab", SEX_MAP)
A$geo_island <- relab(A$geo_island, "island", ISL_MAP)
A$geo_prov <- relab(A$geo_prov, "island", ISL_MAP)
A$geo_prov <- relab(A$geo_prov, "prov_name", c("Kepulauan Riau" = "Riau Islands", "Tidak diketahui" = "Unknown"))
A$served_rate_island <- relab(A$served_rate_island, "island", ISL_MAP)
A$served_rate_prov <- relab(A$served_rate_prov, "island", ISL_MAP)
A$served_rate_prov <- relab(A$served_rate_prov, "prov_name", c("Kepulauan Riau" = "Riau Islands", "Tidak diketahui" = "Unknown"))
A$setting_split <- relab(A$setting_split, "setting", SET_MAP)
A$util_year <- relab(A$util_year, "level", LVL_MAP)
A$ownership <- relab(A$ownership, "owner", OWN_MAP)
A$referrer_type <- relab(A$referrer_type, "perujuk", REF_MAP)
A$cost_setting <- relab(A$cost_setting, "kategori", KAT_MAP)
A$comorbid <- relab(A$comorbid, "komorbid", COM_MAP)
A$ses_gradient <- relab(A$ses_gradient, "segmen", SEG_MAP)
A$ses_gradient <- relab(A$ses_gradient, "pbi", PBI_MAP)
A$repr_index <- relab(A$repr_index, "char", CHAR_MAP)
A$repr_index <- relab(A$repr_index, "level", LEVEL_MAP)
A$table1 <- relab(A$table1, "char", CHAR_MAP)
A$table1 <- relab(A$table1, "level", LEVEL_MAP)
A$los_class <- relab(A$los_class, "kelas_rs", HOSP_MAP)
display_map <- unlist(jsonlite::fromJSON("data/display_translation_en.json"))
A$cbg_top <- relab(A$cbg_top, "cbg", display_map)
RK$r2023$prov <- relab(RK$r2023$prov, "prov", display_map)
