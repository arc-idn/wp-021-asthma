# Step 7. House look of the exhibits: the chart colours of the paper (centre palette of the ARC kit, by name), the chart theme with black x and y axes and
# no title (title, unit, limit and source of each exhibit are written in its caption), number formats, and the helper that keeps the numbers behind an
# exhibit for the companion tables. Reads R/arc_style.R (through R/05_setup.R) and the list of denominators of the engine; writes nothing by itself.

# ---- colours: the ARC house palette of the kit; text that names a colour matches these values ----------------------------------
NAVY <- ARC_THEMES$navy[["theme"]]
BLUE <- "#5f8fbf"
RED <- ARC_DEEP
AMBER <- ARC_GOLD
TEAL <- "#1F5E6B"
GREY <- ARC_MUTED
GREEN <- "#7FB6BF"
PURPLE <- "#6E1A34"
ORANGE <- ARC_RUST
COLS6 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE)
GRP_COLS <- c("Status Asthmaticus (J46)" = RED, "Asthma (J45)" = NAVY, "Other" = GREY)
LVL_COLS <- c("FKTP (Primary)" = TEAL, "FKRTL Outpatient" = BLUE, "FKRTL Inpatient" = NAVY)

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all three ----------------------------
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)
plot_annotation <- function(..., title = NULL, subtitle = NULL, caption = NULL) patchwork::plot_annotation(...)

th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
# the source line quoted in the captions
CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024, regular sample | ICD-10 J45 and J46 | first-level facilities and hospitals | weighted by PSTV15"
fmt <- function(x) ifelse(is.na(x), "0", formatC(round(x), format = "d", big.mark = ","))
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
denom <- tibble::tibble(
  yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6
)
jkn24 <- denom$jkn[denom$yr == 2024]
# Keeps the numbers behind an exhibit for the companion tables: outputs/tables/<name>.csv and the workbook (written by write_companion()).
addXL <- function(name, df) {
  XL[[name]] <<- as.data.frame(df)
  invisible(df)
}
# display name of an INA-CBG package whose description is not recorded (the claims of 2015 and 2016 carry the numeric code only)
cbg_disp <- function(x) ifelse(grepl("^[0-9]+$", x), paste0("Package ", x, " (name not recorded)"), x)
# display names of the categories that carried the abbreviation of the earlier engine (the companion tables keep the earlier labels)
disp_acsc <- function(x) {
  x <- sub("Status asthmaticus / asthma inpatient \\(ACSC\\)", "Inpatient claims with an asthma code", x)
  sub("Status asthmaticus inpatient \\(ACSC\\)", "Inpatient claims with an asthma code", x)
}
