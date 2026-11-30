# Step 11. The companion tables: every table behind an exhibit (list XL, filled by addXL()) is written to outputs/tables/<name>.csv and, one sheet for
# each table, to outputs/asthma_jkn_companion_tables.xlsx. Reads XL; writes outputs/tables/ and the workbook.
write_companion <- function() {
  xlpath <- file.path(OUT_DIR, "asthma_jkn_companion_tables.xlsx")
  XL2 <- lapply(XL, function(d) {
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
    as.data.frame(d)
  })
  names(XL2) <- substr(names(XL2), 1, 31)
  writexl::write_xlsx(XL2, xlpath)
  dir.create(file.path(OUT_DIR, "tables"), showWarnings = FALSE)
  for (nm in names(XL2)) write.csv(XL2[[nm]], file.path(OUT_DIR, "tables", paste0(nm, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
