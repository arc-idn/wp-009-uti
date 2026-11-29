# Step 10. Companion workbook: every table and every figure data set of the paper, one sheet each, in outputs/uti_jkn_companion_tables.xlsx.
# Reads the list XL that the exhibits fill (R/05_house.R); called in the last chunk of the paper.
write_workbook <- function() {
  sh <- XL[order(names(XL))]
  names(sh) <- substr(gsub("[^A-Za-z0-9_]", "_", names(sh)), 1, 31)
  writexl::write_xlsx(sh, file.path(OUT_DIR, "uti_jkn_companion_tables.xlsx"))
  invisible(names(sh))
}
