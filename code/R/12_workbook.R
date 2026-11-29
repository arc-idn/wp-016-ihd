# Step 12. Companion workbook: one workbook of the numbers behind the exhibits (outputs/tables_ihd_jkn.xlsx), one sheet for each table written by wcsv().
# Reads the list XL filled by wcsv() in the chunks of the paper; writes the workbook.
write_workbook <- function() {
  if (requireNamespace("writexl", quietly = TRUE)) {
    sh <- XL[order(names(XL))]
    names(sh) <- substr(names(sh), 1, 31)
    writexl::write_xlsx(sh, file.path(OUT_DIR, "tables_ihd_jkn.xlsx"))
  }
  invisible(normalizePath(OUT_DIR))
}
