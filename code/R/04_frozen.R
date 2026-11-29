# NCD-E-05: exhibits carried from edition 2 (3 July 2026) as printed. Reads data/frozen/published_2026-07-03/ (texts.csv, *.csv, *.svg),
# copied from the card's 2026-07-03 English edition. The code that computed these exhibits was not kept in the folder, so they are
# shown as published, with a note, and are not recomputed. Defines fz_table(), fz_fig() and fz_box() for the report.
FZ <- "data/frozen/published_2026-07-03"
FZ_TXT <- local({ x <- read.csv(file.path(FZ, "texts.csv"), stringsAsFactors = FALSE); setNames(x$text, x$id) })
FZ_NOTE <- "Carried from edition 2 (3 July 2026) as printed; the code that computed it was not kept."
fz_esc <- function(x) gsub("~", "\\\\~", x, fixed = FALSE)
# A table of values exactly as printed in edition 2 (text cells, separators and signs kept).
# The title, unit and note of the exhibit are written in its caption and in the note under it (edition 4), so the table has no header of its own.
fz_table <- function(name) {
  d <- read.csv(file.path(FZ, paste0(name, ".csv")), check.names = FALSE, colClasses = "character", stringsAsFactors = FALSE)
  gt::gt(d) |> gt_arc()
}
# The figure of edition 2 (SVG copied from the edition), with the same note under it.
fz_fig <- function(name) knitr::include_graphics(file.path(FZ, paste0(name, ".svg")))
# An introduction or takeaway box printed with the exhibit (class domain-sub or ktr-box).
fz_box <- function(id, cls) cat(sprintf("\n\n::: {.%s}\n%s\n:::\n\n", cls, fz_esc(FZ_TXT[[id]])))
