# Step 7. House look of the exhibits: the chart colours of the paper (centre palette of the ARC kit, by name), the chart theme with black x and y
# axes and no title (title, unit, limit and source of each exhibit are written in its caption), number formats and the helper that writes the numbers
# behind every exhibit to outputs/tables/ and to tables/. Reads R/arc_style.R (through R/05_setup.R) and A (R/06_load.R); writes nothing by itself.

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
NAVY2 <- NAVY
INKLAB <- NAVY
STEEL <- BLUE
ARCBR <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE, GREEN, ORANGE, GREY)
SEQ <- c(arc_palette("NCD", "seq")[1], arc_palette("NCD", "seq")[6])   # light to centre colour, table heat
SEQ_R <- c("#F6E9E2", ARC_DEEP)                                          # light to deep rust, where more is worse
ABLAB <- c("<40", "40-54", "55-64", "65-74", "75+")
SEV_COLS <- c("2 Mild" = TEAL, "3 Moderate" = AMBER, "4 Severe" = RED, "9 Other" = GREY)
LVL_COLS <- c("Outpatient" = BLUE, "Inpatient" = NAVY, "RJ" = BLUE, "RI" = NAVY)
ABAND_COLS <- c("<40" = TEAL, "40-54" = GREEN, "55-64" = AMBER, "65-74" = ORANGE, "75+" = RED)
ISL_COLS <- c("Java" = NAVY, "Sumatra" = BLUE, "Sulawesi" = TEAL, "Kalimantan" = AMBER, "Bali-Nusra" = GREEN, "Maluku-Papua" = PURPLE, "Unknown" = GREY)

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all three ----------------------------
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)
plot_annotation <- function(..., title = NULL, subtitle = NULL, caption = NULL) patchwork::plot_annotation(...)

th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
# the source line quoted in the captions
CAP <- "Source: BPJS Kesehatan Sample Data (served cohort 2017-2024) | regular sample (household ~1%) | chronic CHD I20/24/25 (FKL15A or SDX) | weighted PSTV15 (national projection of JKN members)"
fmt <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
fmt1 <- function(x) formatC(as.numeric(x), format = "f", digits = 1, big.mark = ",")
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
pc2 <- function(x) paste0(formatC(x, format = "f", digits = 2), "%")
yrx <- function() scale_x_continuous(breaks = 2017:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
icdname <- function(code) { d <- ICDLAB$disease[match(code, ICDLAB$icd3)]; ifelse(is.na(d) | d == "", "(see ICD-10)", d) }

# ---- companion tables: wcsv keeps the numbers behind an exhibit for the workbook and writes them to outputs/tables/<name>.csv ----------
# The slide deck (analysis/deck/build_deck.py) reads the same csv files from tables/, so they are written there as well.
wcsv <- function(df, name) {
  XL[[name]] <<- as.data.frame(df)
  write.csv(as.data.frame(df), file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  write.csv(as.data.frame(df), file.path("tables", paste0(name, ".csv")), row.names = FALSE)
  df
}
