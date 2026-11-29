# Step 3 of the paper. House look of the exhibits: centre palette (INF, teal) by name, chart theme, number format, and the helpers that
# write the numbers behind every exhibit to outputs/tables/ (addXL, fig_xl and ex_tab).
# Reads R/arc_style.R (through R/04_setup.R) and the list A (R/01_bundle.R); writes nothing by itself.

CODE <- "INF-H-02"

## ---- House chart theme from R/arc_style.R, centre palette (INF: teal) by name ---------------------------------------
th   <- function(b = 12) theme_arc(b)
NAVY <- arc_palette("INF", "lead"); BLUE <- arc_palette("INF", "tint"); TEAL <- ARC_FIX[["teal"]]; AMBER <- arc_palette("INF", "accent")
RED <- ARC_FIX[["rust"]]; PURPLE <- ARC_FIX[["purple"]]; GREEN <- ARC_FIX[["green"]]; ORANGE <- ARC_FIX[["orange"]]; GREY <- ARC_FIX[["grey"]]
COLS6 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE)
GRP_COLS <- c("Pyelonephritis / upper UTI (N10-N13)" = RED, "Cystitis / lower UTI (N30)" = AMBER,
              "Unspecified UTI (N39)" = BLUE, "Other" = GREY)
LVL_COLS <- c("FKTP (Primary care)" = TEAL, "FKRTL Outpatient" = BLUE, "FKRTL Inpatient" = NAVY)
SEX_COLS <- c("Female" = PURPLE, "Male" = TEAL)

fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
bnf <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")      # billion rupiah, whole numbers with separators
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))

# DJSN national JKN membership by year, in people: the denominator of the served rate per 100,000 members, as in the earlier editions
denom <- tibble::tibble(yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6)

# province names by BPS code (for the member-facility figure and its numbers)
PROV_NAMES <- tibble::tibble(prov = c(11:19, 21, 31:36, 51:53, 61:65, 71:76, 81, 82, 91, 94:98),
  prov_name = c("Aceh", "Sumut", "Sumbar", "Riau", "Jambi", "Sumsel", "Bengkulu", "Lampung", "Babel", "Kepri", "DKI Jakarta", "Jabar", "Jateng", "DIY", "Jatim", "Banten", "Bali", "NTB", "NTT",
                "Kalbar", "Kalteng", "Kalsel", "Kaltim", "Kaltara", "Sulut", "Sulteng", "Sulsel", "Sultra", "Gorontalo", "Sulbar", "Maluku", "Malut", "Papua Barat", "Papua", "Papua Barat Daya",
                "Papua Selatan", "Papua Tengah", "Papua Pegunungan"))

## ---- Companion tables: every exhibit writes the numbers it shows to outputs/tables/<name>.csv --------------------------
XL <- list()
addXL <- function(name, df) {
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(gsub("[^A-Za-z0-9_]", "_", name), ".csv")), row.names = FALSE)
  invisible(df)
}
# the figures pass the data first (pipe), so the name comes second
fig_xl <- function(df, name) addXL(name, df)

## ---- A table of the paper: a pipe table; the data are written as they stand (before any formatting) to outputs/tables/<name>.csv ----
## `name = NULL` writes nothing (the same numbers are already in the file of the figure). `digits` names the columns shown with a fixed
## number of decimals; other numeric columns are whole numbers with a thousands separator, except years; `labels` renames columns for the
## reader; numeric columns are right-aligned, text columns left-aligned.
ex_tab <- function(data, name = NULL, labels = NULL, digits = NULL, show = NULL, right = NULL) {
  if (!is.null(name)) addXL(name, data)
  d <- as.data.frame(data, check.names = FALSE); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  if (!is.null(show)) d <- d[, show, drop = FALSE]
  align <- ifelse(vapply(d, is.numeric, logical(1)) | names(d) %in% right, "r", "l")
  for (cn in names(d)) if (is.numeric(d[[cn]]))
    d[[cn]] <- if (cn %in% names(digits)) ifelse(is.na(d[[cn]]), "-", formatC(d[[cn]], format = "f", digits = digits[[cn]], big.mark = ","))
               else if (cn %in% c("Year", "year", "yr")) ifelse(is.na(d[[cn]]), "-", as.character(d[[cn]]))
               else ifelse(is.na(d[[cn]]), "-", formatC(d[[cn]], format = "f", digits = 0, big.mark = ","))
  if (!is.null(labels)) names(d)[match(names(labels), names(d))] <- unlist(labels)
  knitr::kable(d, format = "pipe", align = align, row.names = FALSE)
}
