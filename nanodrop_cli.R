# Nanodrop processor, command-line version (same calculations and Excel layout as app.R, no browser needed).
#
#   Rscript nanodrop_cli.R --tsv "<nanodrop export.tsv>" --sample-name "Baldissera" --instrument "Astral" [options]
#
# Options (defaults as in the app):
#   --total-volume 40        total volume (µL)
#   --rtc-volume <n>         µL 10X RTC (1/4 dil); default = total volume / 10
#   --conc-factor 0.05       target concentration (µg/µL)
#   --description "<line>"   description line under the table; repeat for several lines
#                            (default: the app's text, computed from --conc-factor)
#   --out <folder or .xlsx>  default: next to the TSV, named <sample name>_<MMDDYY>.xlsx
#   --append-to <file.xlsx>  append the table to an existing workbook's Sheet1 and save <file>_updated.xlsx
#                            (the original file is not changed)
#
# Prints the table and a final line "RESULT_FILE: <path>". Exit status 1 on any error.

suppressPackageStartupMessages({
  if (is.null(getOption("repos")) || getOption("repos")["CRAN"] %in% c("@CRAN@", "")) options(repos = c(CRAN = "https://cloud.r-project.org"))
  for (pkg in c("readr", "dplyr", "openxlsx")) {
    if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
})

args <- commandArgs(trailingOnly = TRUE)
get_opt <- function(flag, default = NULL) { i <- match(flag, args); if (!is.na(i) && i < length(args)) args[i + 1] else default }
get_all <- function(flag) { i <- which(args == flag); if (length(i)) args[i + 1] else character(0) }
fail <- function(...) { cat("ERROR:", ..., "\n"); quit(save = "no", status = 1) }

tsv <- get_opt("--tsv")
if (is.null(tsv) || !file.exists(tsv)) fail("give an existing --tsv file")
sample_name <- get_opt("--sample-name", "")
instrument  <- get_opt("--instrument", "")
tv  <- as.numeric(get_opt("--total-volume", "40"))
cf  <- as.numeric(get_opt("--conc-factor", "0.05"))
rtc <- as.numeric(get_opt("--rtc-volume", NA)); if (is.na(rtc)) rtc <- tv / 10
descriptions <- get_all("--description")
if (!length(descriptions)) {   # the app's default text, computed from the concentration factor
  descriptions <- c("Samples dissolved in 30ul LB (98%H2O, 2%ACN, 0.2%TFA)",
                    paste0("#for ", sprintf("%.3f", cf * 5), "ug (calc) on column (5ul injection at ", cf, " ug/ul)"))
}

# ---- read and detect columns (as in app.R) ----
df <- tryCatch(read_tsv(tsv, show_col_types = FALSE), error = function(e) fail("could not read TSV:", e$message))
col_names <- colnames(df)
sample_col_idx  <- which(grepl("sample.*id|sample.*name|^sample$", col_names, ignore.case = TRUE))[1]
protein_col_idx <- which(grepl("protein|conc.*ug|concentration", col_names, ignore.case = TRUE))[1]
a280_col_idx    <- which(grepl("280|a280|abs.*280", col_names, ignore.case = TRUE))[1]
ratio_col_idx   <- which(grepl("260.*280|ratio|260/280", col_names, ignore.case = TRUE))[1]
if (is.na(sample_col_idx) || is.na(protein_col_idx)) {
  fail("could not find the Sample ID/Name and Protein Conc columns. Columns in this file: ", paste(col_names, collapse = ", "))
}

parse_datetime <- function(df) {   # app.R uses the first format that parses; otherwise row order
  idx <- which(grepl("date|time|created|modified|measured", colnames(df), ignore.case = TRUE))[1]
  if (!is.na(idx)) {
    parsed <- suppressWarnings(as.POSIXct(df[[idx]], format = "%m/%d/%Y %I:%M:%S %p"))
    if (!all(is.na(parsed))) return(parsed)
  }
  seq_len(nrow(df))
}

df$sample_id <- df[[sample_col_idx]]
df$protein <- as.numeric(df[[protein_col_idx]])
df$a280  <- if (!is.na(a280_col_idx))  as.numeric(df[[a280_col_idx]])  else df$protein
df$ratio <- if (!is.na(ratio_col_idx)) as.numeric(df[[ratio_col_idx]]) else rep(1.8, nrow(df))
df$datetime_order <- parse_datetime(df)

Sample <- df %>%
  filter(!is.na(sample_id), sample_id != "") %>%
  arrange(datetime_order) %>%
  group_by(sample_id) %>%
  summarise(
    `Reading 1` = round(mean(protein, na.rm = TRUE), 3),
    `Reading 2` = round(mean(a280, na.rm = TRUE), 3),
    `A260/A280` = round(mean(ratio, na.rm = TRUE), 2),
    first_datetime = min(datetime_order, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(first_datetime) %>%
  select(-first_datetime) %>%
  mutate(
    `nanodrop conc (ug/ul)` = round((`Reading 1` + `Reading 2`) / 2, 3),
    `Total volume` = tv,
    `ul 10X RTC (1/4dil)` = rtc,
    `ul sample needed#` = round(cf * tv / `nanodrop conc (ug/ul)`, 2),
    `ul LB added` = round(tv - `ul 10X RTC (1/4dil)` - `ul sample needed#`, 2)
  ) %>%
  rename(Samples = sample_id) %>%
  select(Samples, `Reading 1`, `Reading 2`, `A260/A280`, `nanodrop conc (ug/ul)`,
         `ul sample needed#`, `ul 10X RTC (1/4dil)`, `ul LB added`, `Total volume`)

date_string <- format(Sys.Date(), "%m%d%y")
title <- paste0(sample_name, "_", date_string, "(", instrument, ")")

# ---- write the workbook ----
append_to <- get_opt("--append-to")
if (is.null(append_to)) {
  wb <- createWorkbook(); addWorksheet(wb, "Sheet1"); sheet <- "Sheet1"
  start_row <- 1; header_row <- 2; data_rows <- (header_row + 1):(header_row + nrow(Sample))
  writeData(wb, sheet, title, startCol = 1, startRow = start_row, colNames = FALSE)
  addStyle(wb, sheet, createStyle(textDecoration = "bold"), rows = start_row, cols = 1, gridExpand = TRUE)
  writeData(wb, sheet, Sample, startCol = 1, startRow = header_row, colNames = TRUE)
  addStyle(wb, sheet, createStyle(textDecoration = "bold", border = "TopBottomLeftRight", borderStyle = "thin"), rows = header_row, cols = 1, gridExpand = TRUE)
  addStyle(wb, sheet, createStyle(textDecoration = "bold", halign = "center", wrapText = TRUE, border = "TopBottomLeftRight", borderStyle = "thin"), rows = header_row, cols = 2:ncol(Sample), gridExpand = TRUE)
  addStyle(wb, sheet, createStyle(border = "TopBottomLeftRight", borderStyle = "thin"), rows = data_rows, cols = 1, gridExpand = TRUE)
  addStyle(wb, sheet, createStyle(halign = "center", border = "TopBottomLeftRight", borderStyle = "thin"), rows = data_rows, cols = 2:ncol(Sample), gridExpand = TRUE)
  setColWidths(wb, sheet, cols = 1, widths = max(10, max(nchar(as.character(c(colnames(Sample)[1], Sample[[1]])))) * 1.2))
  writeData(wb, sheet, data.frame(V1 = descriptions), startCol = 1, startRow = header_row + nrow(Sample) + 1, colNames = FALSE)
  pageSetup(wb, sheet, orientation = "landscape", paperSize = 1)
  default_name <- paste0(if (nzchar(sample_name)) sample_name else "nanodrop_results", "_", date_string, ".xlsx")
} else {
  if (!file.exists(append_to)) fail("--append-to file not found:", append_to)
  wb <- loadWorkbook(append_to); sheet <- "Sheet1"
  existing <- tryCatch(read.xlsx(append_to, sheet = sheet, colNames = FALSE, skipEmptyRows = FALSE), error = function(e) NULL)
  start_row <- if (!is.null(existing)) nrow(existing) + 2 else 1
  header_row <- start_row + 1; data_rows <- (header_row + 1):(header_row + nrow(Sample))
  writeData(wb, sheet, title, startCol = 1, startRow = start_row, colNames = FALSE)
  addStyle(wb, sheet, createStyle(textDecoration = "bold"), rows = start_row, cols = 1, gridExpand = TRUE)
  writeData(wb, sheet, Sample, startCol = 1, startRow = header_row, colNames = TRUE)
  addStyle(wb, sheet, createStyle(textDecoration = "bold"), rows = header_row, cols = 1:ncol(Sample), gridExpand = TRUE)
  addStyle(wb, sheet, createStyle(textDecoration = "bold", halign = "center", wrapText = TRUE), rows = header_row, cols = 2:ncol(Sample), gridExpand = TRUE)
  addStyle(wb, sheet, createStyle(halign = "center"), rows = data_rows, cols = 2:ncol(Sample), gridExpand = TRUE)
  writeData(wb, sheet, data.frame(V1 = descriptions), startCol = 1, startRow = header_row + nrow(Sample) + 1, colNames = FALSE)
  default_name <- paste0(tools::file_path_sans_ext(basename(append_to)), "_updated.xlsx")
}

out <- get_opt("--out", dirname(normalizePath(if (is.null(append_to)) tsv else append_to)))
out_file <- if (grepl("\\.xlsx$", out, ignore.case = TRUE)) out else file.path(out, default_name)
dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
saveWorkbook(wb, out_file, overwrite = TRUE)

cat(title, "\n")
print(as.data.frame(Sample), row.names = FALSE)
if (any(Sample$`ul LB added` < 0, na.rm = TRUE)) cat("WARNING: some samples are too dilute (negative 'ul LB added')\n")
cat("RESULT_FILE:", normalizePath(out_file), "\n")
