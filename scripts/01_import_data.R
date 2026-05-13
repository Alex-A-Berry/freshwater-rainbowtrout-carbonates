# scripts/01_import_data.R
# Purpose: Read *all* raw Excel inputs from data_raw/,
#          import ONLY the FIRST sheet of each workbook,
#          apply standardised cleaning/parsing (TAC/Cations/Subsample),
#          then save to data_processed/.

source(here::here("scripts", "00_setup.R"))

# ---- Helpers ----
parse_dmy_safe <- function(x) suppressWarnings(lubridate::dmy(x))

extract_from_string <- function(x) {
  x2 <- trimws(as.character(x))
  
  fish_id <- ifelse(
    is.na(x2) | x2 == "",
    NA_character_,
    sub("^\\s*([A-Za-z]+\\d+)\\b.*", "\\1", x2)
  )
  
  date_str <- ifelse(
    grepl("\\b\\d{1,2}/\\d{1,2}/\\d{2}\\b", x2),
    sub(".*?\\b(\\d{1,2}/\\d{1,2}/\\d{2})\\b.*", "\\1", x2),
    NA_character_
  )
  date <- parse_dmy_safe(date_str)
  
  ampm <- ifelse(grepl("\\bAM\\b", x2), "AM",
                 ifelse(grepl("\\bPM\\b", x2), "PM", NA_character_))
  
  flux_h <- ifelse(
    grepl("(\\d+)\\s*h\\b", x2),
    as.numeric(sub(".*?(\\d+)\\s*h\\b.*", "\\1", x2)),
    NA_real_
  )
  
  tibble::tibble(Fish_ID = fish_id, date = date, ampm = ampm, flux_h = flux_h)
}

read_workbook_first_sheet <- function(path) {
  sheets <- readxl::excel_sheets(path)
  first_sheet <- sheets[1]
  df <- readxl::read_excel(path, sheet = first_sheet)
  list(df = df, first_sheet = first_sheet)
}

# ---- Cleaners ----
clean_tac_total_alk <- function(df) {
  if (!("Sample tanks" %in% names(df))) return(df)
  
  # Drop rows where Sample tanks is blank
  keep <- !is.na(df[["Sample tanks"]]) & trimws(df[["Sample tanks"]]) != ""
  df <- df[keep, , drop = FALSE]
  
  # Drop unused columns
  drop_cols <- c(
    "salinity",
    "collection date",
    "Volume of sample (ml)",
    "Concentration of HCO3- and CO32- in sample (uequiv/l)"
  )
  df <- df[, setdiff(names(df), drop_cols), drop = FALSE]
  
  # Standardise carbonate col name if it came in as ...10
  if ("...10" %in% names(df) && !("umol carbonate" %in% names(df))) {
    names(df)[names(df) == "...10"] <- "umol carbonate"
  }
  
  # Force-calculate umol carbonate from ue_col / 2
  ue_col <- "Amount of acid required to titrate all HCO3- and CO32- in sample (uequiv)"
  if (ue_col %in% names(df)) {
    df[["umol carbonate"]] <- as.numeric(df[[ue_col]]) / 2
  } else {
    warning("TAC sheet missing expected column: ", ue_col)
  }
  
  # Add parsed columns
  df <- dplyr::bind_cols(df, extract_from_string(df[["Sample tanks"]]))
  
  df
}

clean_cations_precipitates <- function(df) {
  if (!("Ident" %in% names(df))) return(df)
  
  df$Ident <- as.character(df$Ident)
  df <- df[!is.na(df$Ident) & trimws(df$Ident) != "", , drop = FALSE]
  df <- df[!grepl("^\\s*Std", df$Ident, ignore.case = TRUE), , drop = FALSE]
  
  df <- dplyr::bind_cols(df, extract_from_string(df$Ident))
  df
}

clean_subsample_conversion <- function(df) {
  if (!("Sample" %in% names(df))) return(df)
  
  df$Sample <- as.character(df$Sample)
  df <- df[!is.na(df$Sample) & trimws(df$Sample) != "", , drop = FALSE]
  
  df <- dplyr::bind_cols(df, extract_from_string(df$Sample))
  df
}

# ---- Find all .xlsx files ----
xlsx_files <- list.files(
  path = data_raw,
  pattern = "\\.xlsx$",
  full.names = TRUE,
  recursive = TRUE
)
if (length(xlsx_files) == 0) stop("No .xlsx files found inside data_raw/.")

# ---- Stable names ----
rel_paths <- sub(
  paste0("^", gsub("\\\\", "/", normalizePath(data_raw)), "/?"),
  "",
  gsub("\\\\", "/", normalizePath(xlsx_files))
)

workbook_names <- tools::file_path_sans_ext(rel_paths)
workbook_names <- gsub("[/\\\\]", "__", workbook_names)
workbook_names <- make.names(workbook_names, unique = TRUE)

# ---- Import first sheet only ----
message("Found ", length(xlsx_files), " .xlsx files. Importing FIRST sheet only...")

raw_imports <- vector("list", length(xlsx_files))
names(raw_imports) <- workbook_names
first_sheet_names <- character(length(xlsx_files))

for (i in seq_along(xlsx_files)) {
  f <- xlsx_files[i]
  nm <- workbook_names[i]
  message("[", i, "/", length(xlsx_files), "] ", nm)
  
  res <- read_workbook_first_sheet(f)
  raw_imports[[nm]] <- res$df
  first_sheet_names[i] <- res$first_sheet
}

# =============================================================================
# APPLY STANDARDISED CLEANING / PARSING
# =============================================================================

# 1) TAC: APPLY CLEANING 
tac_workbooks <- names(raw_imports)[grepl("^TAC__", names(raw_imports))]
if (length(tac_workbooks) > 0) {
  for (wb in tac_workbooks) {
    raw_imports[[wb]] <- clean_tac_total_alk(raw_imports[[wb]])
  }
  message("Cleaned TAC workbooks: ", length(tac_workbooks))
} else {
  message("No TAC workbooks found (names starting with 'TAC__').")
}

# 2) Cations precipitates
if ("Cations.precipitates" %in% names(raw_imports)) {
  raw_imports[["Cations.precipitates"]] <- clean_cations_precipitates(raw_imports[["Cations.precipitates"]])
  message("Cleaned Cations.precipitates (removed Std rows + parsed Ident).")
}

# 3) Subsample_conversion
if ("Subsample_conversion" %in% names(raw_imports)) {
  raw_imports[["Subsample_conversion"]] <- clean_subsample_conversion(raw_imports[["Subsample_conversion"]])
  message("Cleaned Subsample_conversion (parsed Sample).")
}

# =============================================================================
# SAVE
# =============================================================================
saveRDS(raw_imports, file = file.path(data_processed, "raw_imports.rds"))

file_index <- data.frame(
  workbook_name = workbook_names,
  relative_path = rel_paths,
  first_sheet = first_sheet_names,
  stringsAsFactors = FALSE
)
write.csv(file_index, file.path(data_processed, "raw_file_index.csv"), row.names = FALSE)

message("\nDone.")
message("Saved: ", file.path(data_processed, "raw_imports.rds"))
message("Index: ", file.path(data_processed, "raw_file_index.csv"))
