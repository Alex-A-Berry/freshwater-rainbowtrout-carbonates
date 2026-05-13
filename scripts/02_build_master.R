# scripts/02_build_master.R
# Purpose: Build the master dataset from scratch (Fish_ID x flux_h)
# Inputs:  data_processed/raw_imports.rds
# Outputs: data_processed/master_table.rds
#          data_processed/master_table.csv
#          outputs/join_report.txt

source(here::here("scripts", "00_setup.R"))

raw <- readRDS(file.path(data_processed, "raw_imports.rds"))

# ---------------------------
# 1) Pull and prep FEED data
# ---------------------------
feed <- raw[["Feed.consumed.flux.week"]] %>%
  dplyr::rename(
    Fish_ID = Tank,
    Diet = Treatment
  ) %>%
  dplyr::mutate(
    Fish_ID = as.character(Fish_ID),
    Diet = as.character(Diet),
    fish_mass_kg = `BW (end)` / 1000,
    ration_consumed_pct = `% consumed`
  ) %>%
  dplyr::select(Fish_ID, Diet, fish_mass_kg, ration_consumed_pct)

# ---------------------------
# 2) Combine all TAC workbooks
# ---------------------------
tac_names <- names(raw)[grepl("^TAC__", names(raw))]

tac_all <- dplyr::bind_rows(
  lapply(tac_names, function(nm) {
    df <- raw[[nm]]
    df$source_workbook <- nm
    df
  })
)

if ("...10" %in% names(tac_all) && !("umol carbonate" %in% names(tac_all))) {
  names(tac_all)[names(tac_all) == "...10"] <- "umol carbonate"
}

tac_all <- tac_all %>%
  dplyr::mutate(
    Fish_ID = as.character(Fish_ID),
    flux_h  = as.numeric(flux_h),
    total_titration_volume_L =
      (20 +
         `Volume of acid added to reach pH 3.89 (ml)` +
         `Volume of base added to reach starting pH (ml)`) / 1000
  )

tac_keep <- tac_all %>%
  dplyr::select(
    Fish_ID, flux_h,
    umol_carbonate = `umol carbonate`,
    total_titration_volume_L,
    date, ampm,
    source_workbook
  )

tac_key <- tac_keep %>%
  dplyr::arrange(Fish_ID, flux_h) %>%
  dplyr::group_by(Fish_ID, flux_h) %>%
  dplyr::summarise(
    umol_carbonate = dplyr::first(umol_carbonate[!is.na(umol_carbonate)]),
    total_titration_volume_L = dplyr::first(total_titration_volume_L[!is.na(total_titration_volume_L)]),
    date = dplyr::first(date[!is.na(date)]),
    ampm = dplyr::first(ampm[!is.na(ampm)]),
    source_workbook = dplyr::first(source_workbook),
    .groups = "drop"
  )

# ---------------------------
# 3) Cations precipitates
# ---------------------------
cations <- raw[["Cations.precipitates"]] %>%
  dplyr::mutate(
    Fish_ID = as.character(Fish_ID),
    flux_h  = as.numeric(flux_h)
  ) %>%
  dplyr::select(
    Fish_ID, flux_h,
    Mg_umol_L = Cations.Magnesium.Concentration,
    Ca_umol_L = Cations.Calcium.Concentration
  )

# ---------------------------
# QC: duplicate cation rows that will be averaged (where samples were run on ion chromatorgaphy more than once)
# ---------------------------
cations_duplicate_report <- cations %>%
  dplyr::arrange(Fish_ID, flux_h) %>%
  dplyr::group_by(Fish_ID, flux_h) %>%
  dplyr::mutate(
    n_rows_for_key = dplyr::n(),
    row_within_key = dplyr::row_number()
  ) %>%
  dplyr::filter(n_rows_for_key > 1) %>%
  dplyr::summarise(
    n_rows_for_key = dplyr::first(n_rows_for_key),
    Mg_values = paste(Mg_umol_L, collapse = "; "),
    Ca_values = paste(Ca_umol_L, collapse = "; "),
    Mg_unique_values = dplyr::n_distinct(Mg_umol_L, na.rm = TRUE),
    Ca_unique_values = dplyr::n_distinct(Ca_umol_L, na.rm = TRUE),
    Mg_average_used = mean(Mg_umol_L, na.rm = TRUE),
    Ca_average_used = mean(Ca_umol_L, na.rm = TRUE),
    Mg_action = dplyr::case_when(
      Mg_unique_values <= 1 ~ "duplicate rows identical - averaging has no effect",
      TRUE ~ "different duplicate Mg values averaged"
    ),
    Ca_action = dplyr::case_when(
      Ca_unique_values <= 1 ~ "duplicate rows identical - averaging has no effect",
      TRUE ~ "different duplicate Ca values averaged"
    ),
    .groups = "drop"
  )

print(cations_duplicate_report, n = Inf)

write.csv(
  cations_duplicate_report,
  file.path(outputs, "cations_duplicate_averaging_report.csv"),
  row.names = FALSE
)

cations_key <- cations %>%
  dplyr::group_by(Fish_ID, flux_h) %>%
  dplyr::summarise(
    Mg_umol_L = mean(Mg_umol_L, na.rm = TRUE),
    Ca_umol_L = mean(Ca_umol_L, na.rm = TRUE),
    .groups = "drop"
  )

# ---------------------------
# 4) Build skeleton master: Fish_ID x flux_h
# ---------------------------
fish_ids <- sort(unique(feed$Fish_ID))

flux_vals <- sort(unique(c(tac_key$flux_h, cations_key$flux_h)))
flux_vals <- flux_vals[!is.na(flux_vals)]
if (length(flux_vals) == 0) flux_vals <- seq(12, 120, by = 12)

master <- tidyr::expand_grid(
  Fish_ID = fish_ids,
  flux_h = flux_vals
) %>%
  dplyr::arrange(Fish_ID, flux_h)

# ---------------------------
# 5) Join everything in
# ---------------------------
master2 <- master %>%
  dplyr::left_join(feed, by = "Fish_ID") %>%
  dplyr::left_join(tac_key, by = c("Fish_ID", "flux_h")) %>%
  dplyr::left_join(cations_key, by = c("Fish_ID", "flux_h")) %>%
  dplyr::mutate(
    Mg_umol = Mg_umol_L * total_titration_volume_L,
    Ca_umol = Ca_umol_L * total_titration_volume_L
  )

# ---------------------------
# 6) Join report
# ---------------------------
report_lines <- c(
  "JOIN REPORT",
  "===========",
  paste0("Fish in feed: ", length(unique(feed$Fish_ID))),
  paste0("Flux values used: ", paste(sort(unique(master$flux_h)), collapse = ", ")),
  "",
  paste0("Rows in master: ", nrow(master2)),
  paste0("Rows with TAC carbonate: ", sum(!is.na(master2$umol_carbonate))),
  paste0("Rows with TAC titration volume: ", sum(!is.na(master2$total_titration_volume_L))),
  paste0("Rows with cations Mg: ", sum(!is.na(master2$Mg_umol_L))),
  paste0("Rows with cations Ca: ", sum(!is.na(master2$Ca_umol_L))),
  "",
  "Fish IDs present in feed but missing entirely from TAC:",
  paste(setdiff(unique(feed$Fish_ID), unique(tac_key$Fish_ID)), collapse = ", "),
  "",
  "Fish IDs present in feed but missing entirely from cations:",
  paste(setdiff(unique(feed$Fish_ID), unique(cations_key$Fish_ID)), collapse = ", ")
)

if (!dir.exists(outputs)) dir.create(outputs, recursive = TRUE)
writeLines(report_lines, file.path(outputs, "join_report.txt"))

# ---------------------------
# Subsample correction
# ---------------------------
subsamples <- raw[["Subsample_conversion"]] %>%
  dplyr::transmute(
    Fish_ID = as.character(Fish_ID),
    flux_h  = as.numeric(flux_h),
    date    = as.Date(date),
    ampm    = as.character(ampm),
    factor_to_multiply_by = as.numeric(`Factor to multiply by`)
  )

master2 <- master2 %>%
  dplyr::left_join(
    subsamples,
    by = c("Fish_ID", "flux_h", "date", "ampm")
  ) %>%
  dplyr::mutate(
    factor_to_multiply_by = dplyr::coalesce(factor_to_multiply_by, 1),
    corrected_umol_carbonate = umol_carbonate * factor_to_multiply_by,
    corrected_Mg_umol        = Mg_umol        * factor_to_multiply_by,
    corrected_Ca_umol        = Ca_umol        * factor_to_multiply_by
  )

print(table(master2$factor_to_multiply_by == 1, useNA = "ifany"))

# ---------------------------
# Flux lengths
# ---------------------------
flux_raw <- raw[["Flux_lengths"]]

duration_hours_wrap <- function(start_dt, end_dt) {
  start_dt <- as.POSIXct(start_dt)
  end_dt   <- as.POSIXct(end_dt)
  
  out <- rep(NA_real_, length(start_dt))
  ok <- !is.na(start_dt) & !is.na(end_dt)
  if (!any(ok)) return(out)
  
  s <- start_dt[ok]
  e <- end_dt[ok]
  e <- ifelse(e < s, e + lubridate::days(1), e)
  
  out[ok] <- as.numeric(difftime(e, s, units = "hours"))
  out
}

flux_by_rack <- flux_raw %>%
  dplyr::mutate(flux_h = as.numeric(Flux) * 12) %>%
  tidyr::pivot_longer(
    cols = -c(Flux, flux_h),
    names_to = "col",
    values_to = "time_dt"
  ) %>%
  dplyr::mutate(
    rack = dplyr::case_when(
      grepl("^Rack A", col) ~ "A",
      grepl("^Rack B", col) ~ "B",
      grepl("^Rack C", col) ~ "C",
      grepl("^Rack D", col) ~ "D",
      grepl("^Rack E", col) ~ "E",
      TRUE ~ NA_character_
    ),
    type = dplyr::case_when(
      grepl("Start", col, ignore.case = TRUE) ~ "start",
      grepl("End", col, ignore.case = TRUE) ~ "end",
      TRUE ~ NA_character_
    )
  ) %>%
  dplyr::filter(!is.na(rack), !is.na(type)) %>%
  dplyr::select(flux_h, rack, type, time_dt) %>%
  tidyr::pivot_wider(names_from = type, values_from = time_dt) %>%
  dplyr::mutate(
    flux_duration_h = duration_hours_wrap(start, end)
  ) %>%
  dplyr::select(flux_h, rack, start, end, flux_duration_h)

print(flux_by_rack)

fish_map <- tidyr::expand_grid(
  rack = c("A", "B", "C", "D", "E"),
  fish_n = 1:6
) %>%
  dplyr::mutate(Fish_ID = paste0(rack, fish_n)) %>%
  dplyr::select(rack, Fish_ID)

flux_by_fish <- flux_by_rack %>%
  dplyr::left_join(fish_map, by = "rack", relationship = "many-to-many") %>%
  dplyr::select(Fish_ID, flux_h, flux_duration_h)

master2 <- master2 %>%
  dplyr::left_join(flux_by_fish, by = c("Fish_ID", "flux_h"))

# ---------------------------
# Derived carbonate metrics
# ---------------------------
master2 <- master2 %>%
  dplyr::mutate(
    carbonate_excreted_umol_kg = corrected_umol_carbonate / fish_mass_kg,
    carbonate_excretion_rate_umol_kg_h =
      carbonate_excreted_umol_kg / flux_duration_h
  ) %>%
  dplyr::arrange(Fish_ID, flux_h) %>%
  dplyr::group_by(Fish_ID) %>%
  dplyr::mutate(
    cumulative_carbonate_excretion_umol_kg =
      cumsum(dplyr::coalesce(carbonate_excreted_umol_kg, 0))
  ) %>%
  dplyr::ungroup()

# ---------------------------
# 7) Save
# ---------------------------
saveRDS(master2, file.path(data_processed, "master_table.rds"))
write.csv(master2, file.path(data_processed, "master_table.csv"), row.names = FALSE)

message("Saved master table:")
message(" - ", file.path(data_processed, "master_table.rds"))
message(" - ", file.path(data_processed, "master_table.csv"))
message("Saved join report:")
message(" - ", file.path(outputs, "join_report.txt"))