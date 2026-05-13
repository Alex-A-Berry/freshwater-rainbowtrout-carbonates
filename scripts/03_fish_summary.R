# scripts/03_fish_summary.R
# Purpose: Collapse master_table to one row per fish for per-fish analyses,
#          flag low-feeders for SI/reviewer transparency,
#          keep an analysis-ready filtered fish_summary,
#          join Ca intake (umol),
#          compute % of EXTRA Ca excreted as carbonate using MASS-SPECIFIC carbonate baseline,
#          compute the proportion of carbonate excreted by 60 h,
#          identify the population-level peak mean excretion window per diet,
#          and create diet-level summary for fish that consumed >90% of ration.

source(here::here("scripts", "00_setup.R"))

# ---- Load master ----
master2 <- readRDS(file.path(data_processed, "master_table.rds"))

# ---- Fish-level summary (one row per fish) ----
fish_summary_all <- master2 %>%
  dplyr::group_by(Fish_ID, Diet) %>%
  dplyr::summarise(
    fish_mass_kg = dplyr::first(fish_mass_kg),
    ration_consumed_pct = dplyr::first(ration_consumed_pct),
    
    sum_corrected_Mg_umol = sum(corrected_Mg_umol, na.rm = TRUE),
    sum_corrected_Ca_umol = sum(corrected_Ca_umol, na.rm = TRUE),
    
    sum_corrected_umol_carbonate = sum(corrected_umol_carbonate, na.rm = TRUE),
    sum_carbonate_excreted_umol_kg = sum(carbonate_excreted_umol_kg, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    excluded = dplyr::if_else(
      !is.na(ration_consumed_pct) & ration_consumed_pct >= 90,
      "N",
      "Y"
    )
  )

# ---- Add proportion of carbonate excreted by 60 h (per fish) ----
# 60 h collection corresponds to nominal midpoint 54 h => flux_h == 48
prop_by60_fish <- master2 %>%
  dplyr::filter(!is.na(cumulative_carbonate_excretion_umol_kg)) %>%
  dplyr::group_by(Fish_ID, Diet) %>%
  dplyr::summarise(
    cum_by60 = dplyr::if_else(
      any(flux_h == 48),
      cumulative_carbonate_excretion_umol_kg[which(flux_h == 48)[1]],
      NA_real_
    ),
    cum_total = max(cumulative_carbonate_excretion_umol_kg, na.rm = TRUE),
    prop_by60 = dplyr::if_else(
      is.finite(cum_total) & cum_total != 0,
      cum_by60 / cum_total,
      NA_real_
    ),
    .groups = "drop"
  )

# ---- Join per-fish derived fields ----
fish_summary_all <- fish_summary_all %>%
  dplyr::left_join(
    prop_by60_fish %>%
      dplyr::select(Fish_ID, prop_by60),
    by = "Fish_ID"
  )

# ---- Load Ca intake table (Excel) ----
ca_intake <- readxl::read_excel(file.path(data_raw, "umol_ca_consumed.xlsx")) %>%
  dplyr::transmute(
    Fish_ID = as.character(Fish_ID),
    umol_ca_consumed = as.numeric(umol_ca_consumed)
  )

# ---- Join intake ----
fish_summary_all <- fish_summary_all %>%
  dplyr::left_join(ca_intake, by = "Fish_ID") %>%
  dplyr::mutate(
    umol_ca_consumed_kg = umol_ca_consumed / fish_mass_kg
  )

# ---- Analysis subset: only fish that passed feeding threshold ----
fish_summary <- fish_summary_all %>%
  dplyr::filter(excluded == "N")

# ---- SI/reviewer version: keep all fish ----
fish_summary_included <- fish_summary_all

# ---- Baseline = mean MASS-SPECIFIC carbonate in Unmodified group ----
baseline_diet <- "Unmodified"

baseline_mean_carbonate_umol_kg <- fish_summary %>%
  dplyr::filter(Diet == baseline_diet) %>%
  dplyr::summarise(
    mu = mean(sum_carbonate_excreted_umol_kg, na.rm = TRUE)
  ) %>%
  dplyr::pull(mu)

if (is.na(baseline_mean_carbonate_umol_kg)) {
  stop("Baseline mean carbonate (umol/kg) is NA. Check that Diet contains 'Unmodified' AFTER filtering >=90% ration.")
}

# ---- Derived fields helper ----
add_derived_fields <- function(df, baseline_mean_carbonate_umol_kg, baseline_diet) {
  df %>%
    dplyr::mutate(
      baseline_mean_carbonate_umol_kg = baseline_mean_carbonate_umol_kg,
      extra_carbonate_umol_kg =
        sum_carbonate_excreted_umol_kg - baseline_mean_carbonate_umol_kg,
      pct_extra_ca_excreted_as_carbonate =
        100 * (extra_carbonate_umol_kg / umol_ca_consumed_kg)
    ) %>%
    dplyr::mutate(
      extra_carbonate_umol_kg =
        ifelse(Diet == baseline_diet, NA_real_, extra_carbonate_umol_kg),
      pct_extra_ca_excreted_as_carbonate =
        ifelse(Diet == baseline_diet, NA_real_, pct_extra_ca_excreted_as_carbonate)
    ) %>%
    dplyr::mutate(
      mol_percent_mg = 100 * sum_corrected_Mg_umol /
        (sum_corrected_Mg_umol + sum_corrected_Ca_umol)
    )
}

fish_summary <- add_derived_fields(
  fish_summary,
  baseline_mean_carbonate_umol_kg = baseline_mean_carbonate_umol_kg,
  baseline_diet = baseline_diet
)

fish_summary_included <- add_derived_fields(
  fish_summary_included,
  baseline_mean_carbonate_umol_kg = baseline_mean_carbonate_umol_kg,
  baseline_diet = baseline_diet
)

# ---- Reorder fish_summary_included for SI readability ----
fish_summary_included <- fish_summary_included %>%
  dplyr::select(
    Fish_ID,
    Diet,
    excluded,
    ration_consumed_pct,
    dplyr::everything()
  )

# ---- QC ----
message("Filtered to ration_consumed_pct >= 90 for analysis fish_summary")
message("Baseline diet: ", baseline_diet)
message("Baseline mean carbonate (umol/kg): ", round(baseline_mean_carbonate_umol_kg, 3))

missing_intake <- fish_summary_included %>%
  dplyr::filter(is.na(umol_ca_consumed))

if (nrow(missing_intake) > 0) {
  message("WARNING: Some fish are missing umol_ca_consumed (check Fish_ID matching):")
  print(missing_intake %>% dplyr::select(Fish_ID, Diet, excluded))
}

# ---- Diet-level exclusion counts (from all fish) ----
diet_exclusion_counts <- fish_summary_included %>%
  dplyr::group_by(Diet) %>%
  dplyr::summarise(
    n_fish_excluded = sum(excluded == "Y", na.rm = TRUE),
    .groups = "drop"
  )

# ---- Population-level peak mean excretion window per diet ----
# Uses included fish only, matching diet_summary.
diet_peak_mean_window <- master2 %>%
  dplyr::filter(
    Fish_ID %in% fish_summary$Fish_ID,
    !is.na(carbonate_excretion_rate_umol_kg_h)
  ) %>%
  dplyr::group_by(Diet, flux_h) %>%
  dplyr::summarise(
    mean_excretion_rate_umol_kg_h =
      mean(carbonate_excretion_rate_umol_kg_h, na.rm = TRUE),
    sd_excretion_rate_umol_kg_h =
      sd(carbonate_excretion_rate_umol_kg_h, na.rm = TRUE),
    n_fish_at_flux_h = dplyr::n_distinct(Fish_ID),
    se_excretion_rate_umol_kg_h =
      sd_excretion_rate_umol_kg_h / sqrt(n_fish_at_flux_h),
    .groups = "drop"
  ) %>%
  dplyr::group_by(Diet) %>%
  dplyr::slice_max(
    order_by = mean_excretion_rate_umol_kg_h,
    n = 1,
    with_ties = FALSE
  ) %>%
  dplyr::ungroup() %>%
  dplyr::transmute(
    Diet,
    peak_mean_excretion_flux_h = flux_h,
    peak_mean_excretion_rate_umol_kg_h = mean_excretion_rate_umol_kg_h,
    peak_mean_excretion_rate_sd = sd_excretion_rate_umol_kg_h,
    peak_mean_excretion_rate_se = se_excretion_rate_umol_kg_h,
    n_fish_at_peak_mean_excretion_window = n_fish_at_flux_h
  )

# ---- Diet-level summary (mean across included fish within each Diet) ----
diet_summary <- fish_summary %>%
  dplyr::group_by(Diet) %>%
  dplyr::summarise(
    n_fish = dplyr::n(),
    
    fish_mass_kg = mean(fish_mass_kg, na.rm = TRUE),
    ration_consumed_pct = mean(ration_consumed_pct, na.rm = TRUE),
    
    sum_corrected_Mg_umol = mean(sum_corrected_Mg_umol, na.rm = TRUE),
    sum_corrected_Ca_umol = mean(sum_corrected_Ca_umol, na.rm = TRUE),
    sum_corrected_umol_carbonate = mean(sum_corrected_umol_carbonate, na.rm = TRUE),
    sum_carbonate_excreted_umol_kg = mean(sum_carbonate_excreted_umol_kg, na.rm = TRUE),
    
    umol_ca_consumed_kg = mean(umol_ca_consumed_kg, na.rm = TRUE),
    
    extra_carbonate_umol_kg = mean(extra_carbonate_umol_kg, na.rm = TRUE),
    pct_extra_ca_excreted_as_carbonate = mean(pct_extra_ca_excreted_as_carbonate, na.rm = TRUE),
    
    mol_percent_mg = mean(mol_percent_mg, na.rm = TRUE),
    prop_carbonate_by60h = mean(prop_by60, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    extra_carbonate_umol_kg =
      dplyr::if_else(is.nan(extra_carbonate_umol_kg), NA_real_, extra_carbonate_umol_kg),
    pct_extra_ca_excreted_as_carbonate =
      dplyr::if_else(is.nan(pct_extra_ca_excreted_as_carbonate), NA_real_, pct_extra_ca_excreted_as_carbonate),
    prop_carbonate_by60h =
      dplyr::if_else(is.nan(prop_carbonate_by60h), NA_real_, prop_carbonate_by60h)
  ) %>%
  dplyr::left_join(diet_exclusion_counts, by = "Diet") %>%
  dplyr::left_join(diet_peak_mean_window, by = "Diet") %>%
  dplyr::select(
    Diet,
    n_fish,
    n_fish_excluded,
    fish_mass_kg,
    ration_consumed_pct,
    sum_corrected_Mg_umol,
    sum_corrected_Ca_umol,
    sum_corrected_umol_carbonate,
    sum_carbonate_excreted_umol_kg,
    peak_mean_excretion_flux_h,
    peak_mean_excretion_rate_umol_kg_h,
    peak_mean_excretion_rate_sd,
    peak_mean_excretion_rate_se,
    n_fish_at_peak_mean_excretion_window,
    umol_ca_consumed_kg,
    extra_carbonate_umol_kg,
    pct_extra_ca_excreted_as_carbonate,
    mol_percent_mg,
    prop_carbonate_by60h
  )

# ---- Diet-level summary with n, mean, SD, SE (included fish only) ----
diet_summary_se <- fish_summary %>%
  dplyr::group_by(Diet) %>%
  dplyr::summarise(
    n_fish = dplyr::n(),
    
    fish_mass_kg_mean = mean(fish_mass_kg, na.rm = TRUE),
    fish_mass_kg_sd   = sd(fish_mass_kg, na.rm = TRUE),
    fish_mass_kg_se   = fish_mass_kg_sd / sqrt(n_fish),
    
    ration_consumed_pct_mean = mean(ration_consumed_pct, na.rm = TRUE),
    ration_consumed_pct_sd   = sd(ration_consumed_pct, na.rm = TRUE),
    ration_consumed_pct_se   = ration_consumed_pct_sd / sqrt(n_fish),
    
    sum_corrected_Mg_umol_mean = mean(sum_corrected_Mg_umol, na.rm = TRUE),
    sum_corrected_Mg_umol_sd   = sd(sum_corrected_Mg_umol, na.rm = TRUE),
    sum_corrected_Mg_umol_se   = sum_corrected_Mg_umol_sd / sqrt(n_fish),
    
    sum_corrected_Ca_umol_mean = mean(sum_corrected_Ca_umol, na.rm = TRUE),
    sum_corrected_Ca_umol_sd   = sd(sum_corrected_Ca_umol, na.rm = TRUE),
    sum_corrected_Ca_umol_se   = sum_corrected_Ca_umol_sd / sqrt(n_fish),
    
    sum_corrected_umol_carbonate_mean =
      mean(sum_corrected_umol_carbonate, na.rm = TRUE),
    sum_corrected_umol_carbonate_sd =
      sd(sum_corrected_umol_carbonate, na.rm = TRUE),
    sum_corrected_umol_carbonate_se =
      sum_corrected_umol_carbonate_sd / sqrt(n_fish),
    
    sum_carbonate_excreted_umol_kg_mean =
      mean(sum_carbonate_excreted_umol_kg, na.rm = TRUE),
    sum_carbonate_excreted_umol_kg_sd =
      sd(sum_carbonate_excreted_umol_kg, na.rm = TRUE),
    sum_carbonate_excreted_umol_kg_se =
      sum_carbonate_excreted_umol_kg_sd / sqrt(n_fish),
    
    umol_ca_consumed_kg_mean = mean(umol_ca_consumed_kg, na.rm = TRUE),
    umol_ca_consumed_kg_sd   = sd(umol_ca_consumed_kg, na.rm = TRUE),
    umol_ca_consumed_kg_se   = umol_ca_consumed_kg_sd / sqrt(n_fish),
    
    extra_carbonate_umol_kg_mean =
      if (all(is.na(extra_carbonate_umol_kg))) NA_real_
    else mean(extra_carbonate_umol_kg, na.rm = TRUE),
    extra_carbonate_umol_kg_sd =
      if (sum(!is.na(extra_carbonate_umol_kg)) < 2) NA_real_
    else sd(extra_carbonate_umol_kg, na.rm = TRUE),
    extra_carbonate_umol_kg_se =
      if (is.na(extra_carbonate_umol_kg_sd)) NA_real_
    else extra_carbonate_umol_kg_sd / sqrt(sum(!is.na(extra_carbonate_umol_kg))),
    
    pct_extra_ca_excreted_as_carbonate_mean =
      if (all(is.na(pct_extra_ca_excreted_as_carbonate))) NA_real_
    else mean(pct_extra_ca_excreted_as_carbonate, na.rm = TRUE),
    pct_extra_ca_excreted_as_carbonate_sd =
      if (sum(!is.na(pct_extra_ca_excreted_as_carbonate)) < 2) NA_real_
    else sd(pct_extra_ca_excreted_as_carbonate, na.rm = TRUE),
    pct_extra_ca_excreted_as_carbonate_se =
      if (is.na(pct_extra_ca_excreted_as_carbonate_sd)) NA_real_
    else pct_extra_ca_excreted_as_carbonate_sd /
      sqrt(sum(!is.na(pct_extra_ca_excreted_as_carbonate))),
    
    mol_percent_mg_mean = mean(mol_percent_mg, na.rm = TRUE),
    mol_percent_mg_sd   = sd(mol_percent_mg, na.rm = TRUE),
    mol_percent_mg_se   = mol_percent_mg_sd / sqrt(n_fish),
    
    prop_carbonate_by60h_mean =
      if (all(is.na(prop_by60))) NA_real_
    else mean(prop_by60, na.rm = TRUE),
    prop_carbonate_by60h_sd =
      if (sum(!is.na(prop_by60)) < 2) NA_real_
    else sd(prop_by60, na.rm = TRUE),
    prop_carbonate_by60h_se =
      if (is.na(prop_carbonate_by60h_sd)) NA_real_
    else prop_carbonate_by60h_sd / sqrt(sum(!is.na(prop_by60))),
    
    .groups = "drop"
  ) %>%
  dplyr::left_join(diet_exclusion_counts, by = "Diet") %>%
  dplyr::left_join(diet_peak_mean_window, by = "Diet") %>%
  dplyr::select(
    Diet,
    n_fish,
    n_fish_excluded,
    dplyr::everything()
  )

# ---- Save ----
saveRDS(fish_summary, file.path(data_processed, "fish_summary.rds"))
write.csv(fish_summary, file.path(data_processed, "fish_summary.csv"), row.names = FALSE)

saveRDS(fish_summary_included, file.path(data_processed, "fish_summary_included.rds"))
write.csv(fish_summary_included, file.path(data_processed, "fish_summary_included.csv"), row.names = FALSE)

saveRDS(diet_summary, file.path(data_processed, "diet_summary.rds"))
write.csv(diet_summary, file.path(data_processed, "diet_summary.csv"), row.names = FALSE)

saveRDS(diet_summary_se, file.path(data_processed, "diet_summary_se.rds"))
write.csv(diet_summary_se, file.path(data_processed, "diet_summary_se.csv"), row.names = FALSE)

message("Saved fish summary table (analysis-ready; excluded fish removed):")
message(" - ", file.path(data_processed, "fish_summary.rds"))
message(" - ", file.path(data_processed, "fish_summary.csv"))

message("Saved fish summary table for SI/reviewers (all fish; includes 'excluded' flag):")
message(" - ", file.path(data_processed, "fish_summary_included.rds"))
message(" - ", file.path(data_processed, "fish_summary_included.csv"))

message("Saved diet summary:")
message(" - ", file.path(data_processed, "diet_summary.rds"))
message(" - ", file.path(data_processed, "diet_summary.csv"))

message("Saved diet summary (with SE):")
message(" - ", file.path(data_processed, "diet_summary_se.rds"))
message(" - ", file.path(data_processed, "diet_summary_se.csv"))