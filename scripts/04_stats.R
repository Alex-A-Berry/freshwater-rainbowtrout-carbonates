# scripts/04_stats.R
# Purpose: Run the SAME decision tree (ANOVA vs Welch vs Kruskal + posthoc)
#          across all outcomes and export CSVs.

source(here::here("scripts", "00_setup.R"))

# -----------------------------
# Helper: force any rstatix/car/broom output to a plain tibble
# (prevents bind_rows/vec_data class errors)
# -----------------------------
plain_tbl <- function(x) {
  if (is.null(x)) return(NULL)
  x <- as.data.frame(x)
  class(x) <- "data.frame"     # HARD reset: removes rstatix_test/anova_test classes
  tibble::as_tibble(x)
}

# -----------------------------
# Helper: convert posthoc pairwise p-values to compact letter display
# -----------------------------
posthoc_to_letters <- function(posthoc_tbl, groups, alpha = 0.05) {
  groups <- unique(as.character(groups))
  
  # If there was no posthoc result, every group gets the same letter
  if (is.null(posthoc_tbl) || nrow(posthoc_tbl) == 0) {
    return(tibble::tibble(
      group = groups,
      letters = "a"
    ))
  }
  
  # Expecting columns like group1, group2, and p.adj (or p.adj.signif etc.)
  required_cols <- c("group1", "group2")
  if (!all(required_cols %in% names(posthoc_tbl))) {
    stop("posthoc_tbl must contain columns 'group1' and 'group2'")
  }
  
  p_col <- dplyr::case_when(
    "p.adj" %in% names(posthoc_tbl) ~ "p.adj",
    "p" %in% names(posthoc_tbl) ~ "p",
    TRUE ~ NA_character_
  )
  
  if (is.na(p_col)) {
    stop("posthoc_tbl must contain a p-value column such as 'p.adj' or 'p'")
  }
  
  # Build full matrix of pairwise adjusted p-values
  pmat <- matrix(1, nrow = length(groups), ncol = length(groups),
                 dimnames = list(groups, groups))
  
  for (i in seq_len(nrow(posthoc_tbl))) {
    g1 <- as.character(posthoc_tbl$group1[i])
    g2 <- as.character(posthoc_tbl$group2[i])
    p  <- as.numeric(posthoc_tbl[[p_col]][i])
    
    if (is.finite(p) && g1 %in% groups && g2 %in% groups) {
      pmat[g1, g2] <- p
      pmat[g2, g1] <- p
    }
  }
  
  # Convert to compact letter display
  letters_obj <- multcompView::multcompLetters(pmat, threshold = alpha)
  
  tibble::tibble(
    group = names(letters_obj$Letters),
    letters = unname(letters_obj$Letters)
  )
}

# -----------------------------
# Decision tree: ANOVA vs Welch vs Kruskal + auto posthoc
# -----------------------------
run_omnibus_with_posthoc <- function(data, group_col, value_col,
                                     alpha = 0.05,
                                     normality_rule = c("all_groups_normal", "any_group_normal"),
                                     p_adjust_method = "BH") {
  
  normality_rule <- match.arg(normality_rule)
  
  df <- data %>%
    dplyr::select(group = dplyr::all_of(group_col), value = dplyr::all_of(value_col)) %>%
    dplyr::filter(is.finite(value)) %>%
    dplyr::mutate(group = as.factor(group))
  
  # Shapiro per group (NA if too few points)
  shapiro_tbl <- df %>%
    dplyr::group_by(group) %>%
    dplyr::summarise(
      n = sum(is.finite(value)),
      p.value = if (n >= 3) stats::shapiro.test(value)$p.value else NA_real_,
      .groups = "drop"
    ) %>%
    dplyr::mutate(test = "Shapiro-Wilk")
  
  all_normal <- all(shapiro_tbl$p.value >= alpha, na.rm = TRUE)
  any_normal <- any(shapiro_tbl$p.value >= alpha, na.rm = TRUE)
  normal_ok  <- if (normality_rule == "all_groups_normal") all_normal else any_normal
  
  # Levene (variance homogeneity)
  lev_obj <- car::leveneTest(value ~ group, data = df)
  lev_tbl <- plain_tbl(broom::tidy(lev_obj)) %>% dplyr::mutate(test = "Levene")
  lev_p <- lev_tbl$p.value[1]
  var_equal <- !is.na(lev_p) && lev_p >= alpha
  
  omnibus_type <- NA_character_
  omnibus_tbl  <- NULL
  posthoc_type <- NA_character_
  posthoc_tbl  <- NULL
  
  if (normal_ok) {
    if (var_equal) {
      
      omnibus_type <- "ANOVA"
      omnibus_tbl <- plain_tbl(rstatix::anova_test(df, value ~ group)) %>%
        dplyr::mutate(test = omnibus_type)
      
      p_omni <- omnibus_tbl$p[1]
      
      if (!is.na(p_omni) && p_omni < alpha) {
        posthoc_type <- "Tukey HSD"
        posthoc_tbl <- plain_tbl(rstatix::tukey_hsd(df, value ~ group)) %>%
          dplyr::mutate(test = posthoc_type)
      }
      
    } else {
      
      omnibus_type <- "Welch ANOVA"
      omnibus_tbl <- plain_tbl(rstatix::welch_anova_test(df, value ~ group)) %>%
        dplyr::mutate(test = omnibus_type)
      
      p_omni <- omnibus_tbl$p[1]
      
      if (!is.na(p_omni) && p_omni < alpha) {
        posthoc_type <- "Games-Howell"
        posthoc_tbl <- plain_tbl(rstatix::games_howell_test(df, value ~ group)) %>%
          dplyr::mutate(test = posthoc_type)
      }
    }
    
  } else {
    
    omnibus_type <- "Kruskal-Wallis"
    omnibus_tbl <- plain_tbl(rstatix::kruskal_test(df, value ~ group)) %>%
      dplyr::mutate(test = omnibus_type)
    
    p_omni <- omnibus_tbl$p[1]
    
    if (!is.na(p_omni) && p_omni < alpha) {
      posthoc_type <- paste0("Dunn (", p_adjust_method, ")")
      posthoc_tbl <- plain_tbl(
        rstatix::dunn_test(df, value ~ group, p.adjust.method = p_adjust_method)
      ) %>%
        dplyr::mutate(test = posthoc_type)
    }
  }
  
  group_levels <- levels(df$group)
  
  letters_tbl <- posthoc_to_letters(
    posthoc_tbl = posthoc_tbl,
    groups = group_levels,
    alpha = alpha
  )
  
  list(
    shapiro  = shapiro_tbl,
    levene   = lev_tbl,
    omnibus  = omnibus_tbl,
    posthoc  = posthoc_tbl,
    letters  = letters_tbl,
    decision = tibble::tibble(
      normality_rule = normality_rule,
      normal_ok = normal_ok,
      levene_p = lev_p,
      var_equal = var_equal,
      omnibus_test = omnibus_type,
      posthoc_test = if (is.null(posthoc_tbl)) NA_character_ else posthoc_type
    )
  )
}

# -----------------------------
# Run across multiple variables + bind into clean tables
# -----------------------------
run_suite <- function(data, group_col, variables, suite_name,
                      alpha = 0.05,
                      normality_rule = "all_groups_normal",
                      p_adjust_method = "BH") {
  
  res <- lapply(variables, function(v) {
    out <- run_omnibus_with_posthoc(
      data = data,
      group_col = group_col,
      value_col = v,
      alpha = alpha,
      normality_rule = normality_rule,
      p_adjust_method = p_adjust_method
    )
    out$variable <- v
    out
  })
  names(res) <- variables
  
  decision_df <- dplyr::bind_rows(lapply(res, function(x) dplyr::mutate(x$decision, variable = x$variable)))
  omnibus_df  <- dplyr::bind_rows(lapply(res, function(x) dplyr::mutate(x$omnibus,  variable = x$variable)))
  shapiro_df  <- dplyr::bind_rows(lapply(res, function(x) dplyr::mutate(x$shapiro,  variable = x$variable)))
  levene_df   <- dplyr::bind_rows(lapply(res, function(x) dplyr::mutate(x$levene,   variable = x$variable)))
  posthoc_df  <- dplyr::bind_rows(lapply(res, function(x) {
    if (is.null(x$posthoc)) return(NULL)
    dplyr::mutate(x$posthoc, variable = x$variable)
  }))
  letters_df  <- dplyr::bind_rows(lapply(res, function(x) {
    dplyr::mutate(x$letters, variable = x$variable)
  }))
  
  list(
    suite = suite_name,
    decision = decision_df,
    omnibus  = omnibus_df,
    shapiro  = shapiro_df,
    levene   = levene_df,
    posthoc  = posthoc_df,
    letters  = letters_df
  )
}


# -----------------------------
# Output folder
# -----------------------------
stats_dir <- file.path(outputs, "stats")
if (!dir.exists(stats_dir)) dir.create(stats_dir, recursive = TRUE)

# =========================================================
# A) GI chemistry: 4 vars, drop Starve
# =========================================================
raw_imports <- readRDS(file.path(data_processed, "raw_imports.rds"))

gastro_data <- raw_imports[["gastrointestinalchem"]] %>%
  janitor::clean_names() %>%
  dplyr::filter(diet != "Starve")

gi_vars <- c(
  "intestinal_p_h",
  "intestinal_tco2",
  "intestinal_bicarbonate_equiv",
  "stomach_p_h"
)

gi_out <- run_suite(
  data = gastro_data,
  group_col = "diet",
  variables = gi_vars,
  suite_name = "GI_chemistry"
)

write.csv(gi_out$decision, file.path(stats_dir, "GI_decisions.csv"), row.names = FALSE)
write.csv(gi_out$omnibus,  file.path(stats_dir, "GI_omnibus.csv"),  row.names = FALSE)
write.csv(gi_out$posthoc,  file.path(stats_dir, "GI_posthoc.csv"),  row.names = FALSE)
write.csv(gi_out$shapiro,  file.path(stats_dir, "GI_shapiro.csv"),  row.names = FALSE)
write.csv(gi_out$levene,   file.path(stats_dir, "GI_levene.csv"),   row.names = FALSE)
write.csv(gi_out$letters,  file.path(stats_dir, "GI_letters.csv"), row.names = FALSE)
saveRDS(gi_out$letters,    file.path(stats_dir, "GI_letters.rds"))

# =========================================================
# B) Fish-summary outcomes (per fish)
# =========================================================
fish_summary <- readRDS(file.path(data_processed, "fish_summary.rds"))

# All-diets tests (includes Unmodified)
fish_vars_all <- c(
  "mol_percent_mg",
  "sum_carbonate_excreted_umol_kg"
)

fish_out_all <- run_suite(
  data = fish_summary,
  group_col = "Diet",
  variables = fish_vars_all,
  suite_name = "FishSummary_allDiets"
)

write.csv(fish_out_all$decision, file.path(stats_dir, "Fish_allDiets_decisions.csv"), row.names = FALSE)
write.csv(fish_out_all$omnibus,  file.path(stats_dir, "Fish_allDiets_omnibus.csv"),  row.names = FALSE)
write.csv(fish_out_all$posthoc,  file.path(stats_dir, "Fish_allDiets_posthoc.csv"),  row.names = FALSE)
write.csv(fish_out_all$letters,  file.path(stats_dir, "Fish_allDiets_letters.csv"), row.names = FALSE)
saveRDS(fish_out_all$letters,    file.path(stats_dir, "Fish_allDiets_letters.rds"))

# Non-unmodified-only outcomes (because Unmodified is NA by design)
fish_non_unmod <- fish_summary %>% dplyr::filter(Diet != "Unmodified")

fish_vars_no_unmod <- c(
  "pct_extra_ca_excreted_as_carbonate"
)

fish_out_no_unmod <- run_suite(
  data = fish_non_unmod,
  group_col = "Diet",
  variables = fish_vars_no_unmod,
  suite_name = "FishSummary_noUnmodified"
)

write.csv(fish_out_no_unmod$decision, file.path(stats_dir, "Fish_noUnmodified_decisions.csv"), row.names = FALSE)
write.csv(fish_out_no_unmod$omnibus,  file.path(stats_dir, "Fish_noUnmodified_omnibus.csv"),  row.names = FALSE)
write.csv(fish_out_no_unmod$posthoc,  file.path(stats_dir, "Fish_noUnmodified_posthoc.csv"),  row.names = FALSE)
write.csv(fish_out_no_unmod$letters,  file.path(stats_dir, "Fish_noUnmodified_letters.csv"), row.names = FALSE)
saveRDS(fish_out_no_unmod$letters,    file.path(stats_dir, "Fish_noUnmodified_letters.rds"))

# =========================================================
# C) Master-table timepoint stats (cumulative carbonate)
#    Run per nominal time midpoint (flux_h + 6)
# =========================================================
master2 <- readRDS(file.path(data_processed, "master_table.rds"))

# Choose the variables you want tested "at every timepoint"
time_vars <- c(
  "cumulative_carbonate_excretion_umol_kg"
)

# Create nominal midpoint & drop early 
time_df <- master2 %>%
  dplyr::mutate(time_mid_h = flux_h + 6) %>%
  dplyr::filter(is.finite(time_mid_h)) %>%
  dplyr::filter(time_mid_h >= 18)

timepoints <- sort(unique(time_df$time_mid_h))

time_decisions <- list()
time_omnibus   <- list()
time_posthoc   <- list()
time_shapiro   <- list()
time_levene    <- list()
time_letters   <- list()

for (tp in timepoints) {
  df_tp <- time_df %>% dplyr::filter(time_mid_h == tp)
  
  # run each variable at this timepoint
  out_tp <- lapply(time_vars, function(v) {
    out <- run_omnibus_with_posthoc(
      data = df_tp,
      group_col = "Diet",
      value_col = v,
      alpha = 0.05,
      normality_rule = "all_groups_normal",
      p_adjust_method = "BH"
    )
    out$variable <- v
    out
  })
  names(out_tp) <- time_vars
  
  # bind with timepoint column
  time_decisions[[as.character(tp)]] <- bind_rows(lapply(out_tp, function(x) x$decision %>% mutate(variable = x$variable))) %>%
    mutate(time_mid_h = tp)
  
  time_omnibus[[as.character(tp)]] <- bind_rows(lapply(out_tp, function(x) x$omnibus %>% mutate(variable = x$variable))) %>%
    mutate(time_mid_h = tp)
  
  time_shapiro[[as.character(tp)]] <- bind_rows(lapply(out_tp, function(x) x$shapiro %>% mutate(variable = x$variable))) %>%
    mutate(time_mid_h = tp)
  
  time_levene[[as.character(tp)]] <- bind_rows(lapply(out_tp, function(x) x$levene %>% mutate(variable = x$variable))) %>%
    mutate(time_mid_h = tp)
  
  time_posthoc[[as.character(tp)]] <- bind_rows(lapply(out_tp, function(x) {
    if (is.null(x$posthoc)) return(NULL)
    x$posthoc %>% mutate(variable = x$variable)
  })) %>%
    mutate(time_mid_h = tp)
  
  time_letters[[as.character(tp)]] <- bind_rows(lapply(out_tp, function(x) {
    x$letters %>% mutate(variable = x$variable)
  })) %>%
    mutate(time_mid_h = tp)
}

time_decisions_df <- bind_rows(time_decisions)
time_omnibus_df   <- bind_rows(time_omnibus)
time_posthoc_df   <- bind_rows(time_posthoc)
time_shapiro_df   <- bind_rows(time_shapiro)
time_levene_df    <- bind_rows(time_levene)
time_letters_df   <- bind_rows(time_letters)

write.csv(time_decisions_df, file.path(stats_dir, "Timepoint_decisions.csv"), row.names = FALSE)
write.csv(time_omnibus_df,   file.path(stats_dir, "Timepoint_omnibus.csv"),   row.names = FALSE)
write.csv(time_posthoc_df,   file.path(stats_dir, "Timepoint_posthoc.csv"),   row.names = FALSE)
write.csv(time_shapiro_df,   file.path(stats_dir, "Timepoint_shapiro.csv"),   row.names = FALSE)
write.csv(time_levene_df,    file.path(stats_dir, "Timepoint_levene.csv"),    row.names = FALSE)
write.csv(time_letters_df,   file.path(stats_dir, "Timepoint_letters.csv"), row.names = FALSE)
saveRDS(time_letters_df,     file.path(stats_dir, "Timepoint_letters.rds"))

message("Done. Stats outputs written to: ", stats_dir)
