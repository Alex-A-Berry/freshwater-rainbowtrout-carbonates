# scripts/05_plots
# Purpose: Create plots for manuscript and save as .png and .pdf.
source(here::here("scripts", "00_setup.R"))

raw_imports <- readRDS(file.path(data_processed, "raw_imports.rds"))
master2 <- readRDS(file.path(data_processed, "master_table.rds"))

diet_cols <- c(
  "Chloride"   = "#8db2db",
  "Phosphate"  = "#c7e295",
  "Carbonate"  = "#e3bb83",
  "Unmodified" = "#d35f5f"
)

stats_dir <- file.path(outputs, "stats")

fish_no_unmod_letters <- readRDS(file.path(stats_dir, "Fish_noUnmodified_letters.rds"))
fish_all_letters      <- readRDS(file.path(stats_dir, "Fish_allDiets_letters.rds"))
gi_letters            <- readRDS(file.path(stats_dir, "GI_letters.rds"))
time_letters          <- readRDS(file.path(stats_dir, "Timepoint_letters.rds"))

add_letter_positions <- function(letter_df, pos_df, group_col = "group") {
  letter_df %>%
    dplyr::left_join(pos_df, by = stats::setNames(group_col, "group"))
}

# ---------------------------
# 1) Cumnulatice carbonate excretion
# ---------------------------

# 1) Summarise mean ± SE per Diet per nominal midpoint time
cum_summary <- master2 %>%
  dplyr::filter(!is.na(cumulative_carbonate_excretion_umol_kg)) %>%
  dplyr::mutate(time_mid_h = flux_h + 6) %>%   # nominal midpoint of a 12h window
  dplyr::group_by(Diet, time_mid_h) %>%
  dplyr::summarise(
    n = dplyr::n_distinct(Fish_ID),
    mean_cum = mean(cumulative_carbonate_excretion_umol_kg, na.rm = TRUE),
    sd_cum   = sd(cumulative_carbonate_excretion_umol_kg, na.rm = TRUE),
    se_cum   = sd_cum / sqrt(n),
    .groups = "drop"
  )

cum_letters <- time_letters %>%
  dplyr::filter(variable == "cumulative_carbonate_excretion_umol_kg") %>%
  dplyr::rename(Diet = group)

cum_letters <- cum_letters %>%
  dplyr::left_join(
    cum_summary %>%
      dplyr::select(Diet, time_mid_h, mean_cum, se_cum),
    by = c("Diet", "time_mid_h")
  ) %>%
  dplyr::mutate(
    y = mean_cum + 50,
    x = time_mid_h - 3
  )

# 2) Plot
p_cum <- ggplot2::ggplot(
  cum_summary,
  ggplot2::aes(x = time_mid_h, y = mean_cum, group = Diet, colour = Diet)
) +
  ggplot2::geom_line(linewidth = 1.5) +
  ggplot2::geom_point(size = 2.5) +
  ggplot2::geom_errorbar(
    ggplot2::aes(ymin = mean_cum - se_cum, ymax = mean_cum + se_cum),
    width = 3,
    linewidth = 1.2
  ) +
  ggplot2::geom_text(
    data = cum_letters,
    ggplot2::aes(x = x, y = y, label = letters, colour = Diet),
    inherit.aes = FALSE,
    fontface = "bold",
    size = 5,
    show.legend = FALSE
  ) +
  ggplot2::scale_colour_manual(
    values = diet_cols,
    labels = c(
      "Chloride"   = expression("+" ~ CaCl[2]),
      "Phosphate"  = expression("+" ~ Ca[3](PO[4])[2]),
      "Carbonate"  = expression("+" ~ CaCO[3]),
      "Unmodified" = "Unmodified"
    ),
    drop = FALSE
  ) + 
  ggplot2::scale_x_continuous(
    breaks = seq(0, max(cum_summary$time_mid_h, na.rm = TRUE), by = 24)
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::comma,
    expand = ggplot2::expansion(mult = c(0.02, 0.18))
  ) +
  ggplot2::labs(
    x = "Time after feeding (h)",
    y = "Total Carbonate Excreted\n(µmol/kg)"
  ) +
  ggplot2::theme_bw() +
  ggplot2::theme(
    axis.line = ggplot2::element_line(colour = "black", linewidth = 1.5),
    axis.ticks = ggplot2::element_line(colour = "black", linewidth = 1.5),
    panel.grid = ggplot2::element_blank(),
    panel.border = ggplot2::element_blank(),
    
    axis.text = ggplot2::element_text(size = 14, colour = "black"),
    axis.title = ggplot2::element_text(size = 18, face = "bold"),
    
    legend.title = ggplot2::element_blank(),
    legend.position = c(0.02, 0.95),
    legend.justification = c(0, 1),
    legend.background = ggplot2::element_rect(fill = "white", colour = NA)
  )

print(p_cum)

p_cum_tagged <- p_cum +
  ggplot2::annotate(
    "text",
    x = -Inf, y = Inf,
    label = "A",
    hjust = -0.5, vjust = 0.75,
    fontface = "bold",
    size = 6
  ) +
  ggplot2::coord_cartesian(clip = "off")

# Save (optional)
fig_dir <- file.path(outputs, "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

ggplot2::ggsave(
  filename = file.path(fig_dir, "cumulative_carbonate_by_diet_mean_se_nominal_midpoints.png"),
  plot = p_cum, width = 9, height = 4.5, dpi = 300
)



fish_summary <- readRDS(file.path(data_processed, "fish_summary.rds"))

# ---------------------------
# 2) Violin: Proportion of extra calcium excreted as carbonate
# ---------------------------
filtered_precip <- fish_summary %>%
  dplyr::filter(Diet != "Unmodified") %>%
  dplyr::filter(!is.na(pct_extra_ca_excreted_as_carbonate))

# Create the violin plot
ymax <- max(filtered_precip$pct_extra_ca_excreted_as_carbonate, na.rm = TRUE)

pct_y_rng <- diff(range(filtered_precip$pct_extra_ca_excreted_as_carbonate, na.rm = TRUE))
pct_letter_offset <- 0.08 * pct_y_rng

pct_letters <- fish_no_unmod_letters %>%
  dplyr::filter(variable == "pct_extra_ca_excreted_as_carbonate") %>%
  dplyr::mutate(
    group = factor(group, levels = c("Chloride", "Phosphate", "Carbonate"))
  )

pct_letter_pos <- filtered_precip %>%
  dplyr::group_by(Diet) %>%
  dplyr::summarise(
    y = max(pct_extra_ca_excreted_as_carbonate, na.rm = TRUE) + pct_letter_offset,
    .groups = "drop"
  ) %>%
  dplyr::rename(group = Diet)

pct_letters <- add_letter_positions(pct_letters, pct_letter_pos)

percent_ca_excreted <- ggplot2::ggplot(
  filtered_precip,
  ggplot2::aes(
    x = Diet,
    y = pct_extra_ca_excreted_as_carbonate,
    fill = Diet
  )
) +
  ggplot2::geom_violin(
    width = 0.8,
    alpha = 1,
    draw_quantiles = c(0.25, 0.5, 0.75),
    colour = "black",
    linewidth = 1
  ) +
  ggplot2::geom_jitter(
    width = 0.2,
    alpha = 1,
    size = 3,
    colour = "black"
  ) +
  ggplot2::scale_fill_manual(values = diet_cols, drop = FALSE) +
  ggplot2::scale_x_discrete(labels = c(
    "Chloride"  = expression("+" ~ CaCl[2]),
    "Phosphate" = expression("+" ~ Ca[3](PO[4])[2]),
    "Carbonate" = expression("+" ~ CaCO[3])
  )) +
  ggplot2::coord_cartesian(
    ylim = c(
      0,
      max(filtered_precip$pct_extra_ca_excreted_as_carbonate, na.rm = TRUE) +
        pct_letter_offset + 0.08 * pct_y_rng
    ),
    clip = "off"
  ) +
  ggplot2::theme_bw() +
  ggplot2::labs(
    x = "Diet",
    y = expression(bold(atop(
      paste("Additional Dietary Ca excreted"),
      "as carbonate (%)"
    )))
  ) +
  ggplot2::geom_text(
    data = pct_letters,
    ggplot2::aes(x = group, y = y, label = letters),
    inherit.aes = FALSE,
    fontface = "bold",
    size = 5
  ) +
  ggplot2::theme(
    axis.line = ggplot2::element_line(colour = "black", linewidth = 1.5),
    axis.ticks = ggplot2::element_line(colour = "black", linewidth = 1.5),
    panel.grid = ggplot2::element_blank(),
    panel.border = ggplot2::element_blank(),
    axis.text = ggplot2::element_text(size = 14, colour = "black"),
    axis.title = ggplot2::element_text(size = 18, face = "bold"),
    legend.position = "none"
  )

percent_ca_excreted

percent_ca_excreted_tagged <- percent_ca_excreted +
  ggplot2::annotate(
    "text",
    x = -Inf, y = Inf,
    label = "B",
    hjust = -0.5, vjust = 0.75,
    fontface = "bold",
    size = 6
  ) +
  ggplot2::coord_cartesian(clip = "off")

fig_dir <- file.path(outputs, "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

ggplot2::ggsave(
  filename = file.path(fig_dir, "violin_pct_extra_ca_as_carbonate.png"),
  plot = percent_ca_excreted,
  width = 6,
  height = 4.5,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(fig_dir, "violin_pct_extra_ca_as_carbonate.pdf"),
  plot = percent_ca_excreted,
  width = 6,
  height = 4.5
)


combined_plot <- patchwork::wrap_plots(
  p_cum_tagged,
  percent_ca_excreted_tagged,
  widths = c(2, 1)
)

combined_plot


fig_dir <- file.path(outputs, "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

ggplot2::ggsave(
  filename = file.path(fig_dir, "combined_plot.png"),
  plot = combined_plot,
  width = 12,
  height = 4.5,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(fig_dir, "combined_plot.pdf"),
  plot = combined_plot,
  width = 12,
  height = 4.5
)

# ---------------------------
# 3) Violin: mol_percent_mg (fish_summary)
# ---------------------------

# Ensure Diet order is consistent (optional but nice)
diet_order <- c("Unmodified", "Chloride", "Phosphate", "Carbonate")

fish_summary2 <- fish_summary %>%
  dplyr::mutate(Diet = factor(Diet, levels = diet_order))

plot_Mg_mol_percent <- function(df = fish_summary2,
                                cols = diet_cols,
                                save_path = NULL,
                                width = 6,
                                height = 4.5,
                                dpi = 300) {
  
  ymax <- max(df$mol_percent_mg, na.rm = TRUE)
  mg_y_rng <- diff(range(df$mol_percent_mg, na.rm = TRUE))
  mg_letter_offset <- 0.08 * mg_y_rng
  
  mg_letters <- fish_all_letters %>%
    dplyr::filter(variable == "mol_percent_mg") %>%
    dplyr::mutate(
      group = factor(group, levels = c("Unmodified", "Chloride", "Phosphate", "Carbonate"))
    )
  
  mg_letter_pos <- df %>%
    dplyr::group_by(Diet) %>%
    dplyr::summarise(
      y = max(mol_percent_mg, na.rm = TRUE) + mg_letter_offset,
      .groups = "drop"
    ) %>%
    dplyr::rename(group = Diet)
  
  mg_letters <- add_letter_positions(mg_letters, mg_letter_pos)
  
  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = Diet, y = mol_percent_mg, fill = Diet)
  ) +
    ggplot2::geom_violin(
      width = 0.8,
      alpha = 1,
      draw_quantiles = c(0.25, 0.5, 0.75),
      colour = "black",
      linewidth = 1
    ) +
    ggplot2::geom_jitter(
      width = 0.2,
      alpha = 1,
      size = 3,
      colour = "black"
    ) +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE) +
    ggplot2::scale_x_discrete(labels = c(
      "Unmodified" = "Unmodified",
      "Chloride"   = expression("+" ~ CaCl[2]),
      "Phosphate"  = expression("+" ~ Ca[3](PO[4])[2]),
      "Carbonate"  = expression("+" ~ CaCO[3])
    )) +
    ggplot2::coord_cartesian(
      ylim = c(
        0,
        max(df$mol_percent_mg, na.rm = TRUE) +
          mg_letter_offset + 0.08 * mg_y_rng
      ),
      clip = "off"
    ) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      x = "Diet",
      y = "Mg (% of total Ca + Mg)"
    ) +
    ggplot2::geom_text(
      data = mg_letters,
      ggplot2::aes(x = group, y = y, label = letters),
      inherit.aes = FALSE,
      fontface = "bold",
      size = 5
    ) +
    ggplot2::theme(
      axis.line = ggplot2::element_line(colour = "black", linewidth = 1.5),
      axis.ticks = ggplot2::element_line(colour = "black", linewidth = 1.5),
      panel.grid = ggplot2::element_blank(),
      panel.border = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 14, colour = "black"),
      axis.title = ggplot2::element_text(size = 18, face = "bold"),
      legend.position = "none"
    )
  
  if (!is.null(save_path)) {
    ggplot2::ggsave(save_path, plot = p, width = width, height = height, dpi = dpi)
  }
  
  p
}

Mg_plot <- plot_Mg_mol_percent(
  save_path = file.path(fig_dir, "violin_mg_mol_percent.png")
)

Mg_plot


# ---------------------------
# Save Mg mol % violin plot
# ---------------------------

fig_dir <- file.path(outputs, "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

ggplot2::ggsave(
  filename = file.path(fig_dir, "violin_mg_mol_percent.png"),
  plot = Mg_plot,
  width = 6,
  height = 4.5,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(fig_dir, "violin_mg_mol_percent.pdf"),
  plot = Mg_plot,
  width = 6,
  height = 4.5
)


# ---------------------------
# 4) Gastrointestinal chemistry panel
# ---------------------------

# gastro_data is already loaded & cleaned like this:
gastro_data <- raw_imports[["gastrointestinalchem"]] %>%
 janitor::clean_names()

# Optional: drop Starve if you don’t want it plotted
gastro_data <- gastro_data %>%
  dplyr::filter(diet != "Starve")

# Order for plotting
gastro_data <- gastro_data %>%
  dplyr::mutate(
    diet = factor(diet, levels = diet_order)
  )

# ---------------------------
# Helper function
# ---------------------------
create_violin_plot <- function(data, y_var, y_label,
                               remove_x = FALSE,
                               bold_y = FALSE,
                               letters_df = NULL,
                               letter_offset = NULL) {
  y_max <- max(data[[y_var]], na.rm = TRUE)
  
  y_rng <- diff(range(data[[y_var]], na.rm = TRUE))
  if (is.null(letter_offset)) {
    letter_offset <- 0.08 * y_rng
  }
  
  plot_letters <- NULL
  if (!is.null(letters_df)) {
    plot_letters <- letters_df %>%
      dplyr::filter(variable == y_var) %>%
      dplyr::mutate(
        group = factor(group, levels = c("Unmodified", "Chloride", "Phosphate", "Carbonate"))
      )
    
    plot_letter_pos <- data %>%
      dplyr::group_by(diet) %>%
      dplyr::summarise(
        y = max(.data[[y_var]], na.rm = TRUE) + letter_offset,
        .groups = "drop"
      ) %>%
      dplyr::rename(group = diet)
    
    plot_letters <- add_letter_positions(plot_letters, plot_letter_pos)
  }  
  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = diet,
      y = .data[[y_var]],
      fill = diet
    )
  ) +
    ggplot2::geom_violin(
      width = 0.8,
      alpha = 1,
      draw_quantiles = c(0.25, 0.5, 0.75),
      colour = "black",
      linewidth = 1
    ) +
    ggplot2::geom_jitter(
      width = 0.2,
      size = 3,
      colour = "black"
    ) +
    ggplot2::geom_text(
      data = plot_letters,
      ggplot2::aes(x = group, y = y, label = letters),
      inherit.aes = FALSE,
      fontface = "bold",
      size = 5
    ) +
    ggplot2::scale_fill_manual(values = diet_cols, drop = FALSE) +
    ggplot2::scale_x_discrete(labels = c(
      "Unmodified" = "Unmodified",
      "Chloride"   = expression("+" ~ CaCl[2]),
      "Phosphate"  = expression("+" ~ Ca[3](PO[4])[2]),
      "Carbonate"  = expression("+" ~ CaCO[3])
    )) +
    ggplot2::theme_bw() +
    ggplot2::labs(
      x = if (remove_x) NULL else "Diet",
      y = y_label
    ) +
    ggplot2::coord_cartesian(
      ylim = c(
        min(data[[y_var]], na.rm = TRUE),
        max(data[[y_var]], na.rm = TRUE) + letter_offset + 0.08 * y_rng
      ),
      clip = "off"
    ) +
    ggplot2::theme(
      axis.line   = ggplot2::element_line(colour = "black", linewidth = 1.5),
      axis.ticks  = ggplot2::element_line(colour = "black", linewidth = 1.5),
      panel.grid  = ggplot2::element_blank(),
      panel.border= ggplot2::element_blank(),
      axis.text   = ggplot2::element_text(size = 14, colour = "black"),
      axis.title  = ggplot2::element_text(
        size = 18,
        face = "bold"
      ),
      legend.position = "none"
    )
  
  if (remove_x) {
    p <- p + theme(axis.text.x = element_blank())
  }
  
  p
}

# ---------------------------
# Individual plots
# ---------------------------

# Individual plots (keep x-axis labels everywhere)
stomach_pH_plot <- create_violin_plot(
  gastro_data,
  "stomach_p_h",
  "Stomach pH",
  letters_df = gi_letters
)

pH_plot <- create_violin_plot(
  gastro_data,
  "intestinal_p_h",
  "Intestinal pH",
  letters_df = gi_letters
)

TCO2_plot <- create_violin_plot(
  gastro_data,
  "intestinal_tco2",
  expression(bold("Intestinal TCO"[2] ~ "(mmol/L)")),
  letters_df = gi_letters
)

bicarb_plot <- create_violin_plot(
  gastro_data,
  "intestinal_bicarbonate_equiv",
  expression(bold("Intestinal HCO"[3]^"-" ~ "(mequiv/L)")),
  letters_df = gi_letters
)


# ---------------------------
# Combine into 2×2 panel
# ---------------------------

gastro_panel <- ((stomach_pH_plot | pH_plot) /
                   (TCO2_plot | bicarb_plot)) +
  patchwork::plot_annotation(tag_levels = "A") &
  ggplot2::theme(
    plot.tag = ggplot2::element_text(size = 18, face = "bold"),
    plot.tag.position = c(0.15, 0.98)
  )


gastro_panel

# ---------------------------
# Save gastrointestinal chemistry panel
# ---------------------------

fig_dir <- file.path(outputs, "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

ggplot2::ggsave(
  filename = file.path(fig_dir, "gastrointestinal_chemistry_panel.png"),
  plot = gastro_panel,
  width = 12,   # ← wider than before
  height = 8,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(fig_dir, "gastrointestinal_chemistry_panel.pdf"),
  plot = gastro_panel,
  width = 12,
  height = 8
)
