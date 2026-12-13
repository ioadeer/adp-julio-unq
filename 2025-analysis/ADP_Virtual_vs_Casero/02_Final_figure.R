
# ============================================================
# ADP - FINAL PUBLICATION FIGURE
#
# Independent graphical script
# No statistical models are fitted here
# ============================================================

rm(list = ls())

library(tidyverse)
library(patchwork)

# ============================================================
# 01. LOAD PREVIOUS RESULTS
# ============================================================

input_file <- "ADP_complete_analysis/Figure_data.rds"

if (!file.exists(input_file)) {
  input_file <- file.choose()
}

figure_data <- readRDS(input_file)

list2env(
  figure_data,
  envir = .GlobalEnv
)

fig_dir <- file.path(
  dirname(input_file),
  "figures"
)

dir.create(
  fig_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ============================================================
# 02. GRAPHICAL CONFIGURATION
# ============================================================

colours <- c(
  "Controlled environment" = "#2166AC",
  "Unknown environment" = "#20B26B"
)

short_labels <- c(
  "Controlled environment" = "Controlled",
  "Unknown environment" = "Unknown"
)

# Figure dimensions

FIG_WIDTH <- 13
FIG_HEIGHT <- 10
FIG_DPI <- 600

# Font sizes

BASE_SIZE <- 12
TITLE_SIZE <- 12
AXIS_TITLE_SIZE <- 12
AXIS_TEXT_SIZE <- 11
TAG_SIZE <- 16
LEGEND_SIZE <- 12
EQUATION_SIZE <- 4.5
STAR_SIZE <- 5

# Graphical parameters

LINE_WIDTH <- 1.2
POINT_SIZE <- 2.8
RIBBON_ALPHA <- 0.15

# Significance configuration

SHOW_NS <- FALSE
SHOW_DISTANCE_STARS <- TRUE
SHOW_INDIVIDUAL_POINTS <- TRUE

# Legend position:
# "bottom", "top", "right", "left"

LEGEND_POSITION <- "bottom"

# Relative panel widths

TOP_WIDTHS <- c(2, 1)

BOTTOM_WIDTHS <- c(
  2.5,
  2.5,
  1
)

ROW_HEIGHTS <- c(
  1.65,
  1
)

# ============================================================
# 03. SIGNIFICANCE FUNCTIONS
# ============================================================

p_to_stars <- function(p) {
  
  case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ if (SHOW_NS) "ns" else ""
  )
  
}

add_significance <- function(
    plot,
    p_value,
    y,
    tip_length,
    text_offset
) {
  
  label <- p_to_stars(p_value)
  
  if (is.na(label) || label == "") {
    return(plot)
  }
  
  plot +
    
    annotate(
      "segment",
      x = 1,
      xend = 2,
      y = y,
      yend = y,
      linewidth = 0.5
    ) +
    
    annotate(
      "segment",
      x = 1,
      xend = 1,
      y = y,
      yend = y - tip_length,
      linewidth = 0.5
    ) +
    
    annotate(
      "segment",
      x = 2,
      xend = 2,
      y = y,
      yend = y - tip_length,
      linewidth = 0.5
    ) +
    
    annotate(
      "text",
      x = 1.5,
      y = y + text_offset,
      label = label,
      size = STAR_SIZE
    )
  
}

# ============================================================
# 04. GRAPHICAL THEME
# ============================================================

base_theme <- theme_classic(
  base_size = BASE_SIZE
) +
  
  theme(
    
    text = element_text(
      family = "sans",
      colour = "black"
    ),
    
    axis.title = element_text(
      size = AXIS_TITLE_SIZE
    ),
    
    axis.text = element_text(
      size = AXIS_TEXT_SIZE,
      colour = "black"
    ),
    
    plot.title = element_text(
      size = TITLE_SIZE,
      face = "bold",
      hjust = 0.5
    ),
    
    plot.tag = element_text(
      size = TAG_SIZE,
      face = "bold"
    ),
    
    axis.line = element_line(
      linewidth = 0.5
    ),
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = LEGEND_SIZE
    ),
    
    legend.position = LEGEND_POSITION,
    
    legend.direction = "horizontal",
    
    legend.key.width = grid::unit(
      1.3,
      "cm"
    ),
    
    plot.margin = margin(
      10, 10, 10, 10
    )
    
  )

# ============================================================
# 05. SIGNIFICANCE SUMMARY
# ============================================================

significance_summary <- tibble(
  
  comparison = c(
    "Power-law exponent",
    "Scaling constant",
    "Global intra-subject variability",
    "Global inter-subject variability",
    "Global perceptual bias"
  ),
  
  p_value = c(
    slope_contrast$p.value[1],
    intercept_contrast$p.value[1],
    intra_global_test$p.value,
    global_inter_test$p_permutation[1],
    bias_contrast$p.value[1]
  )
  
) %>%
  
  mutate(
    significance = p_to_stars(p_value)
  )

print(
  significance_summary,
  n = Inf
)

# ============================================================
# 06. PANEL A - AUDITORY DISTANCE PERCEPTION
# ============================================================

max_y <- max(
  pred$upper,
  observed$perceived,
  6,
  na.rm = TRUE
)

equations <- population %>%
  
  mutate(
    
    equation = sprintf(
      "y == %.2f * x^{%.2f}",
      k,
      alpha
    ),
    
    label_x = 0.4,
    
    label_y = max_y *
      if_else(
        condition == conditions[1],
        1.25,
        1.10
      )
    
  )

pA <- ggplot(
  
  pred,
  
  aes(
    distance,
    perceived,
    colour = condition,
    fill = condition
  )
  
) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    colour = "grey50",
    linetype = "dashed",
    linewidth = 0.7
  ) +
  
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    alpha = RIBBON_ALPHA,
    colour = NA,
    show.legend = FALSE
  ) +
  
  geom_line(
    linewidth = LINE_WIDTH
  ) +
  
  geom_point(
    
    data = observed,
    
    aes(
      target_distance,
      perceived,
      colour = condition
    ),
    
    inherit.aes = FALSE,
    size = POINT_SIZE,
    show.legend = FALSE
    
  ) +
  
  geom_label(
    
    data = equations,
    
    aes(
      x = label_x,
      y = label_y,
      label = equation,
      colour = condition
    ),
    
    inherit.aes = FALSE,
    parse = TRUE,
    hjust = 0,
    size = EQUATION_SIZE,
    fill = "white",
    show.legend = FALSE
    
  ) +
  
  scale_colour_manual(
    values = colours
  ) +
  
  scale_fill_manual(
    values = colours
  ) +
  
  scale_x_continuous(
    breaks = 0:6,
    limits = c(0, 6.2)
  ) +
  
  expand_limits(
    y = c(0, max_y * 1.35)
  ) +
  
  labs(
    title = "Auditory distance perception",
    x = "Simulated distance (m)",
    y = "Perceived distance (m)",
    tag = "A"
  ) +
  
  base_theme

# ============================================================
# 07. PANEL B - POWER-LAW EXPONENT
# ============================================================

pB <- ggplot(
  
  population,
  
  aes(
    condition,
    alpha,
    colour = condition
  )
  
) +
  
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  geom_errorbar(
    
    aes(
      ymin = alpha_lower,
      ymax = alpha_upper
    ),
    
    width = 0.12,
    linewidth = 0.8
    
  ) +
  
  geom_point(
    shape = 18,
    size = 4
  ) +
  
  scale_colour_manual(
    values = colours
  ) +
  
  scale_x_discrete(
    labels = short_labels
  ) +
  
  labs(
    title = "Power-law exponent",
    x = NULL,
    y = expression(alpha),
    tag = "B"
  ) +
  
  base_theme +
  
  theme(
    legend.position = "none"
  )

if (SHOW_INDIVIDUAL_POINTS) {
  
  pB <- pB +
    
    geom_point(
      
      data = individual_parameters,
      
      position = position_jitter(
        width = 0.12,
        height = 0,
        seed = 2026
      ),
      
      alpha = 0.18,
      size = 1.3
      
    )
  
}

alpha_max <- max(
  population$alpha_upper,
  if (SHOW_INDIVIDUAL_POINTS) {
    individual_parameters$alpha
  } else {
    population$alpha
  },
  1,
  na.rm = TRUE
)

pB <- add_significance(
  
  pB,
  
  p_value = slope_contrast$p.value[1],
  
  y = alpha_max + 0.12,
  
  tip_length = 0.035,
  
  text_offset = 0.045
  
) +
  
  expand_limits(
    y = alpha_max + 0.25
  )

# ============================================================
# 08. PANEL C - SCALING CONSTANT
# ============================================================

pC <- ggplot(
  
  population,
  
  aes(
    condition,
    k,
    colour = condition
  )
  
) +
  
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  geom_errorbar(
    
    aes(
      ymin = k_lower,
      ymax = k_upper
    ),
    
    width = 0.12,
    linewidth = 0.8
    
  ) +
  
  geom_point(
    shape = 18,
    size = 4
  ) +
  
  scale_y_log10() +
  
  scale_colour_manual(
    values = colours
  ) +
  
  scale_x_discrete(
    labels = short_labels
  ) +
  
  labs(
    title = "Scaling constant",
    x = NULL,
    y = expression(k),
    tag = "C"
  ) +
  
  base_theme +
  
  theme(
    legend.position = "none"
  )

if (SHOW_INDIVIDUAL_POINTS) {
  
  pC <- pC +
    
    geom_point(
      
      data = individual_parameters,
      
      position = position_jitter(
        width = 0.12,
        height = 0,
        seed = 2026
      ),
      
      alpha = 0.18,
      size = 1.3
      
    )
  
}

k_max <- max(
  population$k_upper,
  if (SHOW_INDIVIDUAL_POINTS) {
    individual_parameters$k
  } else {
    population$k
  },
  1,
  na.rm = TRUE
)

pC <- add_significance(
  
  pC,
  
  p_value = intercept_contrast$p.value[1],
  
  y = k_max * 1.25,
  
  tip_length = k_max * 0.08,
  
  text_offset = k_max * 0.13
  
) +
  
  expand_limits(
    y = k_max * 1.65
  )

# ============================================================
# 09. PREPARE VARIABILITY ANNOTATIONS
# ============================================================

variability_max <- max(
  var_results$intra_upper,
  var_results$inter_upper,
  na.rm = TRUE
)

intra_stars <- var_results %>%
  
  group_by(target_distance) %>%
  
  summarise(
    y = max(intra_upper) +
      variability_max * 0.055,
    .groups = "drop"
  ) %>%
  
  left_join(
    
    intra_contrasts %>%
      
      transmute(
        target_distance = round(distance),
        p_value = p_holm
      ),
    
    by = "target_distance"
    
  ) %>%
  
  mutate(
    label = p_to_stars(p_value)
  )

# Inter-subject variability:
# Use bootstrap difference confidence intervals.
# No exact p-value is inferred from these intervals.

inter_stars <- var_results %>%
  
  group_by(target_distance) %>%
  
  summarise(
    y = max(inter_upper) +
      variability_max * 0.055,
    .groups = "drop"
  ) %>%
  
  left_join(
    var_difference_ci,
    by = "target_distance"
  ) %>%
  
  mutate(
    
    label = case_when(
      
      inter_difference_lower > 0 |
        inter_difference_upper < 0 ~
        "\u2020",
      
      TRUE ~ ""
      
    )
    
  )

# ============================================================
# 10. PANEL D - INTRA-SUBJECT VARIABILITY
# ============================================================

pD <- ggplot(
  
  var_results,
  
  aes(
    target_distance,
    intra,
    colour = condition,
    group = condition
  )
  
) +
  
  geom_errorbar(
    
    aes(
      ymin = intra_lower,
      ymax = intra_upper
    ),
    
    width = 0.10,
    linewidth = 0.65
    
  ) +
  
  geom_line(
    linewidth = LINE_WIDTH
  ) +
  
  geom_point(
    size = POINT_SIZE
  ) +
  
  scale_colour_manual(
    values = colours
  ) +
  
  scale_x_continuous(
    breaks = 1:6
  ) +
  
  coord_cartesian(
    
    ylim = c(
      0,
      variability_max * 1.20
    )
    
  ) +
  
  labs(
    
    title = "Intra-subject variability",
    
    x = "Simulated distance (m)",
    
    y = expression(
      "SD of " * log[10] * "(distance)"
    ),
    
    tag = "D"
    
  ) +
  
  base_theme +
  
  theme(
    legend.position = "none"
  )

if (SHOW_DISTANCE_STARS) {
  
  pD <- pD +
    
    geom_text(
      
      data = intra_stars,
      
      aes(
        target_distance,
        y,
        label = label
      ),
      
      inherit.aes = FALSE,
      size = STAR_SIZE,
      colour = "black"
      
    )
  
}

# ============================================================
# 11. PANEL E - INTER-SUBJECT VARIABILITY
# ============================================================

pE <- ggplot(
  
  var_results,
  
  aes(
    target_distance,
    inter,
    colour = condition,
    group = condition
  )
  
) +
  
  geom_errorbar(
    
    aes(
      ymin = inter_lower,
      ymax = inter_upper
    ),
    
    width = 0.10,
    linewidth = 0.65
    
  ) +
  
  geom_line(
    linewidth = LINE_WIDTH
  ) +
  
  geom_point(
    size = POINT_SIZE
  ) +
  
  scale_colour_manual(
    values = colours
  ) +
  
  scale_x_continuous(
    breaks = 1:6
  ) +
  
  coord_cartesian(
    
    ylim = c(
      0,
      variability_max * 1.20
    )
    
  ) +
  
  labs(
    
    title = "Inter-subject variability",
    
    x = "Simulated distance (m)",
    
    y = expression(
      "SD of " * log[10] * "(distance)"
    ),
    
    tag = "E"
    
  ) +
  
  base_theme +
  
  theme(
    legend.position = "none"
  )

if (SHOW_DISTANCE_STARS) {
  
  pE <- pE +
    
    geom_text(
      
      data = inter_stars,
      
      aes(
        target_distance,
        y,
        label = label
      ),
      
      inherit.aes = FALSE,
      size = STAR_SIZE,
      colour = "black"
      
    )
  
}

# ============================================================
# 12. PANEL F - PERCEPTUAL BIAS
# ============================================================

pF <- ggplot(
  
  bias_results,
  
  aes(
    condition,
    bias_percent,
    colour = condition
  )
  
) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  
  geom_errorbar(
    
    aes(
      ymin = lower,
      ymax = upper
    ),
    
    width = 0.15,
    linewidth = 0.8
    
  ) +
  
  geom_point(
    shape = 18,
    size = 4
  ) +
  
  scale_colour_manual(
    values = colours
  ) +
  
  scale_x_discrete(
    
    labels = c(
      "Controlled environment" = "C",
      "Unknown environment" = "U"
    )
    
  ) +
  
  labs(
    title = "Bias",
    x = NULL,
    y = "Relative bias (%)",
    tag = "F"
  ) +
  
  base_theme +
  
  theme(
    legend.position = "none"
  )

bias_max <- max(
  bias_results$upper,
  0,
  na.rm = TRUE
)

bias_min <- min(
  bias_results$lower,
  0,
  na.rm = TRUE
)

bias_range <- max(
  bias_max - bias_min,
  1
)

pF <- add_significance(
  
  pF,
  
  p_value = bias_contrast$p.value[1],
  
  y = bias_max + bias_range * 0.12,
  
  tip_length = bias_range * 0.04,
  
  text_offset = bias_range * 0.06
  
) +
  
  expand_limits(
    
    y = c(
      bias_min,
      bias_max + bias_range * 0.25
    )
    
  )

# ============================================================
# 13. ASSEMBLE FINAL FIGURE
# ============================================================

# Keep only the legend from panel A

pA <- pA +
  guides(
    fill = "none",
    colour = guide_legend(
      nrow = 1,
      byrow = TRUE,
      override.aes = list(
        linewidth = 1.5,
        alpha = 1
      )
    )
  ) +
  theme(
    legend.position = "bottom"
  )

# Remove legends from all other panels

pB <- pB + guides(colour = "none", fill = "none")
pC <- pC + guides(colour = "none", fill = "none")
pD <- pD + guides(colour = "none", fill = "none")
pE <- pE + guides(colour = "none", fill = "none")
pF <- pF + guides(colour = "none", fill = "none")

# Top row

top_row <- wrap_plots(
  pA,
  wrap_plots(
    pB,
    pC,
    ncol = 1
  ),
  nrow = 1,
  widths = TOP_WIDTHS
)

# Bottom row

bottom_row <- wrap_plots(
  pD,
  pE,
  pF,
  nrow = 1,
  widths = BOTTOM_WIDTHS
)

# Final figure

final_figure <- wrap_plots(
  top_row,
  bottom_row,
  ncol = 1,
  heights = ROW_HEIGHTS,
  guides = "collect"
) +
  
  plot_annotation(
    caption = paste(
      "* p < 0.05;",
      "** p < 0.01;",
      "*** p < 0.001.",
      "\u2020 Pointwise 95% bootstrap CI",
      "of the difference excludes zero."
    ),
    
    theme = theme(
      plot.caption = element_text(
        size = 9,
        hjust = 0
      )
    )
  )

final_figure <- final_figure &
  
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.box.just = "center",
    legend.title = element_blank(),
    legend.text = element_text(
      size = LEGEND_SIZE
    ),
    legend.spacing.x = grid::unit(0.3, "cm"),
    legend.key.width = grid::unit(1.2, "cm")
  )
# ============================================================
# 14. DISPLAY FIGURE
# ============================================================

print(final_figure)

# ============================================================
# 15. EXPORT FIGURE
# ============================================================

ggsave(
  
  filename = file.path(
    fig_dir,
    "FIGURE_FINAL_ADP_EDITED.png"
  ),
  
  plot = final_figure,
  
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  units = "in",
  dpi = FIG_DPI,
  bg = "white"
  
)

ggsave(
  
  filename = file.path(
    fig_dir,
    "FIGURE_FINAL_ADP_EDITED.pdf"
  ),
  
  plot = final_figure,
  
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  units = "in",
  bg = "white"
  
)

ggsave(
  
  filename = file.path(
    fig_dir,
    "FIGURE_FINAL_ADP_EDITED.tiff"
  ),
  
  plot = final_figure,
  
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  units = "in",
  dpi = FIG_DPI,
  compression = "lzw",
  bg = "white"
  
)

saveRDS(
  
  final_figure,
  
  file.path(
    fig_dir,
    "FIGURE_FINAL_ADP_EDITED.rds"
  )
  
)

cat(
  "\nFigure successfully generated.\n"
)

# ============================================================
# END OF SCRIPT
# ============================================================

