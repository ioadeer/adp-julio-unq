
# ============================================================
# FINAL ADP FIGURE - SIX PANELS
# 04_Final_Figure.R
#
# Automatic file detection
# No model fitting
# No bootstrap calculations
# ============================================================

rm(list = ls())
graphics.off()

# ============================================================
# 01. PACKAGES
# ============================================================

packages <- c(
  "ggplot2",
  "dplyr",
  "patchwork",
  "scales"
)

missing <- packages[
  !vapply(
    packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing) > 0) {
  install.packages(missing)
}

library(ggplot2)
library(dplyr)
library(patchwork)
library(scales)

set.seed(2026)

# ============================================================
# 02. AUTOMATIC FILE DETECTION
# ============================================================

PROJECT_DIR <- path.expand(
  "~/GitHub/adp-julio-unq/2025-analysis/ADP_Virtual_vs_Casero"
)

cat("\nSearching for complementary analysis...\n")

if (!dir.exists(PROJECT_DIR)) {
  stop("Project directory not found: ", PROJECT_DIR)
}

files <- list.files(
  path = PROJECT_DIR,
  pattern = "^Figure_data_complementary\\.rds$",
  recursive = TRUE,
  full.names = TRUE
)

if (length(files) == 0) {
  stop(
    "Figure_data_complementary.rds not found in: ",
    PROJECT_DIR
  )
}

# Select the most recent file

input <- files[which.max(file.info(files)$mtime)]

root <- dirname(input)

cat("\nFile found:\n")
cat(input, "\n")

fd <- readRDS(input)

stats_dir <- file.path(root, "statistics")

output <- file.path(root, "FINAL_FIGURE")

dir.create(
  output,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!dir.exists(stats_dir)) {
  stop("Statistics directory not found: ", stats_dir)
}

read_stat <- function(name) {
  
  path <- file.path(
    stats_dir,
    paste0(name, ".csv")
  )
  
  if (!file.exists(path)) {
    stop("Missing statistical file: ", path)
  }
  
  cat("Reading:", basename(path), "\n")
  
  read.csv(
    path,
    stringsAsFactors = FALSE
  )
}

# ============================================================
# 03. GRAPHICAL SETTINGS
# ============================================================

CONDITIONS <- c(
  "Controlled environment",
  "Unknown environment"
)

COLOURS <- c(
  "Controlled environment" = "#2166AC",
  "Unknown environment" = "#20B26B"
)

BASE_SIZE <- 13
TITLE_SIZE <- 14
AXIS_SIZE <- 12
LEGEND_SIZE <- 13

STAR_SIZE <- 5
POINT_SIZE <- 2.8
LINE_WIDTH <- 1.1

RIBBON_ALPHA <- 0.15
INDIVIDUAL_ALPHA <- 0.30

FIG_WIDTH <- 13
FIG_HEIGHT <- 10
FIG_DPI <- 600

TOP_WIDTHS <- c(2, 1)
BOTTOM_WIDTHS <- c(2.5, 2.5, 1)
ROW_HEIGHTS <- c(1.65, 1)

condition_factor <- function(x) {
  
  factor(
    x,
    levels = CONDITIONS
  )
}

p_to_stars <- function(p) {
  
  case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ ""
  )
}

theme_final <- theme_classic(
  base_size = BASE_SIZE
) +
  
  theme(
    plot.title = element_text(
      size = TITLE_SIZE,
      face = "bold",
      hjust = 0.5
    ),
    
    plot.tag = element_text(
      size = 17,
      face = "bold"
    ),
    
    axis.title = element_text(
      size = AXIS_SIZE
    ),
    
    axis.text = element_text(
      size = AXIS_SIZE,
      colour = "black"
    ),
    
    axis.line = element_line(
      linewidth = 0.5
    ),
    
    axis.ticks = element_line(
      linewidth = 0.5
    ),
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = LEGEND_SIZE
    ),
    
    legend.position = "bottom",
    
    plot.margin = margin(
      8, 10, 8, 10
    )
  )

# ============================================================
# 04. LOAD DEFINITIVE PAD MODEL RESULTS
# ============================================================

cat("\nLoading PAD results...\n")

# Selected model: common_interaction

population <- read_stat(
  "06_parameters_common"
)

individual <- read_stat(
  "16_individual_parameters_common"
)

curve <- read_stat(
  "15_curve_log_scale_common"
)

pad_contrasts <- read_stat(
  "14_distance_contrasts_common"
)

population$condition <- condition_factor(
  population$condition
)

individual$condition <- condition_factor(
  individual$condition
)

population <- population %>%
  arrange(condition)

# Support different confidence interval column names

if (!"asymp.LCL" %in% names(curve)) {
  
  if ("lower.CL" %in% names(curve)) {
    
    curve$asymp.LCL <- curve$lower.CL
    
  } else if ("lower" %in% names(curve)) {
    
    curve$asymp.LCL <- curve$lower
    
  } else {
    
    stop("Lower confidence interval not found in curve data.")
  }
}

if (!"asymp.UCL" %in% names(curve)) {
  
  if ("upper.CL" %in% names(curve)) {
    
    curve$asymp.UCL <- curve$upper.CL
    
  } else if ("upper" %in% names(curve)) {
    
    curve$asymp.UCL <- curve$upper
    
  } else {
    
    stop("Upper confidence interval not found in curve data.")
  }
}

curve <- curve %>%
  mutate(
    condition = condition_factor(condition),
    distance = 10^log_d,
    perceived = 10^emmean,
    lower = 10^asymp.LCL,
    upper = 10^asymp.UCL
  )

# Observed geometric means

if (is.null(fd$cells)) {
  stop("The RDS file does not contain the cells object.")
}

observed <- fd$cells %>%
  mutate(
    condition = condition_factor(condition)
  ) %>%
  group_by(
    condition,
    target_distance
  ) %>%
  summarise(
    perceived = 10^mean(
      log_p,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(population)

# ============================================================
# 05. SIGNIFICANCE BRACKET FUNCTION
# ============================================================

add_bracket <- function(
    plot,
    p,
    y,
    tip,
    text_offset,
    x1 = 1,
    x2 = 2) {
  
  stars <- p_to_stars(p)
  
  if (length(stars) != 1) {
    stop("A single p-value is required.")
  }
  
  if (stars == "") {
    return(plot)
  }
  
  plot +
    
    annotate(
      "segment",
      x = x1,
      xend = x2,
      y = y,
      yend = y,
      linewidth = 0.5
    ) +
    
    annotate(
      "segment",
      x = x1,
      xend = x1,
      y = y - tip,
      yend = y,
      linewidth = 0.5
    ) +
    
    annotate(
      "segment",
      x = x2,
      xend = x2,
      y = y - tip,
      yend = y,
      linewidth = 0.5
    ) +
    
    annotate(
      "text",
      x = mean(c(x1, x2)),
      y = y + text_offset,
      label = stars,
      size = STAR_SIZE
    ) +
    
    expand_limits(
      y = y + 2 * text_offset
    )
}

# ============================================================
# 06. PANEL A - AUDITORY DISTANCE PERCEPTION
# ============================================================

cat("\nCreating panel A...\n")

equations <- population %>%
  mutate(
    equation = sprintf(
      "y == %.2f * x^{%.2f}",
      k,
      alpha
    )
  )

ymax_A <- max(
  curve$upper,
  observed$perceived,
  6,
  na.rm = TRUE
)

equations$x <- 1.15

equations$y <- ymax_A * c(
  1.12,
  1.04
)

pA <- ggplot() +
  
  geom_abline(
    intercept = 0,
    slope = 1,
    colour = "grey55",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  
  geom_ribbon(
    data = curve,
    aes(
      x = distance,
      ymin = lower,
      ymax = upper,
      fill = condition
    ),
    alpha = RIBBON_ALPHA
  ) +
  
  geom_line(
    data = curve,
    aes(
      x = distance,
      y = perceived,
      colour = condition
    ),
    linewidth = LINE_WIDTH
  ) +
  
  geom_point(
    data = observed,
    aes(
      x = target_distance,
      y = perceived,
      colour = condition
    ),
    size = POINT_SIZE
  ) +
  
  geom_text(
    data = equations,
    aes(
      x = x,
      y = y,
      label = equation,
      colour = condition
    ),
    parse = TRUE,
    hjust = 0,
    size = 4.6,
    show.legend = FALSE
  ) +
  
  scale_colour_manual(
    values = COLOURS,
    breaks = CONDITIONS
  ) +
  
  scale_fill_manual(
    values = COLOURS
  ) +
  
  scale_x_continuous(
    breaks = 1:6,
    limits = c(0.8, 6.2)
  ) +
  
  scale_y_continuous(
    limits = c(0, ymax_A * 1.20),
    expand = expansion(
      mult = c(0, 0.02)
    )
  ) +
  
  labs(
    tag = "A",
    title = "Auditory distance perception",
    x = "Simulated distance (m)",
    y = "Perceived distance (m)"
  ) +
  
  theme_final +
  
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
  )

# ============================================================
# 07. PANEL B - POWER-LAW EXPONENT
# ============================================================

cat("\nCreating panel B...\n")

pB <- ggplot() +
  
  geom_hline(
    yintercept = 1,
    colour = "grey55",
    linetype = "dashed"
  ) +
  
  geom_jitter(
    data = individual,
    aes(
      x = condition,
      y = alpha,
      colour = condition
    ),
    width = 0.12,
    height = 0,
    alpha = INDIVIDUAL_ALPHA,
    size = 1.7
  ) +
  
  geom_errorbar(
    data = population,
    aes(
      x = condition,
      ymin = alpha_lower,
      ymax = alpha_upper,
      colour = condition
    ),
    width = 0.12,
    linewidth = 1.1
  ) +
  
  geom_point(
    data = population,
    aes(
      x = condition,
      y = alpha,
      fill = condition
    ),
    shape = 23,
    size = 4.5,
    colour = "black",
    stroke = 0.5
  ) +
  
  scale_colour_manual(
    values = COLOURS
  ) +
  
  scale_fill_manual(
    values = COLOURS
  ) +
  
  scale_x_discrete(
    labels = NULL
  ) +
  
  labs(
    tag = "B",
    title = "Power-law exponent",
    x = NULL,
    y = expression(alpha)
  ) +
  
  theme_final +
  
  theme(
    axis.ticks.x = element_blank()
  )

alpha_max <- max(
  individual$alpha,
  population$alpha_upper,
  1,
  na.rm = TRUE
)

alpha_range <- diff(
  range(
    c(individual$alpha, 1),
    na.rm = TRUE
  )
)

pB <- add_bracket(
  pB,
  p = population$p_alpha[1],
  y = alpha_max + alpha_range * 0.07,
  tip = alpha_range * 0.025,
  text_offset = alpha_range * 0.04
)

# ============================================================
# 08. PANEL C - POWER-LAW CONSTANT
# ============================================================

cat("\nCreating panel C...\n")

pC <- ggplot() +
  
  geom_hline(
    yintercept = 1,
    colour = "grey55",
    linetype = "dashed"
  ) +
  
  geom_jitter(
    data = individual,
    aes(
      x = condition,
      y = k,
      colour = condition
    ),
    width = 0.12,
    height = 0,
    alpha = INDIVIDUAL_ALPHA,
    size = 1.7
  ) +
  
  geom_errorbar(
    data = population,
    aes(
      x = condition,
      ymin = k_lower,
      ymax = k_upper,
      colour = condition
    ),
    width = 0.12,
    linewidth = 1.1
  ) +
  
  geom_point(
    data = population,
    aes(
      x = condition,
      y = k,
      fill = condition
    ),
    shape = 23,
    size = 4.5,
    colour = "black",
    stroke = 0.5
  ) +
  
  scale_colour_manual(
    values = COLOURS
  ) +
  
  scale_fill_manual(
    values = COLOURS
  ) +
  
  scale_x_discrete(
    labels = NULL
  ) +
  
  scale_y_log10(
    labels = label_number()
  ) +
  
  labs(
    tag = "C",
    title = "Power-law constant",
    x = NULL,
    y = expression(k)
  ) +
  
  theme_final +
  
  theme(
    axis.ticks.x = element_blank()
  )

kmax <- max(
  individual$k,
  population$k_upper,
  1,
  na.rm = TRUE
)

pC <- add_bracket(
  pC,
  p = population$p_k[1],
  y = kmax * 1.20,
  tip = kmax * 0.07,
  text_offset = kmax * 0.12
)

# ============================================================
# 09. LOAD VARIABILITY RESULTS
# ============================================================

cat("\nLoading variability results...\n")

variability <- read_stat(
  "32_bootstrap_observed"
) %>%
  
  filter(
    grepl(
      "^(intra|inter)_[CU]_[1-6]$",
      metric
    )
  ) %>%
  
  mutate(
    type = sub(
      "_.*$",
      "",
      metric
    ),
    
    condition = ifelse(
      grepl("_C_", metric),
      CONDITIONS[1],
      CONDITIONS[2]
    ),
    
    condition = condition_factor(
      condition
    ),
    
    distance = as.numeric(
      sub("^.*_", "", metric)
    )
  ) %>%
  
  arrange(
    type,
    condition,
    distance
  )

intra <- variability %>%
  filter(type == "intra")

inter <- variability %>%
  filter(type == "inter")

if (nrow(intra) != 12 || nrow(inter) != 12) {
  stop("Unexpected number of variability estimates.")
}

# Tweedie mixed-model contrasts

intra_tests <- read_stat(
  "22_distance_intra_tweedie"
) %>%
  
  mutate(
    distance = round(10^log_d),
    stars = p_to_stars(p_holm)
  )

inter_tests <- read_stat(
  "22_distance_inter_tweedie"
) %>%
  
  mutate(
    distance = round(10^log_d),
    stars = p_to_stars(p_holm)
  )

# Simultaneous bootstrap confidence intervals

intra_boot <- read_stat(
  "33_bootstrap_difference_intra"
)

inter_boot <- read_stat(
  "33_bootstrap_difference_inter"
)

variance_max <- max(
  variability$upper,
  na.rm = TRUE
)

VAR_Y_MAX <- variance_max * 1.22

# ============================================================
# 10. VARIABILITY PLOT FUNCTION
# ============================================================

variance_plot <- function(
    data,
    tests,
    bootstrap,
    panel,
    title) {
  
  annotations <- data %>%
    
    group_by(distance) %>%
    
    summarise(
      y = max(upper) +
        variance_max * 0.055,
      
      .groups = "drop"
    ) %>%
    
    left_join(
      tests %>%
        select(
          distance,
          stars
        ),
      by = "distance"
    ) %>%
    
    left_join(
      bootstrap %>%
        select(
          distance,
          simultaneous_lower,
          simultaneous_upper
        ),
      by = "distance"
    ) %>%
    
    mutate(
      bootstrap_sig =
        simultaneous_lower > 0 |
        simultaneous_upper < 0,
      
      stars = coalesce(
        stars,
        ""
      ),
      
      label = paste0(
        stars,
        ifelse(
          coalesce(bootstrap_sig, FALSE),
          "\u2020",
          ""
        )
      )
    )
  
  ggplot(
    data,
    aes(
      x = distance,
      y = estimate,
      colour = condition,
      fill = condition,
      group = condition
    )
  ) +
    
    geom_ribbon(
      aes(
        ymin = lower,
        ymax = upper
      ),
      alpha = RIBBON_ALPHA,
      colour = NA
    ) +
    
    geom_line(
      linewidth = LINE_WIDTH
    ) +
    
    geom_point(
      size = POINT_SIZE
    ) +
    
    geom_text(
      data = annotations,
      aes(
        x = distance,
        y = y,
        label = label
      ),
      inherit.aes = FALSE,
      colour = "black",
      size = STAR_SIZE
    ) +
    
    scale_colour_manual(
      values = COLOURS
    ) +
    
    scale_fill_manual(
      values = COLOURS
    ) +
    
    scale_x_continuous(
      breaks = 1:6,
      limits = c(0.8, 6.2)
    ) +
    
    scale_y_continuous(
      limits = c(0, VAR_Y_MAX),
      expand = expansion(
        mult = c(0, 0.02)
      )
    ) +
    
    labs(
      tag = panel,
      title = title,
      x = "Simulated distance (m)",
      y = expression(
        Variance ~ (log[10]^2)
      )
    ) +
    
    theme_final
}

# ============================================================
# 11. PANEL D - INTRA-SUBJECT VARIANCE
# ============================================================

cat("\nCreating panel D...\n")

pD <- variance_plot(
  data = intra,
  tests = intra_tests,
  bootstrap = intra_boot,
  panel = "D",
  title = "Intra-subject variance"
)

# ============================================================
# 12. PANEL E - INTER-SUBJECT VARIANCE
# ============================================================

cat("\nCreating panel E...\n")

pE <- variance_plot(
  data = inter,
  tests = inter_tests,
  bootstrap = inter_boot,
  panel = "E",
  title = "Inter-subject variance"
)

# ============================================================
# 13. LOAD DIRECT PERCEPTUAL BIAS
# ============================================================

cat("\nLoading direct bias results...\n")

# All available participants: N = 108

bias <- read_stat(
  "28_summary_bias_available"
) %>%
  
  mutate(
    condition = condition_factor(condition),
    stars = p_to_stars(p_holm)
  )

bias_contrast <- read_stat(
  "27_Welch_bias_available"
)

print(bias)
print(bias_contrast)

# Support both common p-value column names

if (!"p" %in% names(bias_contrast)) {
  
  if ("p.value" %in% names(bias_contrast)) {
    
    bias_contrast$p <- bias_contrast$p.value
    
  } else {
    
    stop("Welch test p-value column not found.")
  }
}

bias_range <- diff(
  range(
    c(
      bias$percent_lower,
      bias$percent_upper,
      0
    ),
    na.rm = TRUE
  )
)

bias <- bias %>%
  mutate(
    star_y = percent_upper +
      bias_range * 0.06
  )

# ============================================================
# 14. PANEL F - PERCEPTUAL BIAS
# ============================================================

cat("\nCreating panel F...\n")

pF <- ggplot(
  bias,
  aes(
    x = condition,
    y = percent
  )
) +
  
  geom_hline(
    yintercept = 0,
    colour = "grey55",
    linetype = "dashed"
  ) +
  
  geom_errorbar(
    aes(
      ymin = percent_lower,
      ymax = percent_upper,
      colour = condition
    ),
    width = 0.15,
    linewidth = 1.1
  ) +
  
  geom_point(
    aes(
      fill = condition
    ),
    shape = 23,
    size = 4.5,
    colour = "black",
    stroke = 0.5
  ) +
  
  geom_text(
    aes(
      y = star_y,
      label = stars
    ),
    colour = "black",
    size = STAR_SIZE
  ) +
  
  scale_colour_manual(
    values = COLOURS
  ) +
  
  scale_fill_manual(
    values = COLOURS
  ) +
  
  scale_x_discrete(
    labels = NULL
  ) +
  
  scale_y_continuous(
    labels = function(x) {
      paste0(x, "%")
    }
  ) +
  
  labs(
    tag = "F",
    title = "Bias",
    x = NULL,
    y = "Relative bias"
  ) +
  
  theme_final +
  
  theme(
    axis.ticks.x = element_blank()
  )

# Between-condition Welch test

pF <- add_bracket(
  pF,
  p = bias_contrast$p[1],
  
  y = max(
    bias$star_y,
    na.rm = TRUE
  ) + bias_range * 0.12,
  
  tip = bias_range * 0.035,
  
  text_offset = bias_range * 0.045
)

# ============================================================
# 15. REMOVE DUPLICATED LEGENDS
# ============================================================

pB <- pB +
  guides(
    colour = "none",
    fill = "none"
  )

pC <- pC +
  guides(
    colour = "none",
    fill = "none"
  )

pD <- pD +
  guides(
    colour = "none",
    fill = "none"
  )

pE <- pE +
  guides(
    colour = "none",
    fill = "none"
  )

pF <- pF +
  guides(
    colour = "none",
    fill = "none"
  )

# ============================================================
# 16. ASSEMBLE FINAL SIX-PANEL FIGURE
# ============================================================

cat("\nAssembling final figure...\n")

right_column <- wrap_plots(
  pB,
  pC,
  ncol = 1,
  heights = c(1, 1)
)

top_row <- wrap_plots(
  pA,
  right_column,
  nrow = 1,
  widths = TOP_WIDTHS
)

bottom_row <- wrap_plots(
  pD,
  pE,
  pF,
  nrow = 1,
  widths = BOTTOM_WIDTHS
)

final_figure <- wrap_plots(
  top_row,
  bottom_row,
  ncol = 1,
  heights = ROW_HEIGHTS,
  guides = "collect"
) +
  
  plot_annotation(
    caption = paste(
      "* p < 0.05; ** p < 0.01; *** p < 0.001.",
      "\u2020 Simultaneous 95% bootstrap CI",
      "of the difference excludes zero.\n",
      "Panels D-E: stars indicate Holm-adjusted",
      "Tweedie model contrasts.",
      "Panel F: stars above estimates indicate",
      "differences from zero."
    ),
    
    theme = theme(
      plot.caption = element_text(
        size = 9,
        hjust = 0,
        colour = "black"
      )
    )
  )

final_figure <- final_figure &
  
  theme(
    legend.position = "bottom",
    
    legend.justification = "center",
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = LEGEND_SIZE
    )
  )

# ============================================================
# 17. SAVE EDITABLE R OBJECTS
# ============================================================

cat("\nSaving editable figure objects...\n")

saveRDS(
  final_figure,
  file.path(
    output,
    "FINAL_FIGURE.rds"
  )
)

saveRDS(
  list(
    pA = pA,
    pB = pB,
    pC = pC,
    pD = pD,
    pE = pE,
    pF = pF
  ),
  
  file.path(
    output,
    "individual_panels.rds"
  )
)

saveRDS(
  list(
    population = population,
    individual = individual,
    curve = curve,
    observed = observed,
    intra = intra,
    inter = inter,
    intra_tests = intra_tests,
    inter_tests = inter_tests,
    intra_boot = intra_boot,
    inter_boot = inter_boot,
    bias = bias,
    bias_contrast = bias_contrast,
    colours = COLOURS
  ),
  
  file.path(
    output,
    "FINAL_FIGURE_DATA.rds"
  )
)

# ============================================================
# 18. DISPLAY FIGURE
# ============================================================

cat("\nDisplaying final figure...\n")

print(final_figure)

# ============================================================
# 19. EXPORT HIGH-RESOLUTION FIGURES
# ============================================================

cat("\nExporting PNG...\n")

ggsave(
  filename = file.path(
    output,
    "FIGURE_FINAL_ADP.png"
  ),
  
  plot = final_figure,
  
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  
  units = "in",
  dpi = FIG_DPI,
  
  bg = "white"
)

cat("\nExporting PDF...\n")

ggsave(
  filename = file.path(
    output,
    "FIGURE_FINAL_ADP.pdf"
  ),
  
  plot = final_figure,
  
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  
  units = "in",
  
  bg = "white"
)

cat("\nExporting TIFF...\n")

ggsave(
  filename = file.path(
    output,
    "FIGURE_FINAL_ADP.tiff"
  ),
  
  plot = final_figure,
  
  width = FIG_WIDTH,
  height = FIG_HEIGHT,
  
  units = "in",
  dpi = FIG_DPI,
  
  compression = "lzw",
  
  bg = "white"
)

# ============================================================
# 20. EXPORT INDIVIDUAL PANELS
# ============================================================

cat("\nExporting individual panels...\n")

panels <- list(
  A = pA,
  B = pB,
  C = pC,
  D = pD,
  E = pE,
  F = pF
)

panel_dir <- file.path(
  output,
  "individual_panels"
)

dir.create(
  panel_dir,
  showWarnings = FALSE
)

for (nm in names(panels)) {
  
  ggsave(
    filename = file.path(
      panel_dir,
      paste0("Panel_", nm, ".png")
    ),
    
    plot = panels[[nm]],
    
    width = ifelse(
      nm == "A",
      8,
      5
    ),
    
    height = 5,
    
    units = "in",
    dpi = FIG_DPI,
    
    bg = "white"
  )
}

# ============================================================
# 21. COMPLETE
# ============================================================

cat("\n")
cat("==========================================\n")
cat("FINAL FIGURE COMPLETED\n")
cat("==========================================\n")
cat("Selected PAD model: common_interaction\n")
cat("Variability inference: Tweedie models\n")
cat("Bias: all available participants\n")
cat("No models were fitted.\n")
cat("No bootstrap calculations were repeated.\n")
cat("\nInput file:\n")
cat(normalizePath(input), "\n")
cat("\nOutput folder:\n")
cat(normalizePath(output), "\n")
cat("==========================================\n")

writeLines(
  c(
    "FINAL FIGURE COMPLETED",
    paste("Date:", Sys.time()),
    paste("Input:", input),
    "PAD model: common_interaction",
    "Variability: Tweedie and bootstrap",
    "Bias: all available participants",
    "No model fitting",
    "No bootstrap recalculation"
  ),
  
  con = file.path(
    output,
    "FIGURE_RUN_STATUS.txt"
  )
)
