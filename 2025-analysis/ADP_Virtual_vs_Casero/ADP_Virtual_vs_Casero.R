# ============================================================
# AUDITORY DISTANCE PERCEPTION (ADP)
# CONTROLLED ENVIRONMENT vs UNKNOWN ENVIRONMENT
#
# MASTER ANALYSIS
# PART 1: AUDITORY DISTANCE PERCEPTION
#
# Data screening: Method B
# Statistical analysis: Linear Mixed-Effects Model (LMEM)
# Power-law function: y = k * x^alpha
# ============================================================


# ============================================================
# 00. INITIAL CONFIGURATION
# ============================================================

rm(list = ls())

options(
  repos = c(CRAN = "https://cloud.r-project.org"),
  contrasts = c("contr.sum", "contr.poly"),
  digits = 8,
  scipen = 4
)

set.seed(123)

input <- "data-internet-sala.csv"

if (!file.exists(input)) {
  input <- file.choose()
}

input <- normalizePath(
  input,
  winslash = "/",
  mustWork = TRUE
)

out <- file.path(dirname(input), "ADP_analysis")

fig <- file.path(out, "figures")
fig_ind <- file.path(fig, "individual")
fig_panels <- file.path(fig, "individual_panels")
stat <- file.path(out, "statistics")
dat <- file.path(out, "data")

folders <- c(
  out,
  fig,
  fig_ind,
  fig_panels,
  stat,
  dat
)

for (folder in folders) {
  dir.create(
    folder,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

writeLines(
  "Analysis started. Check R console if COMPLETE is absent.",
  file.path(out, "run_status.txt")
)

message("Output folder: ", out)


# ============================================================
# 01. PACKAGES
# ============================================================

packages <- c(
  "tidyverse",
  "lme4",
  "lmerTest",
  "emmeans",
  "performance"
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

missing <- packages[
  !vapply(
    packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing) > 0) {
  stop(
    "Packages not installed: ",
    paste(missing, collapse = ", ")
  )
}

library(tidyverse)
library(lme4)
library(lmerTest)
library(emmeans)
library(performance)


# ============================================================
# 02. AUXILIARY FUNCTIONS
# ============================================================

save_table <- function(x, name, folder = stat) {
  
  write_csv(
    as.data.frame(x),
    file.path(folder, paste0(name, ".csv"))
  )
  
}

save_plot <- function(
    p,
    name,
    w = 8,
    h = 6,
    folder = fig
) {
  
  ggsave(
    filename = file.path(
      folder,
      paste0(name, ".png")
    ),
    plot = p,
    width = w,
    height = h,
    dpi = 300,
    bg = "white"
  )
  
  ggsave(
    filename = file.path(
      folder,
      paste0(name, ".pdf")
    ),
    plot = p,
    width = w,
    height = h,
    bg = "white"
  )
  
}

section <- function(x) {
  
  cat(
    "\n",
    paste(rep("=", 65), collapse = ""),
    "\n",
    x,
    "\n",
    paste(rep("=", 65), collapse = ""),
    "\n",
    sep = ""
  )
  
}

# Power-law equation for plots

equation_label <- function(
    k,
    alpha,
    condition = NULL
) {
  
  if (is.null(condition)) {
    
    sprintf(
      "y == %.2f * x^{%.2f}",
      k,
      alpha
    )
    
  } else {
    
    sprintf(
      "'%s:' ~~ y == %.2f * x^{%.2f}",
      condition,
      k,
      alpha
    )
    
  }
  
}

# Logarithmic equation for plots

log_equation_label <- function(
    beta0,
    alpha,
    condition = NULL
) {
  
  if (is.null(condition)) {
    
    sprintf(
      "log[10](y) == %.2f + (%.2f)*log[10](x)",
      beta0,
      alpha
    )
    
  } else {
    
    sprintf(
      "'%s:' ~~ log[10](y) == %.2f + (%.2f)*log[10](x)",
      condition,
      beta0,
      alpha
    )
    
  }
  
}

# Safe filenames

safe_name <- function(x) {
  
  gsub(
    "[^A-Za-z0-9_-]",
    "_",
    as.character(x)
  )
  
}


# ============================================================
# 03. GRAPHICAL CONFIGURATION
# ============================================================

condition_levels <- c(
  "Controlled environment",
  "Unknown environment"
)

colours <- c(
  "Controlled environment" = "#2166AC",
  "Unknown environment" = "#20B26B"
)

base_theme <- theme_bw(base_size = 14) +
  
  theme(
    
    panel.grid.major = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.border = element_rect(
      colour = "black",
      linewidth = 0.7
    ),
    
    axis.title = element_text(
      size = 14,
      colour = "black"
    ),
    
    axis.text = element_text(
      size = 12,
      colour = "black"
    ),
    
    legend.position = "top",
    
    legend.title = element_blank(),
    
    legend.text = element_text(
      size = 12
    ),
    
    strip.background = element_rect(
      fill = "grey95",
      colour = "black"
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 12
    ),
    
    plot.title = element_text(
      face = "bold",
      hjust = 0.5
    ),
    
    plot.subtitle = element_text(
      hjust = 0.5,
      size = 11
    ),
    
    plot.caption = element_text(
      size = 9,
      colour = "grey35"
    )
    
  )


# ============================================================
# 04. IMPORT AND VALIDATE DATA
# ============================================================

section("04. DATA IMPORT AND VALIDATION")

raw <- read_csv(
  input,
  show_col_types = FALSE
)

required_columns <- c(
  "subject",
  "trial",
  "target_distance",
  "perc_distance",
  "condition"
)

stopifnot(
  all(required_columns %in% names(raw))
)

stopifnot(
  all(raw$condition %in% condition_levels),
  all(raw$target_distance %in% 1:6),
  !anyNA(raw$subject),
  !anyNA(raw$trial)
)

raw <- raw %>%
  
  mutate(
    
    row_id = row_number(),
    
    condition = factor(
      condition,
      levels = condition_levels
    ),
    
    id = interaction(
      condition,
      subject,
      drop = TRUE,
      sep = "_"
    )
    
  )

stopifnot(
  !anyDuplicated(raw[c("id", "trial")])
)

design_check <- raw %>%
  
  count(
    condition,
    id,
    subject,
    target_distance,
    name = "n_trials"
  )

save_table(
  design_check,
  "design_check",
  dat
)

original_summary <- raw %>%
  
  group_by(condition) %>%
  
  summarise(
    
    participants = n_distinct(id),
    
    trials = n(),
    
    distances = n_distinct(target_distance),
    
    .groups = "drop"
    
  )

print(original_summary)

save_table(
  original_summary,
  "original_sample"
)

if (any(design_check$n_trials != 5)) {
  
  warning(
    "Some participant-distance cells do not contain five trials."
  )
  
}


# ============================================================
# 05. DATA SCREENING
#
# FINAL METHOD B
#
# Exclusion criteria:
# 1. Missing or non-finite responses
# 2. Non-positive responses
# 3. Responses greater than 1e6 m
#
# No MAD-based exclusions.
# No participant-level exclusions.
# ============================================================

section("05. DATA SCREENING - METHOD B")

upper_limit <- 1e6

audit <- raw %>%
  
  mutate(
    
    status = case_when(
      
      !is.finite(perc_distance) ~
        "Missing or non-finite",
      
      perc_distance <= 0 ~
        "Non-positive response",
      
      perc_distance > upper_limit ~
        "Extreme numerical response",
      
      TRUE ~
        "Retained"
      
    )
    
  )

excluded <- audit %>%
  
  filter(status != "Retained")

clean <- audit %>%
  
  filter(status == "Retained")

exclusion_counts <- audit %>%
  
  count(
    condition,
    status,
    name = "n"
  ) %>%
  
  group_by(condition) %>%
  
  mutate(
    percentage = 100 * n / sum(n)
  ) %>%
  
  ungroup()

sample_summary <- audit %>%
  
  group_by(condition) %>%
  
  summarise(
    
    participants_original =
      n_distinct(id),
    
    participants_retained =
      n_distinct(id[status == "Retained"]),
    
    trials_original = n(),
    
    trials_excluded =
      sum(status != "Retained"),
    
    trials_retained =
      sum(status == "Retained"),
    
    percentage_excluded =
      100 * trials_excluded / trials_original,
    
    percentage_retained =
      100 * trials_retained / trials_original,
    
    .groups = "drop"
    
  )

print(exclusion_counts)
print(sample_summary)

cat(
  "\nOriginal observations:", nrow(raw),
  "\nExcluded observations:", nrow(excluded),
  "\nRetained observations:", nrow(clean),
  "\nRetained participants:", n_distinct(clean$id),
  "\n"
)

save_table(
  audit,
  "trial_audit",
  dat
)

save_table(
  excluded,
  "excluded_trials",
  dat
)

save_table(
  exclusion_counts,
  "exclusion_counts"
)

save_table(
  sample_summary,
  "final_sample"
)

capture.output(
  
  print(original_summary),
  
  print(exclusion_counts),
  
  print(sample_summary),
  
  print(excluded, n = Inf),
  
  file = file.path(
    stat,
    "00_data_screening.txt"
  )
  
)

# Expected results:
# Original observations = 3240
# Excluded observations = 17
# Retained observations = 3223
# Retained participants = 108

if (
  nrow(raw) != 3240 ||
  nrow(clean) != 3223 ||
  n_distinct(clean$id) != 108
) {
  
  warning(
    "Sample differs from the previously verified dataset."
  )
  
}


# ============================================================
# 06. LOGARITHMIC TRANSFORMATION
# ============================================================

section("06. LOGARITHMIC TRANSFORMATION")

clean <- clean %>%
  
  mutate(
    
    log_d = log10(target_distance),
    
    log_p = log10(perc_distance)
    
  )

stopifnot(
  
  all(is.finite(clean$log_d)),
  
  all(is.finite(clean$log_p))
  
)

save_table(
  clean,
  "clean_trials",
  dat
)


# ============================================================
# 07. PARTICIPANT-DISTANCE GEOMETRIC MEANS
#
# Each participant-distance cell receives equal weight
# in the main LMEM.
# ============================================================

section("07. PARTICIPANT-DISTANCE GEOMETRIC MEANS")

make_cells <- function(d) {
  
  d %>%
    
    group_by(
      
      id,
      subject,
      condition,
      target_distance,
      log_d
      
    ) %>%
    
    summarise(
      
      n_trials = n(),
      
      log_p = mean(log_p),
      
      .groups = "drop"
      
    ) %>%
    
    mutate(
      
      geo_p = 10^log_p
      
    )
  
}

cells <- make_cells(clean)

save_table(
  cells,
  "clean_cells",
  dat
)

coverage <- cells %>%
  
  group_by(
    id,
    subject,
    condition
  ) %>%
  
  summarise(
    
    n_distances = n_distinct(target_distance),
    
    n_trials = sum(n_trials),
    
    .groups = "drop"
    
  )

save_table(
  coverage,
  "participant_coverage"
)

cat(
  "\nParticipant-distance cells:",
  nrow(cells),
  "\n"
)

print(
  
  coverage %>%
    
    count(
      condition,
      n_distances
    )
  
)


# ============================================================
# 08. POPULATION DESCRIPTIVE STATISTICS
#
# Geometric means and pointwise 95% confidence intervals.
# Calculated across participant-level log means.
# ============================================================

section("08. DESCRIPTIVE STATISTICS")

desc <- cells %>%
  
  group_by(
    condition,
    target_distance
  ) %>%
  
  summarise(
    
    n = n(),
    
    mean_log = mean(log_p),
    
    sd_log = sd(log_p),
    
    se_log = sd_log / sqrt(n),
    
    t_critical = qt(
      0.975,
      df = n - 1
    ),
    
    geo = 10^mean_log,
    
    lower = 10^(
      mean_log - t_critical * se_log
    ),
    
    upper = 10^(
      mean_log + t_critical * se_log
    ),
    
    .groups = "drop"
    
  )

print(desc)

save_table(
  desc,
  "population_descriptive"
)


# ============================================================
# 09. LINEAR MIXED-EFFECTS MODEL
#
# Power law:
#
# y = k * x^alpha
#
# Logarithmic form:
#
# log10(y) = beta0 + alpha * log10(x)
#
# Fixed effects:
# Distance, Condition, Distance x Condition
#
# Random effects:
# Participant-specific intercept and slope
# ============================================================

section("09. LINEAR MIXED-EFFECTS MODEL")

fit_lmem <- function(d, reml = TRUE) {
  
  lmerTest::lmer(
    
    log_p ~ log_d * condition +
      (1 + log_d | id),
    
    data = d,
    
    REML = reml,
    
    control = lmerControl(
      
      optimizer = "bobyqa",
      
      optCtrl = list(
        maxfun = 200000
      )
      
    )
    
  )
  
}

model <- fit_lmem(cells)

print(summary(model))

saveRDS(
  model,
  file.path(stat, "LMEM_PAD.rds")
)


# ============================================================
# 10. COMPLETE MODEL STATISTICS
# ============================================================

section("10. COMPLETE MODEL STATISTICS")

model_summary <- summary(model)

fixed_effects <- as.data.frame(
  
  coef(model_summary)
  
) %>%
  
  rownames_to_column("term")

fixed_ci <- as.data.frame(
  
  confint(
    
    model,
    
    parm = "beta_",
    
    method = "Wald"
    
  )
  
) %>%
  
  rownames_to_column("term")

names(fixed_ci)[2:3] <- c(
  "lower_95",
  "upper_95"
)

fixed_effects <- fixed_effects %>%
  
  left_join(
    fixed_ci,
    by = "term"
  )

random_effects <- as.data.frame(
  
  VarCorr(model)
  
)

model_r2 <- performance::r2_nakagawa(
  model
)

model_fit <- data.frame(
  
  n_observations = nobs(model),
  
  n_participants = n_distinct(cells$id),
  
  AIC = AIC(model),
  
  BIC = BIC(model),
  
  logLik = as.numeric(logLik(model)),
  
  residual_SD = sigma(model),
  
  R2_marginal =
    as.numeric(model_r2$R2_marginal),
  
  R2_conditional =
    as.numeric(model_r2$R2_conditional),
  
  singular = isSingular(
    model,
    tol = 1e-4
  )
  
)

print(fixed_effects)
print(random_effects)
print(model_r2)
print(model_fit)

save_table(
  fixed_effects,
  "LMEM_fixed_effects"
)

save_table(
  random_effects,
  "LMEM_random_effects"
)

save_table(
  model_fit,
  "LMEM_fit_statistics"
)

if (isSingular(model, tol = 1e-4)) {
  
  warning(
    "The main LMEM is singular. Review random effects."
  )
  
}


# ============================================================
# 11. TYPE III ANOVA
#
# Satterthwaite approximation
# ============================================================

section("11. TYPE III ANOVA")

anova_model <- anova(
  
  model,
  
  type = 3,
  
  ddf = "Satterthwaite"
  
)

anova_table <- as.data.frame(
  
  anova_model
  
) %>%
  
  rownames_to_column("effect") %>%
  
  mutate(
    
    partial_eta_squared =
      
      (`F value` * NumDF) /
      
      (`F value` * NumDF + DenDF)
    
  )

print(anova_table)

save_table(
  anova_table,
  "LMEM_ANOVA_type_III"
)


# ============================================================
# 12. POPULATION POWER-LAW EXPONENTS
# ============================================================

section("12. POPULATION POWER-LAW EXPONENTS")

slopes <- emtrends(
  
  model,
  
  specs = ~ condition,
  
  var = "log_d",
  
  lmer.df = "satterthwaite"
  
)

exponents <- as.data.frame(
  
  summary(
    
    slopes,
    
    infer = c(TRUE, FALSE),
    
    level = 0.95
    
  )
  
) %>%
  
  rename(
    alpha = log_d.trend
  )

print(exponents)

save_table(
  exponents,
  "population_exponents"
)


# ============================================================
# 13. COMPARISON OF EXPONENTS BETWEEN CONDITIONS
# ============================================================

section("13. EXPONENT CONTRAST")

exponent_contrast <- as.data.frame(
  
  summary(
    
    pairs(
      slopes,
      adjust = "none"
    ),
    
    infer = c(TRUE, TRUE),
    
    level = 0.95
    
  )
  
)

print(exponent_contrast)

save_table(
  exponent_contrast,
  "exponent_contrast"
)


# ============================================================
# 14. EXPONENTS VS VERIDICAL PERCEPTION
#
# H0: alpha = 1
# ============================================================

section("14. EXPONENTS VS ONE")

exponents_vs_one <- as.data.frame(
  
  test(
    
    slopes,
    
    null = 1,
    
    adjust = "none"
    
  )
  
) %>%
  
  mutate(
    
    p_holm = p.adjust(
      
      p.value,
      
      method = "holm"
      
    )
    
  )

print(exponents_vs_one)

save_table(
  exponents_vs_one,
  "exponents_vs_one"
)


# ============================================================
# 15. POPULATION INTERCEPTS
#
# beta0 = logarithmic intercept
# k = 10^beta0
# ============================================================

section("15. POPULATION INTERCEPTS")

intercepts_emm <- emmeans(
  
  model,
  
  specs = ~ condition,
  
  at = list(log_d = 0),
  
  lmer.df = "satterthwaite"
  
)

intercepts <- as.data.frame(
  
  summary(
    
    intercepts_emm,
    
    infer = c(TRUE, FALSE),
    
    level = 0.95
    
  )
  
) %>%
  
  rename(
    
    beta0 = emmean
    
  ) %>%
  
  mutate(
    
    k = 10^beta0,
    
    k_lower = 10^lower.CL,
    
    k_upper = 10^upper.CL
    
  )

print(intercepts)

save_table(
  intercepts,
  "population_intercepts"
)


# ============================================================
# 16. COMPARISON OF INTERCEPTS BETWEEN CONDITIONS
# ============================================================

section("16. INTERCEPT CONTRAST")

intercept_contrast <- as.data.frame(
  
  summary(
    
    pairs(
      
      intercepts_emm,
      
      adjust = "none"
      
    ),
    
    infer = c(TRUE, TRUE),
    
    level = 0.95
    
  )
  
) %>%
  
  mutate(
    
    ratio_k = 10^estimate,
    
    ratio_lower = 10^lower.CL,
    
    ratio_upper = 10^upper.CL
    
  )

print(intercept_contrast)

save_table(
  intercept_contrast,
  "intercept_contrast"
)


# ============================================================
# 17. INTERCEPTS VS VERIDICAL PERCEPTION
#
# H0: beta0 = 0
# Equivalent to k = 1
# ============================================================

section("17. INTERCEPTS VS ZERO")

intercepts_vs_zero <- as.data.frame(
  
  test(
    
    intercepts_emm,
    
    null = 0,
    
    adjust = "none"
    
  )
  
) %>%
  
  mutate(
    
    p_holm = p.adjust(
      
      p.value,
      
      method = "holm"
      
    )
    
  )

print(intercepts_vs_zero)

save_table(
  intercepts_vs_zero,
  "intercepts_vs_zero"
)


# ============================================================
# 18. JOINT TEST OF VERIDICAL POWER LAW
#
# H0: beta0 = 0 AND alpha = 1
#
# Joint Wald test with Satterthwaite approximation.
# ============================================================

section("18. JOINT TEST OF VERIDICAL POWER LAW")

joint_grid <- emmeans(
  
  model,
  
  ~ log_d | condition,
  
  at = list(
    log_d = c(0, 1)
  ),
  
  lmer.df = "satterthwaite"
  
)

joint_contrasts <- contrast(
  
  joint_grid,
  
  method = list(
    
    intercept = c(1, 0),
    
    exponent = c(-1, 1)
    
  ),
  
  by = "condition"
  
)

joint_results <- as.data.frame(
  
  test(
    
    joint_contrasts,
    
    null = c(0, 1),
    
    joint = TRUE,
    
    by = "condition"
    
  )
  
) %>%
  
  mutate(
    
    p_holm = p.adjust(
      
      p.value,
      
      method = "holm"
      
    )
    
  )

print(joint_results)

save_table(
  joint_results,
  "joint_veridical_power_law"
)


# ============================================================
# 19. POPULATION POWER-LAW PARAMETERS
# ============================================================

section("19. POPULATION POWER-LAW PARAMETERS")

population_parameters <- exponents %>%
  
  select(
    
    condition,
    
    alpha,
    
    alpha_SE = SE,
    
    alpha_df = df,
    
    alpha_lower = lower.CL,
    
    alpha_upper = upper.CL
    
  ) %>%
  
  left_join(
    
    intercepts %>%
      
      select(
        
        condition,
        
        beta0,
        
        beta0_SE = SE,
        
        beta0_df = df,
        
        beta0_lower = lower.CL,
        
        beta0_upper = upper.CL,
        
        k,
        
        k_lower,
        
        k_upper
        
      ),
    
    by = "condition"
    
  ) %>%
  
  mutate(
    
    equation = sprintf(
      
      "y = %.3f * x^%.3f",
      
      k,
      
      alpha
      
    ),
    
    equation_plot = equation_label(
      
      k,
      
      alpha,
      
      condition
      
    ),
    
    equation_short = equation_label(
      
      k,
      
      alpha
      
    ),
    
    log_equation = log_equation_label(
      
      beta0,
      
      alpha,
      
      condition
      
    )
    
  )

print(as_tibble(population_parameters), width = Inf)

save_table(
  
  population_parameters,
  
  "population_power_law_parameters"
  
)


# ============================================================
# 20. ESTIMATED DISTANCE AT EACH SIMULATED DISTANCE
# ============================================================

section("20. ESTIMATED DISTANCE AT EACH DISTANCE")

emm_distances <- emmeans(
  
  model,
  
  ~ condition | log_d,
  
  at = list(
    
    log_d = log10(1:6)
    
  ),
  
  lmer.df = "satterthwaite"
  
)

estimated_distances <- as.data.frame(
  
  summary(
    
    emm_distances,
    
    infer = c(TRUE, FALSE),
    
    level = 0.95
    
  )
  
) %>%
  
  mutate(
    
    target_distance = round(
      
      10^log_d,
      
      8
      
    ),
    
    predicted_distance = 10^emmean,
    
    lower = 10^lower.CL,
    
    upper = 10^upper.CL
    
  )

print(estimated_distances)

save_table(
  
  estimated_distances,
  
  "estimated_distances"
  
)


# ============================================================
# 21. CONDITION CONTRASTS AT EACH DISTANCE
#
# Holm correction across six comparisons.
# ============================================================

section("21. CONDITION CONTRASTS BY DISTANCE")

distance_contrasts <- as.data.frame(
  
  summary(
    
    pairs(
      
      emm_distances,
      
      adjust = "none"
      
    ),
    
    infer = c(TRUE, TRUE),
    
    level = 0.95
    
  )
  
) %>%
  
  mutate(
    
    target_distance = round(
      
      10^log_d,
      
      8
      
    ),
    
    distance_ratio = 10^estimate,
    
    ratio_lower = 10^lower.CL,
    
    ratio_upper = 10^upper.CL,
    
    p_holm = p.adjust(
      
      p.value,
      
      method = "holm"
      
    )
    
  )

print(distance_contrasts)

save_table(
  
  distance_contrasts,
  
  "condition_contrasts_by_distance"
  
)


# ============================================================
# 22. PREDICTED POPULATION CURVES
#
# Pointwise 95% confidence intervals for fixed effects.
# ============================================================

section("22. POPULATION MODEL PREDICTIONS")

distance_grid <- seq(
  
  1,
  
  6,
  
  length.out = 200
  
)

pred <- as.data.frame(
  
  confint(
    
    emmeans(
      
      model,
      
      ~ condition * log_d,
      
      at = list(
        
        log_d = log10(distance_grid)
        
      ),
      
      lmer.df = "satterthwaite"
      
    ),
    
    level = 0.95
    
  )
  
) %>%
  
  mutate(
    
    distance = 10^log_d,
    
    perceived = 10^emmean,
    
    lower = 10^lower.CL,
    
    upper = 10^upper.CL
    
  )

save_table(
  
  pred,
  
  "population_model_predictions"
  
)


# ============================================================
# 23. INDIVIDUAL POWER-LAW PARAMETERS FROM LMEM
#
# Conditional coefficients:
# Fixed effects + participant-specific random effects.
#
# No independent lm() regressions.
# ============================================================

section("23. INDIVIDUAL LMEM PARAMETERS")

individual_reference <- cells %>%
  
  distinct(
    
    id,
    
    subject,
    
    condition
    
  )

newdata_0 <- individual_reference %>%
  
  mutate(log_d = 0)

newdata_1 <- individual_reference %>%
  
  mutate(log_d = 1)

individual_parameters <- individual_reference %>%
  
  mutate(
    
    beta0 = as.numeric(
      
      predict(
        
        model,
        
        newdata = newdata_0,
        
        re.form = NULL,
        
        allow.new.levels = FALSE
        
      )
      
    ),
    
    alpha = as.numeric(
      
      predict(
        
        model,
        
        newdata = newdata_1,
        
        re.form = NULL,
        
        allow.new.levels = FALSE
        
      )
      
    ) - beta0,
    
    k = 10^beta0,
    
    equation = sprintf(
      
      "y = %.3f * x^%.3f",
      
      k,
      
      alpha
      
    ),
    
    equation_plot = equation_label(
      
      k,
      
      alpha
      
    )
    
  )

print(individual_parameters)

save_table(
  
  individual_parameters,
  
  "individual_LMEM_parameters"
  
)

save_table(
  
  as.data.frame(coef(model)$id) %>%
    
    rownames_to_column("id"),
  
  "individual_conditional_coefficients"
  
)

save_table(
  
  as.data.frame(ranef(model)$id) %>%
    
    rownames_to_column("id"),
  
  "individual_random_effects"
  
)


# ============================================================
# 24. INDIVIDUAL LMEM CURVES
# ============================================================

section("24. INDIVIDUAL LMEM CURVES")

individual_predictions <- individual_parameters %>%
  
  crossing(
    
    distance = distance_grid
    
  ) %>%
  
  mutate(
    
    log_d = log10(distance),
    
    predicted_log = beta0 + alpha * log_d,
    
    perceived = 10^predicted_log
    
  )

save_table(
  
  individual_predictions,
  
  "individual_LMEM_predictions"
  
)


# ============================================================
# 25. GRAPHICAL LABEL POSITIONS
# ============================================================

y_max <- max(
  
  pred$upper,
  
  desc$upper,
  
  6,
  
  na.rm = TRUE
  
)

population_labels <- population_parameters %>%
  
  mutate(
    
    label_x = 0.25,
    
    label_y = if_else(
      
      condition == "Controlled environment",
      
      y_max * 1.23,
      
      y_max * 1.10
      
    )
    
  )

log_ymax <- max(
  
  pred$upper.CL,
  
  log10(desc$upper),
  
  na.rm = TRUE
  
)

log_labels <- population_parameters %>%
  
  mutate(
    
    label_x = 0.015,
    
    label_y = log_ymax +
      
      if_else(
        
        condition == "Controlled environment",
        
        0.25,
        
        0.13
        
      )
    
  )


# ============================================================
# 26. GRAPH 01
#
# Population descriptive geometric means
# with LMEM equations.
# ============================================================

section("26. POPULATION DESCRIPTIVE FIGURE")

p_desc <- ggplot(
  
  desc,
  
  aes(
    
    x = target_distance,
    
    y = geo,
    
    colour = condition
    
  )
  
) +
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    colour = "grey40",
    
    linewidth = 0.7
    
  ) +
  
  geom_errorbar(
    
    aes(
      
      ymin = lower,
      
      ymax = upper
      
    ),
    
    width = 0.10,
    
    linewidth = 0.7,
    
    position = position_dodge(
      width = 0.12
    )
    
  ) +
  
  geom_line(
    
    linewidth = 0.8
    
  ) +
  
  geom_point(
    
    size = 3,
    
    position = position_dodge(
      width = 0.12
    )
    
  ) +
  
  geom_label(
    
    data = population_labels,
    
    aes(
      
      x = label_x,
      
      y = label_y,
      
      label = equation_plot,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    parse = TRUE,
    
    hjust = 0,
    
    size = 4.3,
    
    fill = "white",
    
    linewidth = 0.3,
    
    show.legend = FALSE
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_x_continuous(
    
    breaks = 1:6,
    
    limits = c(0, 6.3)
    
  ) +
  
  expand_limits(
    
    y = c(0, y_max * 1.35)
    
  ) +
  
  labs(
    
    x = "Simulated distance (m)",
    
    y = "Perceived distance (m)",
    
    title = "Auditory distance perception",
    
    subtitle = "Geometric means and 95% confidence intervals",
    
    caption = "Equations correspond to the population LMEM."
    
  ) +
  
  base_theme

print(p_desc)

save_plot(
  
  p_desc,
  
  "01_ADP_descriptive",
  
  w = 9,
  
  h = 7
  
)


# ============================================================
# 27. GRAPH 02
#
# MAIN POPULATION FIGURE
#
# Population LMEM power-law curves
# Equations: y = k * x^alpha
# Pointwise 95% confidence intervals
# ============================================================

section("27. POPULATION POWER-LAW FIGURE")

p_population <- ggplot(
  
  pred,
  
  aes(
    
    x = distance,
    
    y = perceived,
    
    colour = condition,
    
    fill = condition
    
  )
  
) +
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    colour = "grey40",
    
    linewidth = 0.8
    
  ) +
  
  geom_ribbon(
    
    aes(
      
      ymin = lower,
      
      ymax = upper
      
    ),
    
    alpha = 0.17,
    
    colour = NA
    
  ) +
  
  geom_line(
    
    linewidth = 1.3
    
  ) +
  
  geom_point(
    
    data = desc,
    
    aes(
      
      x = target_distance,
      
      y = geo,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    size = 3
    
  ) +
  
  geom_label(
    
    data = population_labels,
    
    aes(
      
      x = label_x,
      
      y = label_y,
      
      label = equation_plot,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    parse = TRUE,
    
    hjust = 0,
    
    size = 4.5,
    
    fill = "white",
    
    linewidth = 0.3,
    
    label.padding = grid::unit(
      0.25,
      "lines"
    ),
    
    show.legend = FALSE
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_fill_manual(
    
    values = colours
    
  ) +
  
  scale_x_continuous(
    
    breaks = 1:6,
    
    limits = c(0, 6.3)
    
  ) +
  
  expand_limits(
    
    y = c(0, y_max * 1.35)
    
  ) +
  
  labs(
    
    x = "Simulated distance (m)",
    
    y = "Perceived distance (m)",
    
    title = "Auditory distance perception",
    
    subtitle = "Population power-law functions (LMEM)",
    
    caption = paste(
      
      "Points: observed geometric means.",
      
      "Shaded areas: pointwise 95% confidence intervals."
      
    )
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

print(p_population)

save_plot(
  
  p_population,
  
  "02_ADP_population_LMEM",
  
  w = 9,
  
  h = 7
  
)


# ============================================================
# 28. GRAPH 03
#
# Population curves in logarithmic coordinates
# ============================================================

section("28. LOG-LOG POPULATION FIGURE")

p_log <- ggplot(
  
  pred,
  
  aes(
    
    x = log_d,
    
    y = emmean,
    
    colour = condition,
    
    fill = condition
    
  )
  
) +
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    colour = "grey40"
    
  ) +
  
  geom_ribbon(
    
    aes(
      
      ymin = lower.CL,
      
      ymax = upper.CL
      
    ),
    
    alpha = 0.17,
    
    colour = NA
    
  ) +
  
  geom_line(
    
    linewidth = 1.3
    
  ) +
  
  geom_point(
    
    data = desc,
    
    aes(
      
      x = log10(target_distance),
      
      y = mean_log,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    size = 3
    
  ) +
  
  geom_label(
    
    data = log_labels,
    
    aes(
      
      x = label_x,
      
      y = label_y,
      
      label = log_equation,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    parse = TRUE,
    
    hjust = 0,
    
    size = 3.9,
    
    fill = "white",
    
    linewidth = 0.3,
    
    show.legend = FALSE
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_fill_manual(
    
    values = colours
    
  ) +
  
  scale_x_continuous(
    
    breaks = log10(1:6),
    
    labels = round(log10(1:6), 2)
    
  ) +
  
  expand_limits(
    
    y = log_ymax + 0.35
    
  ) +
  
  labs(
    
    x = expression(
      log[10] * " simulated distance (m)"
    ),
    
    y = expression(
      log[10] * " perceived distance (m)"
    ),
    
    title = "Auditory distance perception",
    
    subtitle = "Log-log linear mixed-effects model"
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

print(p_log)

save_plot(
  
  p_log,
  
  "03_ADP_population_loglog",
  
  w = 10,
  
  h = 7
  
)


# ============================================================
# 29. GRAPH 04
#
# Individual and population LMEM curves
# Separate panels for both environments
# ============================================================

section("29. INDIVIDUAL AND POPULATION CURVES")

p_individual <- ggplot() +
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    colour = "grey40",
    
    linewidth = 0.7
    
  ) +
  
  geom_line(
    
    data = individual_predictions,
    
    aes(
      
      x = distance,
      
      y = perceived,
      
      group = id,
      
      colour = condition
      
    ),
    
    linewidth = 0.45,
    
    alpha = 0.25
    
  ) +
  
  geom_ribbon(
    
    data = pred,
    
    aes(
      
      x = distance,
      
      ymin = lower,
      
      ymax = upper,
      
      fill = condition
      
    ),
    
    alpha = 0.18,
    
    colour = NA
    
  ) +
  
  geom_line(
    
    data = pred,
    
    aes(
      
      x = distance,
      
      y = perceived,
      
      colour = condition
      
    ),
    
    linewidth = 1.6
    
  ) +
  
  geom_point(
    
    data = desc,
    
    aes(
      
      x = target_distance,
      
      y = geo,
      
      colour = condition
      
    ),
    
    size = 2.8
    
  ) +
  
  geom_label(
    
    data = population_parameters,
    
    aes(
      
      x = -Inf,
      
      y = Inf,
      
      label = equation_short,
      
      colour = condition
      
    ),
    
    parse = TRUE,
    
    hjust = -0.08,
    
    vjust = 1.3,
    
    size = 5,
    
    fill = "white",
    
    linewidth = 0.3,
    
    show.legend = FALSE
    
  ) +
  
  facet_wrap(
    
    ~ condition,
    
    nrow = 1,
    
    scales = "fixed"
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_fill_manual(
    
    values = colours
    
  ) +
  
  scale_x_continuous(
    
    breaks = 1:6
    
  ) +
  
  expand_limits(
    
    x = 0,
    
    y = 0
    
  ) +
  
  labs(
    
    x = "Simulated distance (m)",
    
    y = "Perceived distance (m)",
    
    title = "Individual auditory distance perception functions",
    
    subtitle = paste(
      
      "Thin lines: individual LMEM estimates.",
      
      "Thick lines: population estimates."
      
    )
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

print(p_individual)

save_plot(
  
  p_individual,
  
  "04_ADP_individual_and_population",
  
  w = 12,
  
  h = 7
  
)


# ============================================================
# 30. GRAPH 05
#
# Individual and population curves
# on logarithmic axes.
# ============================================================

section("30. INDIVIDUAL CURVES - LOG AXES")

p_individual_log <- ggplot() +
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    colour = "grey40"
    
  ) +
  
  geom_line(
    
    data = individual_predictions,
    
    aes(
      
      x = log10(distance),
      
      y = log10(perceived),
      
      group = id,
      
      colour = condition
      
    ),
    
    alpha = 0.25,
    
    linewidth = 0.5
    
  ) +
  
  geom_ribbon(
    
    data = pred,
    
    aes(
      
      x = log_d,
      
      ymin = lower.CL,
      
      ymax = upper.CL,
      
      fill = condition
      
    ),
    
    alpha = 0.18,
    
    colour = NA
    
  ) +
  
  geom_line(
    
    data = pred,
    
    aes(
      
      x = log_d,
      
      y = emmean,
      
      colour = condition
      
    ),
    
    linewidth = 1.5
    
  ) +
  
  geom_point(
    
    data = desc,
    
    aes(
      
      x = log10(target_distance),
      
      y = mean_log,
      
      colour = condition
      
    ),
    
    size = 2.8
    
  ) +
  
  geom_label(
    
    data = population_parameters,
    
    aes(
      
      x = -Inf,
      
      y = Inf,
      
      label = equation_short,
      
      colour = condition
      
    ),
    
    parse = TRUE,
    
    hjust = -0.08,
    
    vjust = 1.3,
    
    size = 5,
    
    fill = "white",
    
    linewidth = 0.3,
    
    show.legend = FALSE
    
  ) +
  
  facet_wrap(
    
    ~ condition,
    
    nrow = 1
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_fill_manual(
    
    values = colours
    
  ) +
  
  scale_x_continuous(
    
    breaks = log10(1:6),
    
    labels = 1:6
    
  ) +
  
  scale_y_continuous(
    
    labels = function(x) {
      
      format(
        
        signif(10^x, 3),
        
        scientific = FALSE,
        
        trim = TRUE
        
      )
      
    }
    
  ) +
  
  labs(
    
    x = "Simulated distance (m; log scale)",
    
    y = "Perceived distance (m; log scale)",
    
    title = "Individual auditory distance perception functions",
    
    subtitle = "Individual and population LMEM estimates"
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

print(p_individual_log)

save_plot(
  
  p_individual_log,
  
  "05_ADP_individual_and_population_log",
  
  w = 12,
  
  h = 7
  
)


# ============================================================
# 31. GRAPH 06
#
# Separate population panels
# ============================================================

section("31. SEPARATE POPULATION PANELS")

p_population_facets <- ggplot(
  
  pred,
  
  aes(
    
    x = distance,
    
    y = perceived,
    
    colour = condition,
    
    fill = condition
    
  )
  
) +
  
  geom_abline(
    
    slope = 1,
    
    intercept = 0,
    
    linetype = "dashed",
    
    colour = "grey40"
    
  ) +
  
  geom_ribbon(
    
    aes(
      
      ymin = lower,
      
      ymax = upper
      
    ),
    
    alpha = 0.18,
    
    colour = NA
    
  ) +
  
  geom_line(
    
    linewidth = 1.3
    
  ) +
  
  geom_point(
    
    data = desc,
    
    aes(
      
      x = target_distance,
      
      y = geo,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    size = 3
    
  ) +
  
  geom_errorbar(
    
    data = desc,
    
    aes(
      
      x = target_distance,
      
      ymin = lower,
      
      ymax = upper,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    width = 0.1
    
  ) +
  
  geom_label(
    
    data = population_parameters,
    
    aes(
      
      x = -Inf,
      
      y = Inf,
      
      label = equation_short,
      
      colour = condition
      
    ),
    
    inherit.aes = FALSE,
    
    parse = TRUE,
    
    hjust = -0.08,
    
    vjust = 1.3,
    
    size = 5,
    
    fill = "white",
    
    linewidth = 0.3,
    
    show.legend = FALSE
    
  ) +
  
  facet_wrap(
    
    ~ condition,
    
    nrow = 1
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_fill_manual(
    
    values = colours
    
  ) +
  
  scale_x_continuous(
    
    breaks = 1:6
    
  ) +
  
  expand_limits(
    
    x = 0,
    
    y = c(0, y_max * 1.2)
    
  ) +
  
  labs(
    
    x = "Simulated distance (m)",
    
    y = "Perceived distance (m)",
    
    title = "Population auditory distance perception functions",
    
    caption = paste(
      
      "Error bars: descriptive 95% confidence intervals.",
      
      "Shaded areas: LMEM 95% confidence intervals."
      
    )
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

print(p_population_facets)

save_plot(
  
  p_population_facets,
  
  "06_ADP_population_facets",
  
  w = 12,
  
  h = 7
  
)


# ============================================================
# 32. INDIVIDUAL PARTICIPANT FIGURES
#
# Raw responses
# Participant-distance geometric means
# Conditional LMEM curve
# Individual equation: y = k * x^alpha
# ============================================================

section("32. INDIVIDUAL PARTICIPANT FIGURES")

participant_ids <- unique(
  
  as.character(cells$id)
  
)

for (current_id in participant_ids) {
  
  d_trials <- clean %>%
    
    filter(
      
      as.character(id) == current_id
      
    )
  
  d_cells <- cells %>%
    
    filter(
      
      as.character(id) == current_id
      
    )
  
  d_pred <- individual_predictions %>%
    
    filter(
      
      as.character(id) == current_id
      
    )
  
  d_parameters <- individual_parameters %>%
    
    filter(
      
      as.character(id) == current_id
      
    )
  
  current_condition <- as.character(
    
    d_parameters$condition[1]
    
  )
  
  current_subject <- d_parameters$subject[1]
  
  current_colour <- unname(
    
    colours[current_condition]
    
  )
  
  individual_ymax <- max(
    
    d_trials$perc_distance,
    
    d_pred$perceived,
    
    6,
    
    na.rm = TRUE
    
  )
  
  p <- ggplot() +
    
    geom_abline(
      
      slope = 1,
      
      intercept = 0,
      
      linetype = "dashed",
      
      colour = "grey40"
      
    ) +
    
    geom_point(
      
      data = d_trials,
      
      aes(
        
        x = target_distance,
        
        y = perc_distance
        
      ),
      
      colour = current_colour,
      
      alpha = 0.3,
      
      size = 2,
      
      position = position_jitter(
        
        width = 0.045,
        
        height = 0,
        
        seed = 123
        
      )
      
    ) +
    
    geom_point(
      
      data = d_cells,
      
      aes(
        
        x = target_distance,
        
        y = geo_p
        
      ),
      
      colour = current_colour,
      
      size = 3.5,
      
      shape = 18
      
    ) +
    
    geom_line(
      
      data = d_pred,
      
      aes(
        
        x = distance,
        
        y = perceived
        
      ),
      
      colour = current_colour,
      
      linewidth = 1.3
      
    ) +
    
    annotate(
      
      "label",
      
      x = 0.25,
      
      y = individual_ymax * 1.10,
      
      label = d_parameters$equation_plot[1],
      
      parse = TRUE,
      
      colour = current_colour,
      
      fill = "white",
      
      hjust = 0,
      
      size = 5.5
      
    ) +
    
    scale_x_continuous(
      
      breaks = 1:6,
      
      limits = c(0, 6.3)
      
    ) +
    
    expand_limits(
      
      y = c(
        
        0,
        
        individual_ymax * 1.20
        
      )
      
    ) +
    
    labs(
      
      x = "Simulated distance (m)",
      
      y = "Perceived distance (m)",
      
      title = paste(
        
        "Participant",
        
        current_subject
        
      ),
      
      subtitle = current_condition,
      
      caption = paste(
        
        "Circles: individual responses.",
        
        "Diamonds: geometric means.",
        
        "Solid line: conditional LMEM estimate."
        
      )
      
    ) +
    
    base_theme
  
  file_name <- paste0(
    
    safe_name(current_condition),
    
    "_Participant_",
    
    safe_name(current_subject)
    
  )
  
  save_plot(
    
    p,
    
    file_name,
    
    w = 7,
    
    h = 6,
    
    folder = fig_ind
    
  )
  
  # Additional individual figure on logarithmic axes
  
  p_ind_log <- ggplot() +
    
    geom_abline(
      
      slope = 1,
      
      intercept = 0,
      
      linetype = "dashed",
      
      colour = "grey40"
      
    ) +
    
    geom_point(
      
      data = d_trials,
      
      aes(
        
        x = log_d,
        
        y = log_p
        
      ),
      
      colour = current_colour,
      
      alpha = 0.3,
      
      size = 2
      
    ) +
    
    geom_point(
      
      data = d_cells,
      
      aes(
        
        x = log_d,
        
        y = log_p
        
      ),
      
      colour = current_colour,
      
      size = 3.5,
      
      shape = 18
      
    ) +
    
    geom_line(
      
      data = d_pred,
      
      aes(
        
        x = log_d,
        
        y = predicted_log
        
      ),
      
      colour = current_colour,
      
      linewidth = 1.3
      
    ) +
    
    annotate(
      
      "label",
      
      x = -Inf,
      
      y = Inf,
      
      label = d_parameters$equation_plot[1],
      
      parse = TRUE,
      
      colour = current_colour,
      
      fill = "white",
      
      hjust = -0.1,
      
      vjust = 1.3,
      
      size = 5
      
    ) +
    
    scale_x_continuous(
      
      breaks = log10(1:6),
      
      labels = 1:6
      
    ) +
    
    scale_y_continuous(
      
      labels = function(x) {
        
        format(
          
          signif(10^x, 3),
          
          scientific = FALSE,
          
          trim = TRUE
          
        )
        
      }
      
    ) +
    
    labs(
      
      x = "Simulated distance (m; log scale)",
      
      y = "Perceived distance (m; log scale)",
      
      title = paste(
        
        "Participant",
        
        current_subject
        
      ),
      
      subtitle = current_condition
      
    ) +
    
    base_theme
  
  save_plot(
    
    p_ind_log,
    
    paste0(file_name, "_log"),
    
    w = 7,
    
    h = 6,
    
    folder = fig_ind
    
  )
  
}

cat(
  
  "\nParticipants with individual figures:",
  
  length(participant_ids),
  
  "\n"
  
)


# ============================================================
# 33. INDIVIDUAL PARTICIPANT PANELS
#
# Twelve participants per page.
# All curves estimated by LMEM.
# ============================================================

section("33. INDIVIDUAL PARTICIPANT PANELS")

for (current_condition in condition_levels) {
  
  condition_ids <- individual_parameters %>%
    
    filter(
      
      condition == current_condition
      
    ) %>%
    
    arrange(subject) %>%
    
    pull(id) %>%
    
    as.character()
  
  pages <- split(
    
    condition_ids,
    
    ceiling(
      
      seq_along(condition_ids) / 12
      
    )
    
  )
  
  current_colour <- unname(
    
    colours[current_condition]
    
  )
  
  for (page in seq_along(pages)) {
    
    ids_page <- pages[[page]]
    
    panel_trials <- clean %>%
      
      filter(
        
        as.character(id) %in% ids_page
        
      )
    
    panel_cells <- cells %>%
      
      filter(
        
        as.character(id) %in% ids_page
        
      )
    
    panel_pred <- individual_predictions %>%
      
      filter(
        
        as.character(id) %in% ids_page
        
      )
    
    panel_labels <- individual_parameters %>%
      
      filter(
        
        as.character(id) %in% ids_page
        
      )
    
    panel_plot <- ggplot() +
      
      geom_abline(
        
        slope = 1,
        
        intercept = 0,
        
        linetype = "dashed",
        
        colour = "grey50",
        
        linewidth = 0.4
        
      ) +
      
      geom_point(
        
        data = panel_trials,
        
        aes(
          
          x = target_distance,
          
          y = perc_distance
          
        ),
        
        colour = current_colour,
        
        alpha = 0.25,
        
        size = 1.3
        
      ) +
      
      geom_point(
        
        data = panel_cells,
        
        aes(
          
          x = target_distance,
          
          y = geo_p
          
        ),
        
        colour = current_colour,
        
        shape = 18,
        
        size = 2.3
        
      ) +
      
      geom_line(
        
        data = panel_pred,
        
        aes(
          
          x = distance,
          
          y = perceived
          
        ),
        
        colour = current_colour,
        
        linewidth = 0.9
        
      ) +
      
      geom_label(
        
        data = panel_labels,
        
        aes(
          
          x = -Inf,
          
          y = Inf,
          
          label = equation_plot
          
        ),
        
        parse = TRUE,
        
        hjust = -0.08,
        
        vjust = 1.3,
        
        size = 3.4,
        
        colour = current_colour,
        
        fill = "white",
        
        linewidth = 0.2
        
      ) +
      
      facet_wrap(
        
        ~ subject,
        
        ncol = 4,
        
        scales = "free_y",
        
        labeller = labeller(
          
          subject = function(x) {
            
            paste("Participant", x)
            
          }
          
        )
        
      ) +
      
      scale_x_continuous(
        
        breaks = 1:6
        
      ) +
      
      expand_limits(
        
        y = 0
        
      ) +
      
      labs(
        
        x = "Simulated distance (m)",
        
        y = "Perceived distance (m)",
        
        title = current_condition,
        
        subtitle = paste(
          
          "Individual LMEM functions - Page",
          
          page
          
        ),
        
        caption = "Participant-specific y-axis scales."
        
      ) +
      
      base_theme +
      
      theme(
        
        axis.text = element_text(size = 9),
        
        strip.text = element_text(size = 10)
        
      )
    
    save_plot(
      
      panel_plot,
      
      paste0(
        
        safe_name(current_condition),
        
        "_individual_panels_",
        
        page
        
      ),
      
      w = 14,
      
      h = 10,
      
      folder = fig_panels
      
    )
    
  }
  
}


# ============================================================
# 34. GRAPH 07
#
# Population exponent estimates and 95% CI
# ============================================================

section("34. POPULATION EXPONENT FIGURE")

p_exponents <- ggplot(
  
  population_parameters,
  
  aes(
    
    x = condition,
    
    y = alpha,
    
    colour = condition
    
  )
  
) +
  
  geom_hline(
    
    yintercept = 1,
    
    linetype = "dashed",
    
    colour = "grey40"
    
  ) +
  
  geom_errorbar(
    
    aes(
      
      ymin = alpha_lower,
      
      ymax = alpha_upper
      
    ),
    
    width = 0.10,
    
    linewidth = 1
    
  ) +
  
  geom_point(
    
    size = 4
    
  ) +
  
  geom_text(
    
    aes(
      
      label = sprintf(
        
        "%.3f",
        
        alpha
        
      )
      
    ),
    
    nudge_x = 0.12,
    
    size = 4.5,
    
    hjust = 0
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_x_discrete(
    
    expand = expansion(
      
      add = c(0.6, 0.9)
      
    )
    
  ) +
  
  labs(
    
    x = NULL,
    
    y = expression(
      
      "Power-law exponent (" * alpha * ")"
      
    ),
    
    title = "Population power-law exponents",
    
    subtitle = "LMEM estimates and 95% confidence intervals"
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

print(p_exponents)

save_plot(
  
  p_exponents,
  
  "07_population_exponents",
  
  w = 8,
  
  h = 6
  
)


# ============================================================
# 35. GRAPH 08
#
# Population scaling constants and 95% CI
# ============================================================

section("35. POPULATION SCALING CONSTANT FIGURE")

p_scaling <- ggplot(
  
  population_parameters,
  
  aes(
    
    x = condition,
    
    y = k,
    
    colour = condition
    
  )
  
) +
  
  geom_hline(
    
    yintercept = 1,
    
    linetype = "dashed",
    
    colour = "grey40"
    
  ) +
  
  geom_errorbar(
    
    aes(
      
      ymin = k_lower,
      
      ymax = k_upper
      
    ),
    
    width = 0.10,
    
    linewidth = 1
    
  ) +
  
  geom_point(
    
    size = 4
    
  ) +
  
  geom_text(
    
    aes(
      
      label = sprintf(
        
        "%.3f",
        
        k
        
      )
      
    ),
    
    nudge_x = 0.12,
    
    size = 4.5,
    
    hjust = 0
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  scale_x_discrete(
    
    expand = expansion(
      
      add = c(0.6, 0.9)
      
    )
    
  ) +
  
  labs(
    
    x = NULL,
    
    y = "Scaling constant (k)",
    
    title = "Population scaling constants",
    
    subtitle = "LMEM estimates and 95% confidence intervals"
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

print(p_scaling)

save_plot(
  
  p_scaling,
  
  "08_population_scaling_constants",
  
  w = 8,
  
  h = 6
  
)


# ============================================================
# 36. MODEL DIAGNOSTICS
# ============================================================

section("36. MODEL DIAGNOSTICS")

diagnostics <- cells %>%
  
  mutate(
    
    fitted_log = fitted(model),
    
    residual = resid(model),
    
    standardized_residual =
      
      residual / sigma(model)
    
  )

save_table(
  
  diagnostics,
  
  "LMEM_residuals"
  
)

p_residuals <- ggplot(
  
  diagnostics,
  
  aes(
    
    x = fitted_log,
    
    y = standardized_residual,
    
    colour = condition
    
  )
  
) +
  
  geom_hline(
    
    yintercept = 0,
    
    linetype = "dashed"
    
  ) +
  
  geom_point(
    
    alpha = 0.6,
    
    size = 2
    
  ) +
  
  geom_smooth(
    
    method = "loess",
    
    formula = y ~ x,
    
    se = FALSE
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  labs(
    
    x = "Fitted values (log10 m)",
    
    y = "Standardized conditional residuals",
    
    title = "Residuals versus fitted values"
    
  ) +
  
  base_theme

save_plot(
  
  p_residuals,
  
  "09_LMEM_residuals"
  
)

p_qq <- ggplot(
  
  diagnostics,
  
  aes(
    
    sample = standardized_residual
    
  )
  
) +
  
  stat_qq(
    
    size = 1.8,
    
    alpha = 0.6
    
  ) +
  
  stat_qq_line(
    
    colour = "red"
    
  ) +
  
  labs(
    
    x = "Theoretical quantiles",
    
    y = "Observed quantiles",
    
    title = "Normal Q-Q plot"
    
  ) +
  
  base_theme

save_plot(
  
  p_qq,
  
  "10_LMEM_QQplot"
  
)

p_residual_condition <- ggplot(
  
  diagnostics,
  
  aes(
    
    x = fitted_log,
    
    y = standardized_residual,
    
    colour = condition
    
  )
  
) +
  
  geom_hline(
    
    yintercept = 0,
    
    linetype = "dashed"
    
  ) +
  
  geom_point(
    
    alpha = 0.6
    
  ) +
  
  facet_wrap(
    
    ~ condition
    
  ) +
  
  scale_colour_manual(
    
    values = colours
    
  ) +
  
  labs(
    
    x = "Fitted values (log10 m)",
    
    y = "Standardized conditional residuals",
    
    title = "Residual diagnostics by condition"
    
  ) +
  
  base_theme +
  
  theme(
    
    legend.position = "none"
    
  )

save_plot(
  
  p_residual_condition,
  
  "11_LMEM_residuals_by_condition",
  
  w = 10,
  
  h = 5
  
)

random_diagnostics <- as.data.frame(
  
  ranef(model)$id
  
) %>%
  
  rownames_to_column("id") %>%
  
  pivot_longer(
    
    cols = -id,
    
    names_to = "random_effect",
    
    values_to = "estimate"
    
  )

p_random_qq <- ggplot(
  
  random_diagnostics,
  
  aes(sample = estimate)
  
) +
  
  stat_qq(
    
    alpha = 0.6
    
  ) +
  
  stat_qq_line(
    
    colour = "red"
    
  ) +
  
  facet_wrap(
    
    ~ random_effect,
    
    scales = "free"
    
  ) +
  
  labs(
    
    x = "Theoretical quantiles",
    
    y = "Conditional random-effect estimates",
    
    title = "Random-effects Q-Q plots"
    
  ) +
  
  base_theme

save_plot(
  
  p_random_qq,
  
  "12_LMEM_random_effects_QQ",
  
  w = 10,
  
  h = 5
  
)

capture.output(
  
  print(summary(model)),
  
  print(model@optinfo$conv),
  
  print(isSingular(model)),
  
  try(
    
    print(
      
      performance::check_collinearity(model)
      
    ),
    
    silent = TRUE
    
  ),
  
  try(
    
    print(
      
      performance::check_heteroscedasticity(model)
      
    ),
    
    silent = TRUE
    
  ),
  
  try(
    
    print(
      
      performance::check_normality(model)
      
    ),
    
    silent = TRUE
    
  ),
  
  file = file.path(
    
    stat,
    
    "LMEM_diagnostics.txt"
    
  )
  
)


# ============================================================
# 37. LIKELIHOOD RATIO TESTS
#
# ML estimation for comparison of fixed effects.
# Main model remains fitted with REML.
# ============================================================

section("37. LIKELIHOOD RATIO TESTS")

model_full_ML <- update(
  
  model,
  
  REML = FALSE
  
)

model_additive_ML <- update(
  
  model_full_ML,
  
  . ~ . - log_d:condition
  
)

model_no_condition_ML <- update(
  
  model_additive_ML,
  
  . ~ . - condition
  
)

model_no_distance_ML <- update(
  
  model_additive_ML,
  
  . ~ . - log_d
  
)

LRT_interaction <- anova(
  
  model_additive_ML,
  
  model_full_ML,
  
  refit = FALSE
  
)

LRT_condition_additive <- anova(
  
  model_no_condition_ML,
  
  model_additive_ML,
  
  refit = FALSE
  
)

LRT_distance_additive <- anova(
  
  model_no_distance_ML,
  
  model_additive_ML,
  
  refit = FALSE
  
)

print(LRT_interaction)

print(LRT_condition_additive)

print(LRT_distance_additive)

save_table(
  
  as.data.frame(LRT_interaction) %>%
    
    rownames_to_column("model"),
  
  "LRT_interaction"
  
)

save_table(
  
  as.data.frame(LRT_condition_additive) %>%
    
    rownames_to_column("model"),
  
  "LRT_condition_additive"
  
)

save_table(
  
  as.data.frame(LRT_distance_additive) %>%
    
    rownames_to_column("model"),
  
  "LRT_distance_additive"
  
)


# ============================================================
# 38. SENSITIVITY ANALYSIS
#
# No additional MAD screening.
#
# A. Main participant-distance LMEM
# B. Trial-level LMEM
# C. Replacement of zero responses with 0.01 m
#
# The main dataset remains unchanged.
# ============================================================

section("38. SENSITIVITY ANALYSIS")

zero_data <- raw %>%
  
  filter(
    
    is.finite(perc_distance),
    
    perc_distance >= 0,
    
    perc_distance <= upper_limit
    
  ) %>%
  
  mutate(
    
    perc_distance = if_else(
      
      perc_distance == 0,
      
      0.01,
      
      perc_distance
      
    ),
    
    log_d = log10(target_distance),
    
    log_p = log10(perc_distance)
    
  )

zero_cells <- make_cells(zero_data)

sensitivity_sets <- list(
  
  Main_Method_B = cells,
  
  Trial_level_Method_B = clean,
  
  Zero_replacement_001 = zero_cells
  
)

sensitivity_results <- imap_dfr(
  
  sensitivity_sets,
  
  function(d, analysis_name) {
    
    tryCatch({
      
      if (analysis_name == "Main_Method_B") {
        
        m <- model
        
      } else {
        
        m <- fit_lmem(d)
        
      }
      
      s <- emtrends(
        
        m,
        
        ~ condition,
        
        var = "log_d",
        
        lmer.df = "satterthwaite"
        
      )
      
      i <- emmeans(
        
        m,
        
        ~ condition,
        
        at = list(log_d = 0),
        
        lmer.df = "satterthwaite"
        
      )
      
      slope_table <- as.data.frame(
        
        confint(s)
        
      ) %>%
        
        rename(
          
          alpha = log_d.trend,
          
          alpha_lower = lower.CL,
          
          alpha_upper = upper.CL,
          
          alpha_SE = SE,
          
          alpha_df = df
          
        )
      
      intercept_table <- as.data.frame(
        
        confint(i)
        
      ) %>%
        
        transmute(
          
          condition,
          
          beta0 = emmean,
          
          k = 10^emmean,
          
          k_lower = 10^lower.CL,
          
          k_upper = 10^upper.CL
          
        )
      
      slope_test <- as.data.frame(
        
        summary(
          
          pairs(s, adjust = "none"),
          
          infer = TRUE
          
        )
        
      )
      
      intercept_test <- as.data.frame(
        
        summary(
          
          pairs(i, adjust = "none"),
          
          infer = TRUE
          
        )
        
      )
      
      capture.output(
        
        summary(m),
        
        anova(m, type = 3),
        
        slope_table,
        
        intercept_table,
        
        slope_test,
        
        intercept_test,
        
        file = file.path(
          
          stat,
          
          paste0(
            
            "Sensitivity_",
            
            analysis_name,
            
            ".txt"
            
          )
          
        )
        
      )
      
      slope_table %>%
        
        left_join(
          
          intercept_table,
          
          by = "condition"
          
        ) %>%
        
        mutate(
          
          analysis = analysis_name,
          
          n_observations = nobs(m),
          
          n_participants = n_distinct(d$id),
          
          p_exponent_contrast =
            slope_test$p.value[1],
          
          p_intercept_contrast =
            intercept_test$p.value[1],
          
          singular = isSingular(m),
          
          error = NA_character_
          
        )
      
    }, error = function(e) {
      
      tibble(
        
        analysis = analysis_name,
        
        error = conditionMessage(e)
        
      )
      
    })
    
  }
  
)

print(sensitivity_results)

save_table(
  
  sensitivity_results,
  
  "PAD_sensitivity_analysis"
  
)


# ============================================================
# 39. COMPLETE STATISTICAL REPORT
# ============================================================

section("39. COMPLETE STATISTICAL REPORT")

capture.output({
  
  section("DATA SCREENING")
  
  print(original_summary)
  
  print(exclusion_counts)
  
  print(sample_summary)
  
  section("DESCRIPTIVE STATISTICS")
  
  print(desc, n = Inf)
  
  section("LINEAR MIXED-EFFECTS MODEL")
  
  print(summary(model))
  
  section("FIXED EFFECTS")
  
  print(fixed_effects)
  
  section("RANDOM EFFECTS")
  
  print(random_effects)
  
  section("MODEL FIT")
  
  print(model_fit)
  
  section("TYPE III ANOVA")
  
  print(anova_table)
  
  section("POPULATION POWER-LAW PARAMETERS")
  
  print(
    
    population_parameters,
    
    width = Inf
    
  )
  
  section("EXPONENT CONTRAST")
  
  print(exponent_contrast)
  
  section("EXPONENTS VS ONE")
  
  print(exponents_vs_one)
  
  section("INTERCEPT CONTRAST")
  
  print(intercept_contrast)
  
  section("INTERCEPTS VS ZERO")
  
  print(intercepts_vs_zero)
  
  section("JOINT TEST OF VERIDICAL POWER LAW")
  
  print(joint_results)
  
  section("ESTIMATED DISTANCES")
  
  print(estimated_distances)
  
  section("CONDITION CONTRASTS BY DISTANCE")
  
  print(distance_contrasts)
  
  section("LIKELIHOOD RATIO TEST: INTERACTION")
  
  print(LRT_interaction)
  
  section("LIKELIHOOD RATIO TEST: CONDITION - ADDITIVE MODEL")
  
  print(LRT_condition_additive)
  
  section("LIKELIHOOD RATIO TEST: DISTANCE - ADDITIVE MODEL")
  
  print(LRT_distance_additive)
  
  section("SENSITIVITY ANALYSIS")
  
  print(
    
    sensitivity_results,
    
    width = Inf
    
  )
  
  section("CONVERGENCE")
  
  print(model@optinfo$conv)
  
  print(
    
    paste(
      
      "Singular model:",
      
      isSingular(model)
      
    )
    
  )
  
  section("SESSION INFORMATION")
  
  print(sessionInfo())
  
}, file = file.path(
  
  stat,
  
  "COMPLETE_PAD_STATISTICAL_REPORT.txt"
  
))


# ============================================================
# 40. FINAL CONSOLE SUMMARY
# ============================================================

section("40. FINAL RESULTS")

cat(
  
  "\nOriginal observations:",
  
  nrow(raw),
  
  "\nRetained observations:",
  
  nrow(clean),
  
  "\nExcluded observations:",
  
  nrow(excluded),
  
  "\nParticipants:",
  
  n_distinct(clean$id),
  
  "\nParticipant-distance cells:",
  
  nrow(cells),
  
  "\n"
  
)

cat("\nPOPULATION EQUATIONS\n\n")

for (i in seq_len(nrow(population_parameters))) {
  
  cat(
    
    as.character(
      
      population_parameters$condition[i]
      
    ),
    
    ":",
    
    population_parameters$equation[i],
    
    "\n"
    
  )
  
}

cat("\nTYPE III ANOVA\n\n")

print(anova_table)

cat("\nEXPONENT CONTRAST\n\n")

print(exponent_contrast)

cat("\nINTERCEPT CONTRAST\n\n")

print(intercept_contrast)

cat("\nMODEL R-SQUARED\n\n")

print(model_r2)

cat("\nSINGULAR MODEL:\n")

print(isSingular(model))

cat("\nOUTPUT FOLDER:\n")

cat(normalizePath(out), "\n")

capture.output(
  
  sessionInfo(),
  
  file = file.path(
    
    stat,
    
    "session_info.txt"
    
  )
  
)

writeLines(
  
  "COMPLETE",
  
  file.path(out, "run_status.txt")
  
)

section("ANALYSIS COMPLETE")

# ============================================================
# 41. HETEROSCEDASTICITY AND MODEL ROBUSTNESS
# ============================================================

section("41. HETEROSCEDASTICITY AND MODEL ROBUSTNESS")

if (!requireNamespace("nlme", quietly = TRUE)) {
  install.packages("nlme")
}

robust_dir <- file.path(out, "robustness")

dir.create(
  robust_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ============================================================
# 41.1. DESCRIPTIVE RESIDUAL VARIANCE
# ============================================================

residual_data <- cells %>%
  mutate(
    fitted_log = fitted(model),
    residual = resid(model),
    standardized_residual = residual / sigma(model)
  )

residual_summary_condition <- residual_data %>%
  group_by(condition) %>%
  summarise(
    n = n(),
    mean_residual = mean(residual),
    sd_residual = sd(residual),
    variance_residual = var(residual),
    median_absolute_residual = median(abs(residual)),
    .groups = "drop"
  )

residual_summary_distance <- residual_data %>%
  group_by(condition, target_distance) %>%
  summarise(
    n = n(),
    mean_residual = mean(residual),
    sd_residual = sd(residual),
    variance_residual = var(residual),
    median_absolute_residual = median(abs(residual)),
    .groups = "drop"
  )

print(residual_summary_condition)
print(residual_summary_distance)

save_table(
  residual_summary_condition,
  "residual_variance_by_condition",
  robust_dir
)

save_table(
  residual_summary_distance,
  "residual_variance_by_distance",
  robust_dir
)

# ============================================================
# 41.2. RESIDUAL VARIABILITY FIGURE
# ============================================================

p_residual_sd <- ggplot(
  residual_summary_distance,
  aes(
    x = target_distance,
    y = sd_residual,
    colour = condition
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(values = colours) +
  scale_x_continuous(breaks = 1:6) +
  expand_limits(y = 0) +
  labs(
    x = "Simulated distance (m)",
    y = "Residual standard deviation (log10 m)",
    title = "Residual variability by condition and distance"
  ) +
  base_theme

print(p_residual_sd)

save_plot(
  p_residual_sd,
  "01_residual_variability",
  folder = robust_dir
)

# ============================================================
# 41.3. FIT ALTERNATIVE VARIANCE STRUCTURES
# ============================================================

control_nlme <- nlme::lmeControl(
  maxIter = 200,
  msMaxIter = 500,
  niterEM = 50,
  opt = "nlminb"
)

fit_nlme <- function(weights_structure = NULL) {
  
  nlme::lme(
    fixed = log_p ~ log_d * condition,
    random = ~ 1 + log_d | id,
    data = cells,
    weights = weights_structure,
    method = "REML",
    control = control_nlme,
    na.action = na.fail
  )
  
}

variance_structures <- list(
  
  M0_constant = NULL,
  
  M1_condition = nlme::varIdent(
    form = ~ 1 | condition
  ),
  
  M2_distance = nlme::varPower(
    form = ~ target_distance
  ),
  
  M3_combined = nlme::varComb(
    nlme::varIdent(
      form = ~ 1 | condition
    ),
    nlme::varPower(
      form = ~ target_distance
    )
  )
  
)

fit_errors <- list()

models <- list()

for (nm in names(variance_structures)) {
  
  cat("\nFitting:", nm, "\n")
  
  models[[nm]] <- tryCatch(
    
    fit_nlme(variance_structures[[nm]]),
    
    error = function(e) {
      
      fit_errors[[nm]] <<- conditionMessage(e)
      
      message(
        "Model failed: ",
        nm,
        " - ",
        conditionMessage(e)
      )
      
      NULL
      
    }
    
  )
  
}

if (length(models) == 0) {
  stop("No nlme models could be fitted.")
}

# ============================================================
# 41.4. MODEL COMPARISON
# ============================================================

model_comparison <- purrr::imap_dfr(
  
  models,
  
  function(m, nm) {
    
    tibble(
      model = nm,
      AIC = AIC(m),
      BIC = BIC(m),
      logLik = as.numeric(logLik(m)),
      parameters = attr(logLik(m), "df"),
      residual_SD = sigma(m)
    )
    
  }
  
) %>%
  arrange(AIC) %>%
  mutate(
    delta_AIC = AIC - min(AIC),
    delta_BIC = BIC - min(BIC)
  )

print(
  as_tibble(model_comparison),
  width = Inf
)

save_table(
  model_comparison,
  "model_comparison",
  robust_dir
)

# ============================================================
# 41.5. LIKELIHOOD RATIO TESTS
#
# Only nested variance structures are compared.
# All models have identical fixed effects.
# ============================================================

comparison_pairs <- list(
  c("M0_constant", "M1_condition"),
  c("M0_constant", "M2_distance"),
  c("M0_constant", "M3_combined"),
  c("M1_condition", "M3_combined"),
  c("M2_distance", "M3_combined")
)

capture.output({
  
  for (pair in comparison_pairs) {
    
    if (all(pair %in% names(models))) {
      
      cat(
        "\n",
        pair[1],
        " vs ",
        pair[2],
        "\n"
      )
      
      print(
        anova(
          models[[pair[1]]],
          models[[pair[2]]]
        )
      )
      
    }
    
  }
  
}, file = file.path(
  robust_dir,
  "likelihood_ratio_tests.txt"
))

# ============================================================
# 41.6. LOWEST-AIC CANDIDATE
# ============================================================

best_name <- model_comparison$model[1]

best_model <- models[[best_name]]

cat(
  "\nLowest-AIC model:",
  best_name,
  "\n"
)

print(summary(best_model))

saveRDS(
  best_model,
  file.path(
    robust_dir,
    "lowest_AIC_model.rds"
  )
)

# ============================================================
# 41.7. ESTIMATED VARIANCE STRUCTURE
# ============================================================

capture.output({
  
  print(summary(best_model))
  
  print(
    nlme::VarCorr(best_model)
  )
  
  if (!is.null(best_model$modelStruct$varStruct)) {
    
    print(
      coef(
        best_model$modelStruct$varStruct,
        unconstrained = FALSE
      )
    )
    
  }
  
}, file = file.path(
  robust_dir,
  "lowest_AIC_variance_structure.txt"
))

# ============================================================
# 41.8. POPULATION PARAMETERS FOR ALL MODELS
# ============================================================

extract_parameters <- function(m, nm) {
  
  slopes_m <- emmeans::emtrends(
    m,
    ~ condition,
    var = "log_d"
  )
  
  intercepts_m <- emmeans::emmeans(
    m,
    ~ condition,
    at = list(log_d = 0)
  )
  
  slope_table <- as.data.frame(
    confint(slopes_m)
  ) %>%
    transmute(
      condition,
      alpha = log_d.trend,
      alpha_lower = lower.CL,
      alpha_upper = upper.CL
    )
  
  intercept_table <- as.data.frame(
    confint(intercepts_m)
  ) %>%
    transmute(
      condition,
      beta0 = emmean,
      k = 10^emmean,
      k_lower = 10^lower.CL,
      k_upper = 10^upper.CL
    )
  
  slope_contrast <- as.data.frame(
    summary(
      pairs(slopes_m, adjust = "none"),
      infer = c(TRUE, TRUE)
    )
  )
  
  intercept_contrast <- as.data.frame(
    summary(
      pairs(intercepts_m, adjust = "none"),
      infer = c(TRUE, TRUE)
    )
  )
  
  slope_table %>%
    left_join(
      intercept_table,
      by = "condition"
    ) %>%
    mutate(
      model = nm,
      p_exponent = slope_contrast$p.value[1],
      p_intercept = intercept_contrast$p.value[1],
      equation = sprintf(
        "y = %.3f * x^%.3f",
        k,
        alpha
      ),
      equation_plot = equation_label(
        k,
        alpha
      )
    )
  
}

all_models <- c(
  list(Original_LMEM = model),
  models
)

robust_parameters <- purrr::imap_dfr(
  all_models,
  extract_parameters
)

print(
  as_tibble(robust_parameters),
  n = Inf,
  width = Inf
)

save_table(
  robust_parameters,
  "robustness_population_parameters",
  robust_dir
)

# ============================================================
# 41.9. COMPARISON OF EXPONENTS
# ============================================================

p_robust_alpha <- ggplot(
  robust_parameters,
  aes(
    x = model,
    y = alpha,
    colour = condition
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_errorbar(
    aes(
      ymin = alpha_lower,
      ymax = alpha_upper
    ),
    width = 0.15,
    position = position_dodge(width = 0.4)
  ) +
  geom_point(
    size = 3,
    position = position_dodge(width = 0.4)
  ) +
  scale_colour_manual(values = colours) +
  labs(
    x = "Model",
    y = expression("Power-law exponent (" * alpha * ")"),
    title = "Robustness of population exponents",
    subtitle = "Alternative residual variance structures"
  ) +
  base_theme +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

print(p_robust_alpha)

save_plot(
  p_robust_alpha,
  "02_robustness_exponents",
  w = 10,
  h = 6,
  folder = robust_dir
)

# ============================================================
# 41.10. COMPARISON OF POWER-LAW FUNCTIONS
# ============================================================

robust_predictions <- robust_parameters %>%
  tidyr::crossing(
    distance = seq(1, 6, length.out = 200)
  ) %>%
  mutate(
    perceived = k * distance^alpha
  )

robust_labels <- robust_parameters %>%
  mutate(
    label_x = 1,
    label_y = if_else(
      condition == "Controlled environment",
      9,
      8
    ),
    equation_full = equation_label(
      k,
      alpha,
      condition
    )
  )

p_robust_curves <- ggplot(
  robust_predictions,
  aes(
    x = distance,
    y = perceived,
    colour = condition
  )
) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_line(linewidth = 1.2) +
  geom_label(
    data = robust_labels,
    aes(
      x = label_x,
      y = label_y,
      label = equation_full,
      colour = condition
    ),
    inherit.aes = FALSE,
    parse = TRUE,
    hjust = 0,
    size = 3.2,
    fill = "white",
    show.legend = FALSE
  ) +
  facet_wrap(
    ~ model,
    ncol = 2
  ) +
  scale_colour_manual(values = colours) +
  scale_x_continuous(breaks = 1:6) +
  expand_limits(y = c(0, 10)) +
  labs(
    x = "Simulated distance (m)",
    y = "Perceived distance (m)",
    title = "Population power-law functions",
    subtitle = "Comparison of alternative variance structures"
  ) +
  base_theme +
  theme(
    legend.position = "none"
  )

print(p_robust_curves)

save_plot(
  p_robust_curves,
  "03_robustness_power_law_curves",
  w = 13,
  h = 12,
  folder = robust_dir
)

# ============================================================
# 41.11. NORMALIZED RESIDUALS
# ============================================================

best_residuals <- cells %>%
  mutate(
    fitted_log = as.numeric(
      fitted(best_model)
    ),
    normalized_residual = as.numeric(
      residuals(
        best_model,
        type = "normalized"
      )
    )
  )

save_table(
  best_residuals,
  "lowest_AIC_normalized_residuals",
  robust_dir
)

p_best_residuals <- ggplot(
  best_residuals,
  aes(
    x = fitted_log,
    y = normalized_residual,
    colour = condition
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  geom_point(alpha = 0.5) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE
  ) +
  facet_wrap(~ condition) +
  scale_colour_manual(values = colours) +
  labs(
    x = "Fitted values (log10 m)",
    y = "Normalized residuals",
    title = "Residual diagnostics",
    subtitle = best_name
  ) +
  base_theme +
  theme(
    legend.position = "none"
  )

save_plot(
  p_best_residuals,
  "04_normalized_residuals",
  w = 10,
  h = 5,
  folder = robust_dir
)

p_best_qq <- ggplot(
  best_residuals,
  aes(sample = normalized_residual)
) +
  stat_qq(alpha = 0.6) +
  stat_qq_line(colour = "red") +
  facet_wrap(~ condition) +
  labs(
    x = "Theoretical quantiles",
    y = "Observed quantiles",
    title = "Normal Q-Q plot",
    subtitle = best_name
  ) +
  base_theme

save_plot(
  p_best_qq,
  "05_normalized_residuals_QQ",
  w = 10,
  h = 5,
  folder = robust_dir
)

# ============================================================
# 41.12. COMPLETE ROBUSTNESS REPORT
# ============================================================

capture.output({
  
  section("RESIDUAL VARIANCE BY CONDITION")
  
  print(
    as_tibble(residual_summary_condition),
    width = Inf
  )
  
  section("RESIDUAL VARIANCE BY DISTANCE")
  
  print(
    as_tibble(residual_summary_distance),
    n = Inf,
    width = Inf
  )
  
  section("MODEL COMPARISON")
  
  print(
    as_tibble(model_comparison),
    width = Inf
  )
  
  section("MODEL FIT ERRORS")
  
  print(fit_errors)
  
  section("LOWEST-AIC MODEL")
  
  print(best_name)
  print(summary(best_model))
  
  section("POPULATION PARAMETERS")
  
  print(
    as_tibble(robust_parameters),
    n = Inf,
    width = Inf
  )
  
  section("NORMALITY OF NORMALIZED RESIDUALS")
  
  print(
    shapiro.test(
      best_residuals$normalized_residual
    )
  )
  
  section("SUMMARY OF ALL ALTERNATIVE MODELS")
  
  for (nm in names(models)) {
    
    section(nm)
    
    print(summary(models[[nm]]))
    
    print(
      nlme::VarCorr(models[[nm]])
    )
    
  }
  
  section("SESSION INFORMATION")
  
  print(sessionInfo())
  
}, file = file.path(
  robust_dir,
  "COMPLETE_ROBUSTNESS_REPORT.txt"
))

section("ROBUSTNESS ANALYSIS COMPLETE")

print(
  as_tibble(model_comparison),
  width = Inf
)

print(
  as_tibble(robust_parameters),
  n = Inf,
  width = Inf
)

cat(
  "\nResults saved in:",
  normalizePath(robust_dir),
  "\n"
)
# ============================================================
# END OF PART 1: AUDITORY DISTANCE PERCEPTION
#
# Future sections:
#
# PART 2: Auditory distance estimation accuracy and bias
#
# PART 3: Within-subject variability
#
# PART 4: Between-subject variability
# ============================================================