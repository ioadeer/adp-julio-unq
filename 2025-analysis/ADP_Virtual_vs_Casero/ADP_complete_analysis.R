
# ============================================================
# AUDITORY DISTANCE PERCEPTION
# COMPLETE STATISTICAL ANALYSIS
#
# Controlled environment vs Unknown environment
#
# A. Auditory distance perception
# B. Power-law exponent
# C. Scaling constant
# D. Intra-subject variance
# E. Inter-subject variance
# F. Direct perceptual bias
# ============================================================

rm(list = ls())
graphics.off()

set.seed(2026)

options(
  contrasts = c("contr.sum", "contr.poly"),
  width = 120
)

# ============================================================
# 01. CONFIGURATION
# ============================================================

N_BOOT <- 5000

RUN_PAD_BOOTSTRAP <- TRUE
RUN_LOO <- TRUE
RUN_SENSITIVITY <- TRUE

UPPER_THRESHOLD <- 1e6

FIG_WIDTH <- 13
FIG_HEIGHT <- 10
FIG_DPI <- 600

conditions <- c(
  "Controlled environment",
  "Unknown environment"
)

colours <- c(
  "Controlled environment" = "#2166AC",
  "Unknown environment" = "#20B26B"
)

short_labels <- c(
  "Controlled environment" = "C",
  "Unknown environment" = "U"
)

# ============================================================
# 02. PACKAGES
# ============================================================

packages <- c(
  "tidyverse",
  "glmmTMB",
  "lme4",
  "lmerTest",
  "emmeans",
  "car",
  "performance",
  "broom",
  "broom.mixed",
  "patchwork"
)

missing_packages <- setdiff(
  packages,
  rownames(installed.packages())
)

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(
  lapply(
    packages,
    library,
    character.only = TRUE
  )
)

emmeans::emm_options(
  lmer.df = "satterthwaite",
  lmerTest.limit = 10000
)

# ============================================================
# 03. DIRECTORIES
# ============================================================

input_file <- "data-internet-sala.csv"

if (!file.exists(input_file)) {
  input_file <- file.choose()
}

out <- file.path(
  dirname(normalizePath(input_file)),
  "ADP_FINAL_ANALYSIS"
)

stat_dir <- file.path(out, "statistics")
fig_dir <- file.path(out, "figures")
data_dir <- file.path(out, "data")
model_dir <- file.path(out, "models")
boot_dir <- file.path(out, "bootstrap")

for (d in c(
  out, stat_dir, fig_dir,
  data_dir, model_dir, boot_dir
)) {
  dir.create(
    d,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

writeLines(
  "ANALYSIS IN PROGRESS",
  file.path(out, "RUN_STATUS.txt")
)

# ============================================================
# 04. GENERAL FUNCTIONS
# ============================================================

section <- function(x) {
  
  cat(
    "\n",
    paste(rep("=", 75), collapse = ""),
    "\n", x, "\n",
    paste(rep("=", 75), collapse = ""),
    "\n",
    sep = ""
  )
}

safe_print <- function(x) {
  
  if (is.data.frame(x)) {
    
    print(
      tibble::as_tibble(x),
      n = Inf,
      width = Inf
    )
    
  } else {
    
    print(x)
  }
}

save_table <- function(x, name) {
  
  if (is.null(x)) return(invisible(NULL))
  
  x <- as.data.frame(x)
  
  if (!identical(
    rownames(x),
    as.character(seq_len(nrow(x)))
  )) {
    
    x <- tibble::rownames_to_column(
      x,
      var = "row_label"
    )
  }
  
  write_csv(
    x,
    file.path(stat_dir, paste0(name, ".csv"))
  )
}

save_plot <- function(
    p,
    name,
    width = 8,
    height = 6
) {
  
  ggsave(
    file.path(fig_dir, paste0(name, ".png")),
    p,
    width = width,
    height = height,
    dpi = FIG_DPI,
    bg = "white"
  )
  
  ggsave(
    file.path(fig_dir, paste0(name, ".pdf")),
    p,
    width = width,
    height = height,
    bg = "white"
  )
}

safe_fit <- function(expr) {
  
  tryCatch(
    expr,
    error = function(e) {
      message(conditionMessage(e))
      NULL
    }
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

ci_lower <- function(x) {
  
  if (!any(is.finite(x))) {
    return(NA_real_)
  }
  
  unname(
    quantile(x, 0.025, na.rm = TRUE)
  )
}

ci_upper <- function(x) {
  
  if (!any(is.finite(x))) {
    return(NA_real_)
  }
  
  unname(
    quantile(x, 0.975, na.rm = TRUE)
  )
}

standard_ci <- function(x) {
  
  x <- as.data.frame(x)
  
  lower_name <- intersect(
    c("lower.CL", "asymp.LCL", "LCL"),
    names(x)
  )
  
  upper_name <- intersect(
    c("upper.CL", "asymp.UCL", "UCL"),
    names(x)
  )
  
  if (
    length(lower_name) == 0 ||
    length(upper_name) == 0
  ) {
    stop("Confidence interval columns not found.")
  }
  
  names(x)[
    names(x) == lower_name[1]
  ] <- "lower"
  
  names(x)[
    names(x) == upper_name[1]
  ] <- "upper"
  
  as_tibble(x)
}

base_theme <- theme_classic(
  base_size = 12
) +
  theme(
    axis.text = element_text(
      colour = "black"
    ),
    
    plot.title = element_text(
      face = "bold",
      hjust = 0.5,
      size = 12
    ),
    
    plot.tag = element_text(
      face = "bold",
      size = 16
    ),
    
    legend.title = element_blank()
  )

# ============================================================
# 05. IMPORT DATA
# ============================================================

section("05. IMPORT DATA")

raw <- read_csv(
  input_file,
  show_col_types = FALSE
)

required_columns <- c(
  "subject",
  "trial",
  "target_distance",
  "perc_distance",
  "condition"
)

if (!all(required_columns %in% names(raw))) {
  stop("Required columns are missing.")
}

raw <- raw %>%
  mutate(
    subject = as.character(subject),
    
    condition = trimws(
      as.character(condition)
    ),
    
    target_distance = as.numeric(
      target_distance
    ),
    
    perc_distance = as.numeric(
      perc_distance
    )
  )

if (!all(raw$condition %in% conditions)) {
  stop("Unexpected experimental conditions.")
}

if (!all(raw$target_distance %in% 1:6)) {
  stop("Unexpected simulated distances.")
}

if (anyNA(raw$subject) || anyNA(raw$trial)) {
  stop("Missing participant or trial identifiers.")
}

raw <- raw %>%
  mutate(
    condition = factor(
      condition,
      levels = conditions
    ),
    
    id = interaction(
      condition,
      subject,
      drop = TRUE,
      sep = "_"
    )
  )

duplicates <- raw %>%
  count(id, trial) %>%
  filter(n > 1)

if (nrow(duplicates) > 0) {
  stop("Duplicated participant/trial combinations.")
}

# ============================================================
# 06. DATA SCREENING
# ============================================================

section("06. DATA SCREENING")

screened <- raw %>%
  mutate(
    status = case_when(
      !is.finite(perc_distance) ~ "Non-finite",
      perc_distance < 0 ~ "Negative",
      perc_distance == 0 ~ "Zero",
      perc_distance > UPPER_THRESHOLD ~ "Extreme",
      TRUE ~ "Retained"
    )
  )

screening_summary <- screened %>%
  count(condition, status)

sample_summary <- screened %>%
  group_by(condition) %>%
  summarise(
    participants = n_distinct(id),
    
    original_trials = n(),
    
    retained_trials = sum(
      status == "Retained"
    ),
    
    excluded_trials = sum(
      status != "Retained"
    ),
    
    zero_responses = sum(
      status == "Zero"
    ),
    
    .groups = "drop"
  )

trials <- screened %>%
  filter(status == "Retained") %>%
  mutate(
    id = droplevels(id),
    
    log_d = log10(target_distance),
    
    log_p = log10(perc_distance),
    
    log_bias = log10(
      perc_distance / target_distance
    ),
    
    absolute_bias = abs(log_bias)
  )

safe_print(sample_summary)
safe_print(screening_summary)

save_table(
  sample_summary,
  "01_sample_summary"
)

save_table(
  screening_summary,
  "02_screening_summary"
)

write_csv(
  screened %>% filter(status != "Retained"),
  file.path(data_dir, "excluded_trials.csv")
)

write_csv(
  trials,
  file.path(data_dir, "retained_trials.csv")
)

# ============================================================
# 07. PARTICIPANT-DISTANCE DATA
# ============================================================

section("07. PARTICIPANT-DISTANCE DATA")

make_cells <- function(d) {
  
  d %>%
    group_by(
      id,
      condition,
      target_distance
    ) %>%
    summarise(
      n_trials = n(),
      
      log_d = log10(
        first(target_distance)
      ),
      
      log_p = mean(
        log10(perc_distance)
      ),
      
      perceived = 10^log_p,
      
      log_bias = mean(
        log10(
          perc_distance / target_distance
        )
      ),
      
      absolute_bias = mean(
        abs(
          log10(
            perc_distance / target_distance
          )
        )
      ),
      
      intra_variance = if (n() >= 2) {
        
        var(
          log10(
            perc_distance / target_distance
          )
        )
        
      } else {
        
        NA_real_
      },
      
      .groups = "drop"
    ) %>%
    mutate(
      id = factor(id),
      
      condition = factor(
        condition,
        levels = conditions
      )
    )
}

cells <- make_cells(trials)

cat(
  "Participants:",
  n_distinct(cells$id),
  "\n"
)

cat(
  "Participant-distance cells:",
  nrow(cells),
  "\n"
)

write_csv(
  cells,
  file.path(
    data_dir,
    "participant_distance_data.csv"
  )
)

# ============================================================
# 08. RANDOM EFFECTS DESIGN
# ============================================================

# Each participant belongs to one condition.
#
# Common covariance:
# (1 + log_d | id)
#
# Condition-specific covariance:
# separate random intercept/slope blocks
# for the two experimental conditions.

add_random_design <- function(d) {
  
  d %>%
    mutate(
      condition = factor(
        condition,
        levels = conditions
      ),
      
      C0 = as.numeric(
        condition == conditions[1]
      ),
      
      C1 = C0 * log_d,
      
      U0 = as.numeric(
        condition == conditions[2]
      ),
      
      U1 = U0 * log_d,
      
      id_C = factor(id),
      
      id_U = factor(id)
    )
}

cells <- add_random_design(cells)

random_structures <- c(
  
  common = "(1 + log_d | id)",
  
  separate = paste(
    "(0 + C0 + C1 | id_C)",
    "+ (0 + U0 + U1 | id_U)"
  )
)

dispersion_structures <- list(
  
  constant = ~ 1,
  
  condition = ~ condition,
  
  distance = ~ log_d,
  
  combined = ~ condition + log_d,
  
  interaction = ~ condition * log_d
)

# ============================================================
# 09. PAD MODEL FITTING
# ============================================================

fit_pad <- function(
    d,
    random_structure,
    dispersion_structure,
    reml = TRUE,
    fixed = "log_d * condition",
    extra_random = ""
) {
  
  d <- add_random_design(d)
  
  f <- as.formula(
    paste(
      "log_p ~",
      fixed,
      "+",
      random_structures[[random_structure]],
      extra_random
    )
  )
  
  glmmTMB::glmmTMB(
    formula = f,
    
    dispformula =
      dispersion_structures[[dispersion_structure]],
    
    data = d,
    
    family = gaussian(),
    
    REML = reml,
    
    control = glmmTMBControl(
      optCtrl = list(
        iter.max = 2000,
        eval.max = 3000
      )
    )
  )
}

model_valid <- function(m) {
  
  if (is.null(m)) return(FALSE)
  
  isTRUE(m$sdr$pdHess) &&
    isTRUE(m$fit$convergence == 0) &&
    is.finite(as.numeric(logLik(m)))
}

# ============================================================
# 10. PAD MODEL SELECTION
# ============================================================

section("10. PAD MODEL SELECTION")

candidate_grid <- crossing(
  random_structure = names(
    random_structures
  ),
  
  dispersion_structure = names(
    dispersion_structures
  )
) %>%
  mutate(
    model_name = paste(
      random_structure,
      dispersion_structure,
      sep = "_"
    )
  )

pad_models <- list()

for (i in seq_len(nrow(candidate_grid))) {
  
  nm <- candidate_grid$model_name[i]
  
  cat("Fitting:", nm, "\n")
  
  pad_models[nm] <- list(
    
    safe_fit(
      
      fit_pad(
        cells,
        
        random_structure =
          candidate_grid$random_structure[i],
        
        dispersion_structure =
          candidate_grid$dispersion_structure[i]
      )
    )
  )
}

pad_comparison <- map_dfr(
  seq_len(nrow(candidate_grid)),
  function(i) {
    
    nm <- candidate_grid$model_name[i]
    m <- pad_models[[nm]]
    
    valid <- model_valid(m)
    
    tibble(
      model_name = nm,
      
      random_structure =
        candidate_grid$random_structure[i],
      
      dispersion_structure =
        candidate_grid$dispersion_structure[i],
      
      converged = valid,
      
      AIC = if (valid) AIC(m) else NA_real_,
      
      BIC = if (valid) BIC(m) else NA_real_,
      
      logLik = if (valid) {
        
        as.numeric(logLik(m))
        
      } else {
        
        NA_real_
      },
      
      n_parameters = if (valid) {
        
        attr(logLik(m), "df")
        
      } else {
        
        NA_real_
      }
    )
  }
)

valid_models <- pad_comparison %>%
  filter(converged)

if (nrow(valid_models) == 0) {
  stop("No PAD model converged adequately.")
}

pad_comparison <- pad_comparison %>%
  mutate(
    delta_AIC = AIC - min(
      valid_models$AIC
    )
  ) %>%
  arrange(AIC)

# Selection:
# Among models within 2 AIC units,
# prefer the model with fewer parameters.

selected <- pad_comparison %>%
  filter(
    converged,
    delta_AIC <= 2
  ) %>%
  arrange(n_parameters, AIC) %>%
  slice(1)

best_name <- selected$model_name[1]

best_random <- selected$random_structure[1]

best_dispersion <-
  selected$dispersion_structure[1]

model_pad <- pad_models[[best_name]]

safe_print(pad_comparison)

cat(
  "\nSelected PAD model:",
  best_name,
  "\n"
)

print(summary(model_pad))
print(VarCorr(model_pad))

save_table(
  pad_comparison,
  "03_PAD_model_comparison"
)

save_table(
  selected,
  "04_PAD_selected_model"
)

saveRDS(
  pad_models,
  file.path(
    model_dir,
    "PAD_candidate_models.rds"
  )
)

saveRDS(
  model_pad,
  file.path(
    model_dir,
    "PAD_selected_model.rds"
  )
)

# ============================================================
# 11. PAD STATISTICAL INFERENCE
# ============================================================

section("11. PAD STATISTICAL INFERENCE")

# Type III Wald chi-square tests.
# glmmTMB inference is asymptotic.

anova_pad <- car::Anova(
  model_pad,
  type = 3,
  component = "cond"
)

fixed_pad <- broom.mixed::tidy(
  model_pad,
  effects = "fixed",
  component = "cond",
  conf.int = TRUE
)

r2_pad <- safe_fit(
  performance::r2_nakagawa(model_pad)
)

print(anova_pad)
safe_print(fixed_pad)
print(r2_pad)

save_table(
  anova_pad,
  "05_PAD_TypeIII_Wald_tests"
)

save_table(
  fixed_pad,
  "06_PAD_fixed_effects"
)

# ============================================================
# 12. LIKELIHOOD RATIO TESTS
# ============================================================

section("12. LIKELIHOOD RATIO TESTS")

pad_full_ml <- safe_fit(
  fit_pad(
    cells,
    best_random,
    best_dispersion,
    reml = FALSE
  )
)

pad_additive_ml <- safe_fit(
  fit_pad(
    cells,
    best_random,
    best_dispersion,
    reml = FALSE,
    fixed = "log_d + condition"
  )
)

lrt_interaction <- NULL

if (
  model_valid(pad_full_ml) &&
  model_valid(pad_additive_ml)
) {
  
  lrt_interaction <- anova(
    pad_additive_ml,
    pad_full_ml
  )
  
  print(lrt_interaction)
  
  save_table(
    lrt_interaction,
    "07_PAD_interaction_LRT"
  )
}

constant_model <- pad_models[[
  paste(
    best_random,
    "constant",
    sep = "_"
  )
]]

lrt_residual <- NULL

if (
  model_valid(constant_model) &&
  best_dispersion != "constant"
) {
  
  lrt_residual <- anova(
    constant_model,
    model_pad
  )
  
  print(lrt_residual)
  
  save_table(
    lrt_residual,
    "08_PAD_residual_variance_LRT"
  )
}

# ============================================================
# 13. POPULATION PARAMETERS
# ============================================================

section("13. POPULATION POWER-LAW PARAMETERS")

extract_parameters <- function(m) {
  
  slope_emm <- emmeans::emtrends(
    m,
    ~ condition,
    var = "log_d"
  )
  
  intercept_emm <- emmeans::emmeans(
    m,
    ~ condition,
    at = list(log_d = 0)
  )
  
  slope_ci <- standard_ci(
    confint(slope_emm)
  ) %>%
    transmute(
      condition,
      
      alpha = log_d.trend,
      
      alpha_lower = lower,
      
      alpha_upper = upper
    )
  
  intercept_ci <- standard_ci(
    confint(intercept_emm)
  ) %>%
    transmute(
      condition,
      
      beta0 = emmean,
      
      beta0_lower = lower,
      
      beta0_upper = upper,
      
      k = 10^beta0,
      
      k_lower = 10^beta0_lower,
      
      k_upper = 10^beta0_upper
    )
  
  left_join(
    slope_ci,
    intercept_ci,
    by = "condition"
  )
}

population <- extract_parameters(model_pad)

slopes <- emmeans::emtrends(
  model_pad,
  ~ condition,
  var = "log_d"
)

intercepts <- emmeans::emmeans(
  model_pad,
  ~ condition,
  at = list(log_d = 0)
)

slope_contrast <- standard_ci(
  summary(
    pairs(slopes),
    infer = c(TRUE, TRUE)
  )
)

intercept_contrast <- standard_ci(
  summary(
    pairs(intercepts),
    infer = c(TRUE, TRUE)
  )
) %>%
  mutate(
    k_ratio = 10^estimate,
    
    ratio_lower = 10^lower,
    
    ratio_upper = 10^upper
  )

slopes_vs_one <- as.data.frame(
  test(
    slopes,
    null = 1,
    adjust = "holm"
  )
)

intercepts_vs_zero <- as.data.frame(
  test(
    intercepts,
    null = 0,
    adjust = "holm"
  )
)

safe_print(population)
safe_print(slope_contrast)
safe_print(intercept_contrast)
safe_print(slopes_vs_one)
safe_print(intercepts_vs_zero)

save_table(
  population,
  "09_population_parameters"
)

save_table(
  slope_contrast,
  "10_exponent_contrast"
)

save_table(
  intercept_contrast,
  "11_intercept_contrast"
)

save_table(
  slopes_vs_one,
  "12_exponents_vs_one"
)

save_table(
  intercepts_vs_zero,
  "13_intercepts_vs_zero"
)

# ============================================================
# 14. JOINT VERIDICAL PERCEPTION TEST
# ============================================================

section("14. JOINT VERIDICAL PERCEPTION")

beta <- fixef(model_pad)$cond
V <- vcov(model_pad)$cond

joint_veridical <- map_dfr(
  seq_along(conditions),
  function(i) {
    
    L <- rbind(
      intercepts@linfct[i, ],
      slopes@linfct[i, ]
    )
    
    difference <- as.numeric(
      L %*% beta - c(0, 1)
    )
    
    covariance <- L %*% V %*% t(L)
    
    statistic <- as.numeric(
      t(difference) %*%
        solve(covariance, difference)
    )
    
    tibble(
      condition = conditions[i],
      
      Chisq = statistic,
      
      df = 2,
      
      p.value = pchisq(
        statistic,
        df = 2,
        lower.tail = FALSE
      )
    )
  }
) %>%
  mutate(
    p_holm = p.adjust(
      p.value,
      method = "holm"
    )
  )

safe_print(joint_veridical)

save_table(
  joint_veridical,
  "14_joint_veridical_test"
)

# ============================================================
# 15. POPULATION CURVES
# ============================================================

section("15. POPULATION CURVES")

prediction_grid <- seq(
  0,
  log10(6),
  length.out = 200
)

pred <- standard_ci(
  confint(
    emmeans::emmeans(
      model_pad,
      ~ condition | log_d,
      
      at = list(
        log_d = prediction_grid
      )
    )
  )
) %>%
  transmute(
    condition,
    
    distance = 10^log_d,
    
    perceived = 10^emmean,
    
    lower = 10^lower,
    
    upper = 10^upper
  )

observed <- cells %>%
  group_by(
    condition,
    target_distance
  ) %>%
  summarise(
    perceived = 10^mean(log_p),
    
    n = n(),
    
    .groups = "drop"
  )

distance_emm <- emmeans::emmeans(
  model_pad,
  ~ condition | log_d,
  
  at = list(
    log_d = log10(1:6)
  )
)

distance_contrasts <- standard_ci(
  summary(
    pairs(
      distance_emm,
      adjust = "none"
    ),
    
    infer = c(TRUE, TRUE)
  )
) %>%
  mutate(
    target_distance = round(
      10^log_d
    ),
    
    p_holm = p.adjust(
      p.value,
      method = "holm"
    ),
    
    ratio = 10^estimate,
    
    ratio_lower = 10^lower,
    
    ratio_upper = 10^upper
  )

safe_print(distance_contrasts)

save_table(
  pred,
  "15_population_predictions"
)

save_table(
  distance_contrasts,
  "16_PAD_distance_contrasts"
)

# ============================================================
# 16. INDIVIDUAL PARAMETERS FROM LMEM
# ============================================================

section("16. INDIVIDUAL POWER-LAW PARAMETERS")

# Predictions at log_d = 0 and log_d = 1.
# These include individual random effects.
#
# Individual intercept = prediction at 0.
# Individual exponent = prediction at 1 minus 0.

individual_grid <- cells %>%
  distinct(id, condition) %>%
  crossing(
    log_d = c(0, 1)
  ) %>%
  add_random_design()

individual_grid$prediction <- predict(
  model_pad,
  newdata = individual_grid,
  re.form = NULL,
  type = "link"
)

individual_parameters <- individual_grid %>%
  group_by(id, condition) %>%
  summarise(
    beta0 = prediction[
      log_d == 0
    ][1],
    
    alpha = prediction[
      log_d == 1
    ][1] -
      prediction[
        log_d == 0
      ][1],
    
    k = 10^beta0,
    
    .groups = "drop"
  )

save_table(
  individual_parameters,
  "17_individual_parameters"
)

individual_summary <- individual_parameters %>%
  group_by(condition) %>%
  summarise(
    n = n(),
    
    mean_alpha = mean(alpha),
    
    SD_alpha = sd(alpha),
    
    median_alpha = median(alpha),
    
    geometric_mean_k =
      10^mean(beta0),
    
    SD_log_k = sd(beta0),
    
    .groups = "drop"
  )

safe_print(individual_summary)

save_table(
  individual_summary,
  "18_individual_parameter_summary"
)

# ============================================================
# 17. INTRA-SUBJECT VARIANCE
# ============================================================

section("17. INTRA-SUBJECT VARIANCE")

# Variance across repetitions within each
# participant-distance combination.

intra_data <- cells %>%
  filter(
    n_trials >= 2,
    is.finite(intra_variance)
  )

intra_observed <- intra_data %>%
  group_by(
    condition,
    target_distance
  ) %>%
  summarise(
    variance = mean(
      intra_variance
    ),
    
    n = n(),
    
    .groups = "drop"
  )

safe_print(intra_observed)

save_table(
  intra_observed,
  "19_intra_variance_observed"
)

# ============================================================
# 18. INTER-SUBJECT VARIANCE
# ============================================================

section("18. INTER-SUBJECT VARIANCE")

# Individual squared deviations from
# each condition-distance mean.
#
# The n/(n-1) correction ensures that
# the mean squared deviation equals
# the empirical sample variance.

make_inter_data <- function(d) {
  
  d %>%
    group_by(
      condition,
      target_distance
    ) %>%
    mutate(
      n_group = n(),
      
      group_mean = mean(
        log_bias
      ),
      
      squared_deviation = if (n() > 1) {
        
        (log_bias - group_mean)^2 *
          n() / (n() - 1)
        
      } else {
        
        NA_real_
      },
      
      absolute_deviation = abs(
        log_bias - median(log_bias)
      )
    ) %>%
    ungroup() %>%
    filter(
      is.finite(squared_deviation)
    )
}

inter_data <- make_inter_data(cells)

inter_observed <- inter_data %>%
  group_by(
    condition,
    target_distance
  ) %>%
  summarise(
    variance = var(log_bias),
    
    n = n(),
    
    .groups = "drop"
  )

safe_print(inter_observed)

save_table(
  inter_observed,
  "20_inter_variance_observed"
)

# ============================================================
# 19. VARIABILITY LMEM SELECTION
# ============================================================

section("19. VARIABILITY LMEM SELECTION")

fit_variability <- function(
    response,
    d,
    prefix
) {
  
  formulas <- list(
    
    intercept = as.formula(
      paste(
        response,
        "~ log_d * condition + (1 | id)"
      )
    ),
    
    independent_slope = as.formula(
      paste(
        response,
        "~ log_d * condition + (1 + log_d || id)"
      )
    ),
    
    correlated_slope = as.formula(
      paste(
        response,
        "~ log_d * condition + (1 + log_d | id)"
      )
    )
  )
  
  models <- lapply(
    formulas,
    function(f) {
      
      safe_fit(
        lmerTest::lmer(
          f,
          
          data = d,
          
          REML = TRUE,
          
          control = lmerControl(
            optimizer = "bobyqa",
            
            optCtrl = list(
              maxfun = 200000
            )
          )
        )
      )
    }
  )
  
  comparison <- imap_dfr(
    models,
    function(m, nm) {
      
      if (is.null(m)) {
        
        return(
          tibble(
            model = nm,
            AIC = NA_real_,
            BIC = NA_real_,
            singular = NA,
            converged = FALSE,
            n_parameters = NA_real_
          )
        )
      }
      
      singular <- lme4::isSingular(m)
      
      messages <- m@optinfo$conv$lme4$messages
      
      if (!is.null(messages)) {
        
        messages <- messages[
          !grepl(
            "boundary.*singular",
            messages
          )
        ]
      }
      
      tibble(
        model = nm,
        
        AIC = AIC(m),
        
        BIC = BIC(m),
        
        singular = singular,
        
        converged =
          isTRUE(
            m@optinfo$conv$opt == 0
          ) &&
          length(messages) == 0,
        
        n_parameters =
          attr(logLik(m), "df")
      )
    }
  )
  
  eligible <- comparison %>%
    filter(
      converged,
      !singular,
      is.finite(AIC)
    )
  
  if (nrow(eligible) == 0) {
    
    stop(
      paste(
        "No adequate non-singular LMEM for",
        response,
        "- inspect model structure."
      )
    )
  }
  
  comparison <- comparison %>%
    mutate(
      delta_AIC = AIC -
        min(eligible$AIC)
    ) %>%
    arrange(AIC)
  
  selected <- comparison %>%
    filter(
      converged,
      !singular,
      delta_AIC <= 2
    ) %>%
    arrange(n_parameters, AIC) %>%
    slice(1)
  
  model <- models[[
    selected$model[1]
  ]]
  
  save_table(
    comparison,
    paste0(
      prefix,
      "_model_comparison"
    )
  )
  
  list(
    model = model,
    models = models,
    comparison = comparison,
    selected = selected
  )
}

intra_fit <- fit_variability(
  "intra_variance",
  intra_data,
  "21_intra"
)

inter_fit <- fit_variability(
  "squared_deviation",
  inter_data,
  "22_inter"
)

# Robust complementary analysis:
# absolute deviations from group medians.

inter_robust_fit <- fit_variability(
  "absolute_deviation",
  inter_data,
  "23_inter_robust"
)

model_intra <- intra_fit$model
model_inter <- inter_fit$model
model_inter_robust <- inter_robust_fit$model

safe_print(intra_fit$comparison)
safe_print(inter_fit$comparison)
safe_print(inter_robust_fit$comparison)

# ============================================================
# 20. VARIABILITY ANOVAS
# ============================================================

section("20. VARIABILITY ANOVAS")

anova_intra <- anova(
  model_intra,
  type = 3,
  ddf = "Satterthwaite"
)

anova_inter <- anova(
  model_inter,
  type = 3,
  ddf = "Satterthwaite"
)

anova_inter_robust <- anova(
  model_inter_robust,
  type = 3,
  ddf = "Satterthwaite"
)

r2_intra <- safe_fit(
  performance::r2_nakagawa(
    model_intra
  )
)

r2_inter <- safe_fit(
  performance::r2_nakagawa(
    model_inter
  )
)

print(anova_intra)
print(anova_inter)
print(anova_inter_robust)

print(r2_intra)
print(r2_inter)

save_table(
  anova_intra,
  "24_intra_variance_ANOVA"
)

save_table(
  anova_inter,
  "25_inter_variance_ANOVA"
)

save_table(
  anova_inter_robust,
  "26_inter_robust_ANOVA"
)

save_table(
  broom.mixed::tidy(
    model_intra,
    effects = "fixed",
    conf.int = TRUE
  ),
  "27_intra_fixed_effects"
)

save_table(
  broom.mixed::tidy(
    model_inter,
    effects = "fixed",
    conf.int = TRUE
  ),
  "28_inter_fixed_effects"
)

# ============================================================
# 21. VARIABILITY CONTRASTS
# ============================================================

section("21. VARIABILITY CONTRASTS")

variability_contrasts <- function(m) {
  
  emm <- emmeans::emmeans(
    m,
    ~ condition | log_d,
    
    at = list(
      log_d = log10(1:6)
    )
  )
  
  standard_ci(
    summary(
      pairs(
        emm,
        adjust = "none"
      ),
      
      infer = c(TRUE, TRUE)
    )
  ) %>%
    mutate(
      target_distance = round(
        10^log_d
      ),
      
      p_holm = p.adjust(
        p.value,
        method = "holm"
      )
    )
}

global_variability <- function(m) {
  
  emm <- emmeans::emmeans(
    m,
    ~ condition,
    
    at = list(
      log_d = log10(1:6)
    ),
    
    weights = "equal"
  )
  
  standard_ci(
    summary(
      pairs(emm),
      infer = c(TRUE, TRUE)
    )
  )
}

variability_predictions <- function(m) {
  
  standard_ci(
    confint(
      emmeans::emmeans(
        m,
        ~ condition | log_d,
        
        at = list(
          log_d = log10(1:6)
        )
      )
    )
  ) %>%
    mutate(
      target_distance = round(
        10^log_d
      )
    )
}

intra_contrasts <- variability_contrasts(
  model_intra
)

inter_contrasts <- variability_contrasts(
  model_inter
)

inter_robust_contrasts <- variability_contrasts(
  model_inter_robust
)

intra_global <- global_variability(
  model_intra
)

inter_global <- global_variability(
  model_inter
)

inter_robust_global <- global_variability(
  model_inter_robust
)

intra_predictions <- variability_predictions(
  model_intra
)

inter_predictions <- variability_predictions(
  model_inter
)

safe_print(intra_contrasts)
safe_print(inter_contrasts)

safe_print(intra_global)
safe_print(inter_global)

save_table(
  intra_contrasts,
  "29_intra_distance_contrasts"
)

save_table(
  inter_contrasts,
  "30_inter_distance_contrasts"
)

save_table(
  inter_robust_contrasts,
  "31_inter_robust_contrasts"
)

save_table(
  intra_global,
  "32_intra_global_contrast"
)

save_table(
  inter_global,
  "33_inter_global_contrast"
)

save_table(
  inter_robust_global,
  "34_inter_robust_global_contrast"
)

save_table(
  intra_predictions,
  "35_intra_model_predictions"
)

save_table(
  inter_predictions,
  "36_inter_model_predictions"
)

# ============================================================
# 22. DIRECT PERCEPTUAL BIAS
# ============================================================

section("22. DIRECT PERCEPTUAL BIAS")

# Bias is calculated directly from observations.
# No PAD model predictions are used.

make_subject_bias <- function(d) {
  
  d %>%
    group_by(id, condition) %>%
    summarise(
      n_distances = n(),
      
      global_bias = mean(
        log_bias
      ),
      
      global_absolute_bias = mean(
        absolute_bias
      ),
      
      relative_bias =
        100 * (10^global_bias - 1),
      
      .groups = "drop"
    )
}

subject_bias <- make_subject_bias(cells)

# Primary analysis:
# equal weighting of all six distances.

subject_bias_complete <- subject_bias %>%
  filter(n_distances == 6)

bias_exclusions <- subject_bias %>%
  filter(n_distances != 6)

safe_print(bias_exclusions)

# ============================================================
# 23. BIAS STATISTICAL INFERENCE
# ============================================================

section("23. BIAS STATISTICAL INFERENCE")

bias_contrast <- broom::tidy(
  t.test(
    global_bias ~ condition,
    
    data = subject_bias_complete,
    
    var.equal = FALSE
  )
)

bias_results <- subject_bias_complete %>%
  group_by(condition) %>%
  summarise(
    n = n(),
    
    log_bias = mean(global_bias),
    
    SD = sd(global_bias),
    
    SE = SD / sqrt(n),
    
    log_lower =
      log_bias -
      qt(0.975, n - 1) * SE,
    
    log_upper =
      log_bias +
      qt(0.975, n - 1) * SE,
    
    bias_percent =
      100 * (10^log_bias - 1),
    
    lower =
      100 * (10^log_lower - 1),
    
    upper =
      100 * (10^log_upper - 1),
    
    .groups = "drop"
  )

bias_vs_zero <- subject_bias_complete %>%
  group_by(condition) %>%
  group_modify(
    ~ broom::tidy(
      t.test(
        .x$global_bias,
        mu = 0
      )
    )
  ) %>%
  ungroup() %>%
  mutate(
    p_holm = p.adjust(
      p.value,
      method = "holm"
    )
  )

bias_available_test <- broom::tidy(
  t.test(
    global_bias ~ condition,
    
    data = subject_bias,
    
    var.equal = FALSE
  )
)

safe_print(bias_results)
safe_print(bias_contrast)
safe_print(bias_vs_zero)

save_table(
  subject_bias,
  "37_individual_direct_bias"
)

save_table(
  bias_results,
  "38_direct_bias_summary"
)

save_table(
  bias_contrast,
  "39_direct_bias_Welch_test"
)

save_table(
  bias_vs_zero,
  "40_direct_bias_vs_zero"
)

save_table(
  bias_available_test,
  "41_bias_available_distances"
)

# ============================================================
# 24. ABSOLUTE LOGARITHMIC ERROR
# ============================================================

section("24. ABSOLUTE LOGARITHMIC ERROR")

absolute_bias_results <- subject_bias_complete %>%
  group_by(condition) %>%
  summarise(
    n = n(),
    
    mean_absolute_error = mean(
      global_absolute_bias
    ),
    
    SD = sd(
      global_absolute_bias
    ),
    
    SE = SD / sqrt(n),
    
    lower =
      mean_absolute_error -
      qt(0.975, n - 1) * SE,
    
    upper =
      mean_absolute_error +
      qt(0.975, n - 1) * SE,
    
    .groups = "drop"
  )

absolute_bias_contrast <- broom::tidy(
  t.test(
    global_absolute_bias ~ condition,
    
    data = subject_bias_complete,
    
    var.equal = FALSE
  )
)

safe_print(absolute_bias_results)
safe_print(absolute_bias_contrast)

save_table(
  absolute_bias_results,
  "42_absolute_error_summary"
)

save_table(
  absolute_bias_contrast,
  "43_absolute_error_Welch_test"
)

# ============================================================
# 25. BOOTSTRAP FUNCTIONS
# ============================================================

section("25. BOOTSTRAP PREPARATION")

subject_data <- split(
  cells,
  as.character(cells$id)
)

subject_index <- cells %>%
  distinct(id, condition) %>%
  mutate(
    id = as.character(id)
  )

condition_ids <- split(
  subject_index$id,
  subject_index$condition
)

resample_participants <- function() {
  
  map_dfr(
    conditions,
    function(cc) {
      
      ids <- condition_ids[[cc]]
      
      sampled <- sample(
        ids,
        size = length(ids),
        replace = TRUE
      )
      
      map_dfr(
        seq_along(sampled),
        function(j) {
          
          subject_data[[sampled[j]]] %>%
            mutate(
              id = paste0(
                cc,
                "_boot_",
                j
              )
            )
        }
      )
    }
  ) %>%
    mutate(
      id = factor(id),
      
      condition = factor(
        condition,
        levels = conditions
      )
    ) %>%
    add_random_design()
}

variability_statistics <- function(d) {
  
  d %>%
    group_by(
      condition,
      target_distance
    ) %>%
    summarise(
      intra = mean(
        intra_variance,
        na.rm = TRUE
      ),
      
      inter = var(
        log_bias
      ),
      
      .groups = "drop"
    )
}

# ============================================================
# 26. VARIABILITY BOOTSTRAP
# ============================================================

section("26. VARIABILITY BOOTSTRAP")

set.seed(202601)

boot_variability <- vector(
  "list",
  N_BOOT
)

for (b in seq_len(N_BOOT)) {
  
  d <- resample_participants()
  
  boot_variability[[b]] <-
    variability_statistics(d) %>%
    mutate(iteration = b)
  
  if (b %% 100 == 0) {
    
    cat(
      "Variability bootstrap:",
      b, "/", N_BOOT, "\n"
    )
  }
}

boot_variability <- bind_rows(
  boot_variability
)

saveRDS(
  boot_variability,
  file.path(
    boot_dir,
    "variability_bootstrap.rds"
  )
)

var_ci <- boot_variability %>%
  group_by(
    condition,
    target_distance
  ) %>%
  summarise(
    intra_lower = ci_lower(intra),
    
    intra_upper = ci_upper(intra),
    
    inter_lower = ci_lower(inter),
    
    inter_upper = ci_upper(inter),
    
    .groups = "drop"
  )

var_results <- variability_statistics(
  cells
) %>%
  left_join(
    var_ci,
    
    by = c(
      "condition",
      "target_distance"
    )
  )

boot_differences <- boot_variability %>%
  pivot_wider(
    names_from = condition,
    
    values_from = c(
      intra,
      inter
    )
  ) %>%
  mutate(
    intra_difference =
      `intra_Unknown environment` -
      `intra_Controlled environment`,
    
    inter_difference =
      `inter_Unknown environment` -
      `inter_Controlled environment`
  )

var_difference_ci <- boot_differences %>%
  group_by(target_distance) %>%
  summarise(
    intra_lower = ci_lower(
      intra_difference
    ),
    
    intra_upper = ci_upper(
      intra_difference
    ),
    
    inter_lower = ci_lower(
      inter_difference
    ),
    
    inter_upper = ci_upper(
      inter_difference
    ),
    
    .groups = "drop"
  )

global_boot_variability <- boot_differences %>%
  group_by(iteration) %>%
  summarise(
    intra_difference = mean(
      intra_difference
    ),
    
    inter_difference = mean(
      inter_difference
    ),
    
    .groups = "drop"
  ) %>%
  summarise(
    intra_lower = ci_lower(
      intra_difference
    ),
    
    intra_upper = ci_upper(
      intra_difference
    ),
    
    inter_lower = ci_lower(
      inter_difference
    ),
    
    inter_upper = ci_upper(
      inter_difference
    )
  )

# Bonferroni-adjusted percentile intervals
# across the six distances.

simultaneous_var_ci <- boot_differences %>%
  group_by(target_distance) %>%
  summarise(
    intra_lower = quantile(
      intra_difference,
      0.05 / 12,
      na.rm = TRUE
    ),
    
    intra_upper = quantile(
      intra_difference,
      1 - 0.05 / 12,
      na.rm = TRUE
    ),
    
    inter_lower = quantile(
      inter_difference,
      0.05 / 12,
      na.rm = TRUE
    ),
    
    inter_upper = quantile(
      inter_difference,
      1 - 0.05 / 12,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

safe_print(var_results)
safe_print(var_difference_ci)
safe_print(global_boot_variability)
safe_print(simultaneous_var_ci)

save_table(
  var_results,
  "44_variability_bootstrap_CI"
)

save_table(
  var_difference_ci,
  "45_variability_difference_CI"
)

save_table(
  global_boot_variability,
  "46_global_variability_bootstrap"
)

save_table(
  simultaneous_var_ci,
  "47_variability_adjusted_CI"
)

# ============================================================
# 27. DIRECT BIAS BOOTSTRAP
# ============================================================

section("27. DIRECT BIAS BOOTSTRAP")

set.seed(202602)

boot_bias <- map_dfr(
  seq_len(N_BOOT),
  function(b) {
    
    subject_bias_complete %>%
      group_by(condition) %>%
      slice_sample(
        prop = 1,
        replace = TRUE
      ) %>%
      summarise(
        bias = mean(
          global_bias
        ),
        
        absolute_error = mean(
          global_absolute_bias
        ),
        
        .groups = "drop"
      ) %>%
      mutate(iteration = b)
  }
)

bias_boot_ci <- boot_bias %>%
  group_by(condition) %>%
  summarise(
    log_lower = ci_lower(bias),
    
    log_upper = ci_upper(bias),
    
    lower =
      100 * (10^log_lower - 1),
    
    upper =
      100 * (10^log_upper - 1),
    
    absolute_lower =
      ci_lower(absolute_error),
    
    absolute_upper =
      ci_upper(absolute_error),
    
    .groups = "drop"
  )

bias_boot_difference <- boot_bias %>%
  pivot_wider(
    names_from = condition,
    
    values_from = c(
      bias,
      absolute_error
    )
  ) %>%
  mutate(
    bias_difference =
      `bias_Controlled environment` -
      `bias_Unknown environment`,
    
    absolute_difference =
      `absolute_error_Controlled environment` -
      `absolute_error_Unknown environment`
  ) %>%
  summarise(
    bias_lower = ci_lower(
      bias_difference
    ),
    
    bias_upper = ci_upper(
      bias_difference
    ),
    
    absolute_lower = ci_lower(
      absolute_difference
    ),
    
    absolute_upper = ci_upper(
      absolute_difference
    )
  )

save_table(
  bias_boot_ci,
  "48_bias_bootstrap_CI"
)

save_table(
  bias_boot_difference,
  "49_bias_bootstrap_difference"
)

# ============================================================
# 28. SENSITIVITY ANALYSIS
# ============================================================

section("28. SENSITIVITY ANALYSIS")

sensitivity_results <- NULL
sensitivity_secondary <- NULL

if (RUN_SENSITIVITY) {
  
  valid_with_zeros <- raw %>%
    filter(
      is.finite(perc_distance),
      
      perc_distance >= 0,
      
      perc_distance <= UPPER_THRESHOLD
    )
  
  sensitivity_datasets <- list(
    Exclude_zeros = cells
  )
  
  for (replacement in c(
    0.001,
    0.01,
    0.05,
    0.1
  )) {
    
    nm <- paste0(
      "Replace_zero_",
      replacement
    )
    
    sensitivity_datasets[[nm]] <-
      valid_with_zeros %>%
      mutate(
        perc_distance = if_else(
          perc_distance == 0,
          
          replacement,
          
          perc_distance
        )
      ) %>%
      make_cells() %>%
      add_random_design()
  }
  
  for (threshold in c(
    100,
    1000,
    10000,
    100000
  )) {
    
    nm <- paste0(
      "Upper_threshold_",
      threshold
    )
    
    sensitivity_datasets[[nm]] <-
      raw %>%
      filter(
        is.finite(perc_distance),
        
        perc_distance > 0,
        
        perc_distance <= threshold
      ) %>%
      make_cells() %>%
      add_random_design()
  }
  
  # Sensitivity of directly calculated
  # bias and variability.
  
  sensitivity_secondary <- imap_dfr(
    sensitivity_datasets,
    function(d, nm) {
      
      sb <- make_subject_bias(d) %>%
        filter(n_distances == 6)
      
      bt <- safe_fit(
        t.test(
          global_bias ~ condition,
          data = sb
        )
      )
      
      at <- safe_fit(
        t.test(
          global_absolute_bias ~ condition,
          data = sb
        )
      )
      
      bs <- sb %>%
        group_by(condition) %>%
        summarise(
          n = n(),
          
          mean_bias = mean(
            global_bias
          ),
          
          mean_absolute_error = mean(
            global_absolute_bias
          ),
          
          .groups = "drop"
        )
      
      vs <- variability_statistics(d) %>%
        group_by(condition) %>%
        summarise(
          mean_intra_variance = mean(
            intra
          ),
          
          mean_inter_variance = mean(
            inter
          ),
          
          .groups = "drop"
        )
      
      left_join(
        bs,
        vs,
        by = "condition"
      ) %>%
        mutate(
          scenario = nm,
          
          bias_p = if (!is.null(bt)) {
            bt$p.value
          } else {
            NA_real_
          },
          
          absolute_error_p = if (!is.null(at)) {
            at$p.value
          } else {
            NA_real_
          },
          
          .before = 1
        )
    }
  )
  
  # Arithmetic mean sensitivity for PAD only.
  # This changes the response estimand.
  
  sensitivity_datasets[["Arithmetic_mean"]] <-
    valid_with_zeros %>%
    group_by(
      id,
      condition,
      target_distance
    ) %>%
    summarise(
      perceived = mean(
        perc_distance
      ),
      
      .groups = "drop"
    ) %>%
    filter(
      perceived > 0
    ) %>%
    mutate(
      log_p = log10(perceived),
      
      log_d = log10(target_distance)
    ) %>%
    add_random_design()
  
  sensitivity_results <- imap_dfr(
    sensitivity_datasets,
    function(d, nm) {
      
      cat(
        "Sensitivity:",
        nm,
        "\n"
      )
      
      m <- safe_fit(
        fit_pad(
          d,
          best_random,
          best_dispersion
        )
      )
      
      if (!model_valid(m)) {
        
        return(
          tibble(
            scenario = nm,
            converged = FALSE
          )
        )
      }
      
      # Estimated marginal slopes
      
      emm_slopes <- emmeans::emtrends(
        m,
        ~ condition,
        var = "log_d"
      )
      
      # Estimated marginal intercepts
      
      emm_intercepts <- emmeans::emmeans(
        m,
        ~ condition,
        at = list(log_d = 0)
      )
      
      # Calculate contrasts outside mutate()
      
      contrast_alpha <- as.data.frame(
        emmeans::contrast(
          emm_slopes,
          method = "pairwise"
        )
      )
      
      contrast_k <- as.data.frame(
        emmeans::contrast(
          emm_intercepts,
          method = "pairwise"
        )
      )
      
      p_alpha_value <- contrast_alpha$p.value[1]
      
      p_k_value <- contrast_k$p.value[1]
      
      parameters <- extract_parameters(m)
      
      parameters %>%
        mutate(
          scenario = nm,
          
          converged = TRUE,
          
          n_cells = nrow(d),
          
          p_alpha = .env$p_alpha_value,
          
          p_k = .env$p_k_value,
          
          .before = 1
        )
    }
  )
  
  safe_print(sensitivity_results)
  safe_print(sensitivity_secondary)
  
  save_table(
    sensitivity_results,
    "50_PAD_sensitivity"
  )
  
  save_table(
    sensitivity_secondary,
    "51_bias_variability_sensitivity"
  )
}

# ============================================================
# 29. TRIAL-LEVEL SENSITIVITY
# ============================================================

section("29. TRIAL-LEVEL SENSITIVITY")

trial_data <- trials %>%
  mutate(
    cell_id = interaction(
      id,
      target_distance,
      drop = TRUE
    )
  ) %>%
  add_random_design()

model_trial <- safe_fit(
  fit_pad(
    trial_data,
    
    best_random,
    
    best_dispersion,
    
    extra_random = "+ (1 | cell_id)"
  )
)

trial_parameters <- NULL
anova_trial <- NULL

if (model_valid(model_trial)) {
  
  trial_parameters <- extract_parameters(
    model_trial
  )
  
  anova_trial <- car::Anova(
    model_trial,
    type = 3,
    component = "cond"
  )
  
  safe_print(trial_parameters)
  print(anova_trial)
  
  save_table(
    trial_parameters,
    "52_trial_level_parameters"
  )
  
  save_table(
    anova_trial,
    "53_trial_level_Wald_tests"
  )
}

# ============================================================
# 30. LEAVE-ONE-PARTICIPANT-OUT
# ============================================================

section("30. LEAVE-ONE-PARTICIPANT-OUT")

loo_results <- NULL

if (RUN_LOO) {
  
  ids <- unique(
    as.character(cells$id)
  )
  
  loo_results <- map_dfr(
    seq_along(ids),
    function(i) {
      
      removed <- ids[i]
      
      d <- cells %>%
        filter(
          as.character(id) != removed
        ) %>%
        mutate(
          id = droplevels(id)
        )
      
      m <- safe_fit(
        fit_pad(
          d,
          best_random,
          best_dispersion
        )
      )
      
      if (i %% 10 == 0) {
        
        cat(
          "LOO:",
          i, "/", length(ids), "\n"
        )
      }
      
      if (!model_valid(m)) {
        
        return(
          tibble(
            removed_id = removed,
            converged = FALSE
          )
        )
      }
      
      extract_parameters(m) %>%
        mutate(
          removed_id = removed,
          
          converged = TRUE,
          
          .before = 1
        )
    }
  )
  
  save_table(
    loo_results,
    "54_leave_one_participant_out"
  )
}

# ============================================================
# 31. PAD PARAMETER BOOTSTRAP
# ============================================================

section("31. PAD PARAMETER BOOTSTRAP")

bootstrap_pad_summary <- NULL
bootstrap_status <- NULL

fast_parameters <- function(m) {
  
  nd <- tibble(
    condition = factor(
      rep(
        conditions,
        each = 2
      ),
      
      levels = conditions
    ),
    
    log_d = rep(
      c(0, 1),
      2
    )
  )
  
  X <- model.matrix(
    ~ log_d * condition,
    
    data = nd,
    
    contrasts.arg = list(
      condition = contr.sum(2)
    )
  )
  
  beta <- fixef(m)$cond
  
  y <- as.numeric(
    X[, names(beta), drop = FALSE] %*%
      beta
  )
  
  tibble(
    beta0_controlled = y[1],
    
    beta0_unknown = y[3],
    
    alpha_controlled = y[2] - y[1],
    
    alpha_unknown = y[4] - y[3],
    
    k_controlled = 10^y[1],
    
    k_unknown = 10^y[3],
    
    alpha_difference =
      (y[2] - y[1]) -
      (y[4] - y[3]),
    
    beta0_difference =
      y[1] - y[3]
  )
}

if (RUN_PAD_BOOTSTRAP) {
  
  set.seed(202603)
  
  boot_pad <- vector(
    "list",
    N_BOOT
  )
  
  for (b in seq_len(N_BOOT)) {
    
    d <- resample_participants()
    
    m <- safe_fit(
      suppressWarnings(
        fit_pad(
          d,
          best_random,
          best_dispersion
        )
      )
    )
    
    if (model_valid(m)) {
      
      boot_pad[[b]] <-
        fast_parameters(m) %>%
        mutate(
          iteration = b,
          
          converged = TRUE,
          
          .before = 1
        )
      
    } else {
      
      boot_pad[[b]] <- tibble(
        iteration = b,
        
        converged = FALSE
      )
    }
    
    if (b %% 100 == 0) {
      
      cat(
        "PAD bootstrap:",
        b, "/", N_BOOT, "\n"
      )
      
      saveRDS(
        bind_rows(boot_pad),
        
        file.path(
          boot_dir,
          "PAD_bootstrap_checkpoint.rds"
        )
      )
    }
  }
  
  boot_pad <- bind_rows(boot_pad)
  
  bootstrap_status <- boot_pad %>%
    count(converged) %>%
    mutate(
      proportion = n / sum(n)
    )
  
  valid_boot <- boot_pad %>%
    filter(converged)
  
  if (nrow(valid_boot) > 0) {
    
    bootstrap_pad_summary <- valid_boot %>%
      select(
        -iteration,
        -converged
      ) %>%
      pivot_longer(
        everything(),
        
        names_to = "parameter",
        
        values_to = "estimate"
      ) %>%
      group_by(parameter) %>%
      summarise(
        mean = mean(estimate),
        
        median = median(estimate),
        
        lower = ci_lower(estimate),
        
        upper = ci_upper(estimate),
        
        n = n(),
        
        .groups = "drop"
      )
  }
  
  safe_print(bootstrap_status)
  safe_print(bootstrap_pad_summary)
  
  save_table(
    bootstrap_status,
    "55_PAD_bootstrap_status"
  )
  
  save_table(
    bootstrap_pad_summary,
    "56_PAD_bootstrap_parameters"
  )
  
  saveRDS(
    boot_pad,
    file.path(
      boot_dir,
      "PAD_bootstrap_final.rds"
    )
  )
}

# ============================================================
# 32. PAD DIAGNOSTICS
# ============================================================

section("32. PAD DIAGNOSTICS")

pad_diagnostics <- cells %>%
  mutate(
    fitted = fitted(model_pad),
    
    residual = residuals(
      model_pad,
      type = "pearson"
    )
  )

diag_pad_residual <- ggplot(
  pad_diagnostics,
  
  aes(
    fitted,
    residual,
    colour = condition
  )
) +
  
  geom_point(alpha = 0.5) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE
  ) +
  
  facet_wrap(~ condition) +
  
  scale_colour_manual(
    values = colours
  ) +
  
  labs(
    x = "Fitted values",
    
    y = "Pearson residuals",
    
    title = "PAD residual diagnostics"
  ) +
  
  base_theme +
  
  theme(
    legend.position = "none"
  )

diag_pad_qq <- ggplot(
  pad_diagnostics,
  
  aes(sample = residual)
) +
  
  stat_qq() +
  
  stat_qq_line() +
  
  facet_wrap(~ condition) +
  
  labs(
    title = "PAD residual Q-Q plots"
  ) +
  
  base_theme

diag_pad_distance <- ggplot(
  pad_diagnostics,
  
  aes(
    factor(target_distance),
    residual,
    fill = condition
  )
) +
  
  geom_boxplot() +
  
  facet_wrap(~ condition) +
  
  scale_fill_manual(
    values = colours
  ) +
  
  labs(
    x = "Simulated distance (m)",
    
    y = "Pearson residuals"
  ) +
  
  base_theme +
  
  theme(
    legend.position = "none"
  )

save_plot(
  diag_pad_residual,
  "DIAGNOSTIC_PAD_residuals"
)

save_plot(
  diag_pad_qq,
  "DIAGNOSTIC_PAD_QQ"
)

save_plot(
  diag_pad_distance,
  "DIAGNOSTIC_PAD_distance"
)

pad_residual_summary <- pad_diagnostics %>%
  group_by(
    condition,
    target_distance
  ) %>%
  summarise(
    residual_mean = mean(
      residual
    ),
    
    residual_SD = sd(
      residual
    ),
    
    .groups = "drop"
  )

save_table(
  pad_residual_summary,
  "57_PAD_residual_summary"
)

# ============================================================
# 33. RANDOM EFFECTS DIAGNOSTICS
# ============================================================

section("33. RANDOM EFFECTS DIAGNOSTICS")

random_diagnostics <- individual_parameters %>%
  left_join(
    population %>%
      select(
        condition,
        
        population_beta0 = beta0,
        
        population_alpha = alpha
      ),
    
    by = "condition"
  ) %>%
  mutate(
    random_intercept =
      beta0 - population_beta0,
    
    random_slope =
      alpha - population_alpha
  ) %>%
  pivot_longer(
    c(
      random_intercept,
      random_slope
    ),
    
    names_to = "effect",
    
    values_to = "value"
  )

p_random_qq <- ggplot(
  random_diagnostics,
  
  aes(sample = value)
) +
  
  stat_qq() +
  
  stat_qq_line() +
  
  facet_grid(
    effect ~ condition,
    scales = "free"
  ) +
  
  base_theme

save_plot(
  p_random_qq,
  "DIAGNOSTIC_PAD_random_effects"
)

# ============================================================
# 34. VARIABILITY DIAGNOSTICS
# ============================================================

section("34. VARIABILITY DIAGNOSTICS")

diagnose_variability <- function(
    m,
    d,
    prefix
) {
  
  dd <- d %>%
    mutate(
      fitted = fitted(m),
      
      residual = residuals(m)
    )
  
  p1 <- ggplot(
    dd,
    
    aes(
      fitted,
      residual,
      colour = condition
    )
  ) +
    
    geom_point(alpha = 0.5) +
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed"
    ) +
    
    facet_wrap(~ condition) +
    
    scale_colour_manual(
      values = colours
    ) +
    
    base_theme +
    
    theme(
      legend.position = "none"
    )
  
  p2 <- ggplot(
    dd,
    
    aes(sample = residual)
  ) +
    
    stat_qq() +
    
    stat_qq_line() +
    
    facet_wrap(~ condition) +
    
    base_theme
  
  save_plot(
    p1,
    
    paste0(
      "DIAGNOSTIC_",
      prefix,
      "_residuals"
    )
  )
  
  save_plot(
    p2,
    
    paste0(
      "DIAGNOSTIC_",
      prefix,
      "_QQ"
    )
  )
  
  tibble(
    analysis = prefix,
    
    negative_fitted_values = sum(
      dd$fitted < 0
    ),
    
    n = nrow(dd),
    
    negative_proportion = mean(
      dd$fitted < 0
    )
  )
}

diagnostics_intra <- diagnose_variability(
  model_intra,
  intra_data,
  "INTRA"
)

diagnostics_inter <- diagnose_variability(
  model_inter,
  inter_data,
  "INTER"
)

diagnostics_inter_robust <- diagnose_variability(
  model_inter_robust,
  inter_data,
  "INTER_ROBUST"
)

variability_diagnostics <- bind_rows(
  diagnostics_intra,
  diagnostics_inter,
  diagnostics_inter_robust
)

safe_print(variability_diagnostics)

save_table(
  variability_diagnostics,
  "58_variability_diagnostics"
)

# ============================================================
# 35. SAVE FIGURE DATA
# ============================================================

section("35. SAVE FIGURE DATA")

figure_data <- list(
  
  conditions = conditions,
  
  colours = colours,
  
  pred = pred,
  
  observed = observed,
  
  population = population,
  
  individual_parameters =
    individual_parameters,
  
  slope_contrast =
    slope_contrast,
  
  intercept_contrast =
    intercept_contrast,
  
  distance_contrasts =
    distance_contrasts,
  
  var_results = var_results,
  
  intra_predictions =
    intra_predictions,
  
  inter_predictions =
    inter_predictions,
  
  intra_contrasts =
    intra_contrasts,
  
  inter_contrasts =
    inter_contrasts,
  
  intra_global =
    intra_global,
  
  inter_global =
    inter_global,
  
  var_difference_ci =
    var_difference_ci,
  
  simultaneous_var_ci =
    simultaneous_var_ci,
  
  bias_results =
    bias_results,
  
  bias_contrast =
    bias_contrast,
  
  bias_vs_zero =
    bias_vs_zero,
  
  subject_bias =
    subject_bias,
  
  absolute_bias_results =
    absolute_bias_results,
  
  absolute_bias_contrast =
    absolute_bias_contrast,
  
  selected_model =
    selected
)

saveRDS(
  figure_data,
  
  file.path(
    out,
    "Figure_data.rds"
  )
)

# Save statistical models before plotting.

saveRDS(
  list(
    PAD = model_pad,
    
    intra = model_intra,
    
    inter = model_inter,
    
    inter_robust = model_inter_robust,
    
    trial = model_trial
  ),
  
  file.path(
    model_dir,
    "FINAL_STATISTICAL_MODELS.rds"
  )
)

# ============================================================
# 36. COMPLETE STATISTICAL REPORT
# ============================================================

section("36. COMPLETE STATISTICAL REPORT")

report_file <- file.path(
  stat_dir,
  "COMPLETE_STATISTICAL_REPORT.txt"
)

capture.output({
  
  section("SAMPLE AND DATA SCREENING")
  safe_print(sample_summary)
  safe_print(screening_summary)
  
  section("PAD MODEL COMPARISON")
  safe_print(pad_comparison)
  
  section("SELECTED PAD MODEL")
  safe_print(selected)
  print(summary(model_pad))
  print(VarCorr(model_pad))
  
  section("RESIDUAL DISPERSION PARAMETERS")
  print(fixef(model_pad)$disp)
  
  section("PAD WALD TESTS")
  print(anova_pad)
  
  section("PAD LIKELIHOOD RATIO TESTS")
  print(lrt_interaction)
  print(lrt_residual)
  
  section("PAD R-SQUARED")
  print(r2_pad)
  
  section("POPULATION PARAMETERS")
  safe_print(population)
  
  section("INDIVIDUAL PARAMETER SUMMARY")
  safe_print(individual_summary)
  
  section("EXPONENT CONTRAST")
  safe_print(slope_contrast)
  
  section("INTERCEPT CONTRAST")
  safe_print(intercept_contrast)
  
  section("VERIDICAL PERCEPTION")
  safe_print(slopes_vs_one)
  safe_print(intercepts_vs_zero)
  safe_print(joint_veridical)
  
  section("PAD DISTANCE CONTRASTS")
  safe_print(distance_contrasts)
  
  section("INTRA-SUBJECT VARIANCE")
  safe_print(intra_fit$comparison)
  safe_print(intra_fit$selected)
  print(summary(model_intra))
  print(anova_intra)
  print(r2_intra)
  safe_print(intra_contrasts)
  safe_print(intra_global)
  
  section("INTER-SUBJECT VARIANCE")
  safe_print(inter_fit$comparison)
  safe_print(inter_fit$selected)
  print(summary(model_inter))
  print(anova_inter)
  print(r2_inter)
  safe_print(inter_contrasts)
  safe_print(inter_global)
  
  section("ROBUST INTER-SUBJECT DISPERSION")
  safe_print(inter_robust_fit$comparison)
  print(anova_inter_robust)
  safe_print(inter_robust_contrasts)
  safe_print(inter_robust_global)
  
  section("VARIABILITY BOOTSTRAP")
  safe_print(var_results)
  safe_print(var_difference_ci)
  safe_print(global_boot_variability)
  safe_print(simultaneous_var_ci)
  
  section("DIRECT PERCEPTUAL BIAS")
  safe_print(bias_results)
  safe_print(bias_contrast)
  safe_print(bias_vs_zero)
  safe_print(bias_available_test)
  
  section("INCOMPLETE BIAS PARTICIPANTS")
  safe_print(bias_exclusions)
  
  section("ABSOLUTE LOGARITHMIC ERROR")
  safe_print(absolute_bias_results)
  safe_print(absolute_bias_contrast)
  
  section("BIAS BOOTSTRAP")
  safe_print(bias_boot_ci)
  safe_print(bias_boot_difference)
  
  section("PAD SENSITIVITY")
  safe_print(sensitivity_results)
  
  section("BIAS AND VARIABILITY SENSITIVITY")
  safe_print(sensitivity_secondary)
  
  section("TRIAL-LEVEL SENSITIVITY")
  safe_print(trial_parameters)
  print(anova_trial)
  
  section("LEAVE-ONE-PARTICIPANT-OUT")
  safe_print(loo_results)
  
  section("PAD BOOTSTRAP")
  safe_print(bootstrap_status)
  safe_print(bootstrap_pad_summary)
  
  section("PAD DIAGNOSTICS")
  safe_print(pad_residual_summary)
  
  section("VARIABILITY DIAGNOSTICS")
  safe_print(variability_diagnostics)
  
  section("MODEL CONVERGENCE")
  print(model_pad$fit$convergence)
  print(model_pad$sdr$pdHess)
  
  section("SOFTWARE VERSIONS")
  print(sessionInfo())
  
}, file = report_file)

# Save workspace before figure construction.

save.image(
  file.path(
    out,
    "ADP_FINAL_WORKSPACE.RData"
  )
)

writeLines(
  "STATISTICAL ANALYSIS COMPLETE - FIGURE PENDING",
  
  file.path(
    out,
    "RUN_STATUS.txt"
  )
)

# ============================================================
# 37. FIGURE CONFIGURATION
# ============================================================

section("37. FIGURE CONFIGURATION")

STAR_SIZE <- 5

POINT_SIZE <- 2.8

LINE_WIDTH <- 1.1

RIBBON_ALPHA <- 0.15

TOP_WIDTHS <- c(2, 1)

BOTTOM_WIDTHS <- c(2.5, 2.5, 1)

ROW_HEIGHTS <- c(1.65, 1)

# Significance bracket for two conditions.

add_bracket <- function(
    p,
    p_value,
    y,
    tip,
    offset
) {
  
  label <- p_to_stars(p_value)
  
  if (
    is.na(label) ||
    label == ""
  ) {
    return(p)
  }
  
  p +
    
    annotate(
      "segment",
      x = 1,
      xend = 2,
      y = y,
      yend = y
    ) +
    
    annotate(
      "segment",
      x = 1,
      xend = 1,
      y = y,
      yend = y - tip
    ) +
    
    annotate(
      "segment",
      x = 2,
      xend = 2,
      y = y,
      yend = y - tip
    ) +
    
    annotate(
      "text",
      x = 1.5,
      y = y + offset,
      label = label,
      size = STAR_SIZE
    )
}

# ============================================================
# 38. PANEL A - AUDITORY DISTANCE PERCEPTION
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
    
    label_x = 0.35,
    
    label_y = max_y * if_else(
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
    linetype = "dashed"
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
      label_x,
      label_y,
      label = equation,
      colour = condition
    ),
    
    inherit.aes = FALSE,
    
    parse = TRUE,
    
    fill = "white",
    
    hjust = 0,
    
    size = 4.5,
    
    show.legend = FALSE
  ) +
  
  scale_colour_manual(
    values = colours,
    breaks = conditions
  ) +
  
  scale_fill_manual(
    values = colours
  ) +
  
  scale_x_continuous(
    breaks = 0:6,
    limits = c(0, 6.2)
  ) +
  
  expand_limits(
    y = c(
      0,
      max_y * 1.35
    )
  ) +
  
  labs(
    title = "Auditory distance perception",
    
    x = "Simulated distance (m)",
    
    y = "Perceived distance (m)",
    
    tag = "A"
  ) +
  
  base_theme +
  
  guides(
    fill = "none",
    
    colour = guide_legend(
      nrow = 1,
      
      override.aes = list(
        linewidth = 1.5,
        alpha = 1
      )
    )
  )

# ============================================================
# 39. PANEL B - EXPONENT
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
  
  geom_point(
    data = individual_parameters,
    
    position = position_jitter(
      width = 0.12,
      height = 0,
      seed = 2026
    ),
    
    alpha = 0.20,
    
    size = 1.5
  ) +
  
  geom_errorbar(
    aes(
      ymin = alpha_lower,
      ymax = alpha_upper
    ),
    
    width = 0.12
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
  
  base_theme

alpha_max <- max(
  individual_parameters$alpha,
  population$alpha_upper,
  1,
  na.rm = TRUE
)

alpha_min <- min(
  individual_parameters$alpha,
  population$alpha_lower,
  1,
  na.rm = TRUE
)

alpha_range <- max(
  alpha_max - alpha_min,
  0.2
)

pB <- add_bracket(
  pB,
  
  slope_contrast$p.value[1],
  
  y = alpha_max +
    alpha_range * 0.08,
  
  tip = alpha_range * 0.025,
  
  offset = alpha_range * 0.035
) +
  
  expand_limits(
    y = alpha_max +
      alpha_range * 0.20
  )

# ============================================================
# 40. PANEL C - SCALING CONSTANT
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
  
  geom_point(
    data = individual_parameters,
    
    position = position_jitter(
      width = 0.12,
      height = 0,
      seed = 2026
    ),
    
    alpha = 0.20,
    
    size = 1.5
  ) +
  
  geom_errorbar(
    aes(
      ymin = k_lower,
      ymax = k_upper
    ),
    
    width = 0.12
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
  
  base_theme

k_max <- max(
  individual_parameters$k,
  population$k_upper,
  1,
  na.rm = TRUE
)

pC <- add_bracket(
  pC,
  
  intercept_contrast$p.value[1],
  
  y = k_max * 1.20,
  
  tip = k_max * 0.08,
  
  offset = k_max * 0.12
) +
  
  expand_limits(
    y = k_max * 1.60
  )

# ============================================================
# 41. PANELS D AND E - VARIABILITY
# ============================================================

variance_max <- max(
  var_results$intra_upper,
  var_results$inter_upper,
  na.rm = TRUE
)

intra_annotations <- var_results %>%
  group_by(target_distance) %>%
  summarise(
    y = max(
      intra_upper
    ) + variance_max * 0.06,
    
    .groups = "drop"
  ) %>%
  left_join(
    intra_contrasts %>%
      select(
        target_distance,
        p_holm
      ),
    
    by = "target_distance"
  ) %>%
  mutate(
    label = p_to_stars(p_holm)
  )

# Inter-subject LMEM contrasts are approximate.
# Show stars only when corroborated by the
# multiplicity-adjusted bootstrap intervals.

inter_annotations <- var_results %>%
  group_by(target_distance) %>%
  summarise(
    y = max(
      inter_upper
    ) + variance_max * 0.06,
    
    .groups = "drop"
  ) %>%
  left_join(
    inter_contrasts %>%
      select(
        target_distance,
        p_holm
      ),
    
    by = "target_distance"
  ) %>%
  left_join(
    simultaneous_var_ci %>%
      select(
        target_distance,
        inter_lower,
        inter_upper
      ),
    
    by = "target_distance"
  ) %>%
  mutate(
    confirmed =
      inter_lower > 0 |
      inter_upper < 0,
    
    label = if_else(
      confirmed,
      
      p_to_stars(p_holm),
      
      ""
    )
  )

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
    
    width = 0.10
  ) +
  
  geom_line(
    linewidth = LINE_WIDTH
  ) +
  
  geom_point(
    size = POINT_SIZE
  ) +
  
  geom_text(
    data = intra_annotations,
    
    aes(
      target_distance,
      y,
      label = label
    ),
    
    inherit.aes = FALSE,
    
    colour = "black",
    
    size = STAR_SIZE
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
      variance_max * 1.20
    )
  ) +
  
  labs(
    title = "Intra-subject variability",
    
    x = "Simulated distance (m)",
    
    y = expression(
      "Variance of " * log[10] * "(distance)"
    ),
    
    tag = "D"
  ) +
  
  base_theme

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
    
    width = 0.10
  ) +
  
  geom_line(
    linewidth = LINE_WIDTH
  ) +
  
  geom_point(
    size = POINT_SIZE
  ) +
  
  geom_text(
    data = inter_annotations,
    
    aes(
      target_distance,
      y,
      label = label
    ),
    
    inherit.aes = FALSE,
    
    colour = "black",
    
    size = STAR_SIZE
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
      variance_max * 1.20
    )
  ) +
  
  labs(
    title = "Inter-subject variability",
    
    x = "Simulated distance (m)",
    
    y = expression(
      "Variance of " * log[10] * "(distance)"
    ),
    
    tag = "E"
  ) +
  
  base_theme

# ============================================================
# 42. PANEL F - DIRECT BIAS
# ============================================================

bias_range <- max(
  max(bias_results$upper, 0) -
    min(bias_results$lower, 0),
  1
)

bias_annotations <- bias_results %>%
  left_join(
    bias_vs_zero %>%
      select(
        condition,
        p_holm
      ),
    
    by = "condition"
  ) %>%
  mutate(
    label = p_to_stars(p_holm),
    
    y_star =
      upper + bias_range * 0.08
  )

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
    
    width = 0.12
  ) +
  
  geom_point(
    shape = 18,
    size = 4
  ) +
  
  geom_text(
    data = bias_annotations,
    
    aes(
      condition,
      y_star,
      label = label
    ),
    
    inherit.aes = FALSE,
    
    colour = "black",
    
    size = STAR_SIZE
  ) +
  
  scale_colour_manual(
    values = colours
  ) +
  
  scale_x_discrete(
    labels = short_labels
  ) +
  
  labs(
    title = "Bias",
    
    x = NULL,
    
    y = "Relative bias (%)",
    
    tag = "F"
  ) +
  
  base_theme

bias_max <- max(
  bias_annotations$y_star,
  0
)

pF <- add_bracket(
  pF,
  
  bias_contrast$p.value[1],
  
  y = bias_max +
    bias_range * 0.12,
  
  tip = bias_range * 0.04,
  
  offset = bias_range * 0.05
) +
  
  expand_limits(
    y = bias_max +
      bias_range * 0.25
  )

# ============================================================
# 43. FINAL FIGURE - SINGLE LEGEND
# ============================================================

# Keep only the legend from panel A.

pB <- pB + guides(
  colour = "none",
  fill = "none"
)

pC <- pC + guides(
  colour = "none",
  fill = "none"
)

pD <- pD + guides(
  colour = "none",
  fill = "none"
)

pE <- pE + guides(
  colour = "none",
  fill = "none"
)

pF <- pF + guides(
  colour = "none",
  fill = "none"
)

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
)

final_figure <- final_figure &
  
  theme(
    legend.position = "bottom",
    
    legend.direction = "horizontal",
    
    legend.justification = "center",
    
    legend.box.just = "center",
    
    legend.key.width = grid::unit(
      1.2,
      "cm"
    )
  )

print(final_figure)

# ============================================================
# 44. EXPORT FINAL FIGURE
# ============================================================

save_plot(
  final_figure,
  
  "FIGURE_FINAL_ADP",
  
  width = FIG_WIDTH,
  
  height = FIG_HEIGHT
)

ggsave(
  file.path(
    fig_dir,
    "FIGURE_FINAL_ADP.tiff"
  ),
  
  final_figure,
  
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
    "FIGURE_FINAL_ADP.rds"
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
    fig_dir,
    "individual_panels.rds"
  )
)

save_plot(
  pA,
  "Panel_A_PAD"
)

save_plot(
  pB,
  "Panel_B_exponent"
)

save_plot(
  pC,
  "Panel_C_scaling_constant"
)

save_plot(
  pD,
  "Panel_D_intra_variance"
)

save_plot(
  pE,
  "Panel_E_inter_variance"
)

save_plot(
  pF,
  "Panel_F_bias"
)

# ============================================================
# 45. FIGURE CAPTION NOTES
# ============================================================

writeLines(
  c(
    "Panel A: fixed-effect power-law curves.",
    "Shaded regions: pointwise 95% confidence intervals.",
    "Points: observed geometric means.",
    "Panels B and C: population estimates and 95% CIs.",
    "Small points: conditional individual LMEM estimates.",
    "Panels D and E: observed variances and bootstrap CIs.",
    "Panel D stars: Holm-adjusted LMEM contrasts.",
    "Panel E stars: Holm-adjusted LMEM contrasts corroborated by adjusted bootstrap intervals.",
    "Panel F: directly calculated relative bias and 95% CIs.",
    "Panel F stars above estimates: differences from zero.",
    "Panel F bracket: Welch between-condition comparison.",
    "* p < 0.05; ** p < 0.01; *** p < 0.001."
  ),
  
  file.path(
    fig_dir,
    "FIGURE_CAPTION_NOTES.txt"
  )
)

# ============================================================
# 46. SAVE FINAL WORKSPACE
# ============================================================

save.image(
  file.path(
    out,
    "ADP_FINAL_WORKSPACE.RData"
  )
)

writeLines(
  c(
    "COMPUTATIONAL ANALYSIS COMPLETE",
    
    paste(
      "Selected PAD model:",
      best_name
    ),
    
    "Residual diagnostics require manual review.",
    
    "Inter-subject LMEM inference is approximate.",
    
    "Review bootstrap convergence and sensitivity."
  ),
  
  file.path(
    out,
    "RUN_STATUS.txt"
  )
)

# ============================================================
# 47. FINAL CONSOLE OUTPUT
# ============================================================

section("ANALYSIS COMPLETE")

cat(
  "\nSelected PAD model:",
  best_name,
  "\n"
)

cat(
  "\nResults directory:\n",
  out,
  "\n"
)

cat(
  "\nStatistical report:\n",
  report_file,
  "\n"
)

cat(
  "\nFigure data:\n",
  
  file.path(
    out,
    "Figure_data.rds"
  ),
  
  "\n"
)

section("FINAL POPULATION PARAMETERS")

safe_print(population)

section("FINAL PAD WALD TESTS")

print(anova_pad)

section("FINAL INTRA-SUBJECT ANOVA")

print(anova_intra)

section("FINAL INTER-SUBJECT ANOVA")

print(anova_inter)

section("FINAL DIRECT BIAS")

safe_print(bias_results)
safe_print(bias_contrast)
safe_print(bias_vs_zero)

section("FINAL ABSOLUTE ERROR")

safe_print(absolute_bias_results)
safe_print(absolute_bias_contrast)

section("END OF ANALYSIS")

# ============================================================
# END OF SCRIPT
# ============================================================
