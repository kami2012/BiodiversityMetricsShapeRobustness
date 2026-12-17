rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

## ============================================================================ ##
## Stress sensitivity analysis of dominant compositional gradients
## ============================================================================ ##


#--------------
## Load data ##
#--------------

# Load original NMDS configurations
nmds_results <- c(
  readRDS("Data/1_experts/betadiv/nmds12_results.rds"),
  
  readRDS("Data/2_rainforest_connection/Threshold_0.5/betadiv/nmds12_results.rds"),
  readRDS("Data/2_rainforest_connection/Threshold_0.9/betadiv/nmds12_results.rds"),
  
  readRDS("Data/3_birdNET/Threshold_0.5/betadiv/nmds12_results.rds"),
  readRDS("Data/3_birdNET/Threshold_0.9/betadiv/nmds12_results.rds"),
  
  readRDS("Data/4_birdNET_retrained/Threshold_0.5/betadiv/nmds12_results.rds"),
  readRDS("Data/4_birdNET_retrained/Threshold_0.9/betadiv/nmds12_results.rds"),
  
  readRDS("Data/5_perch/Threshold_0.5/betadiv/nmds12_results.rds")
)


# Load dominant axis information
nmds_complete <- readRDS(
  "Data/nmds_complete.rds"
)

# Load bootstrap robustness results
beta_bootstrap <- readRDS(
  "Data/beta_bootstrap_results.rds"
)

alpha_bootstrap <- readRDS(
  "Data/alpha_bootstrap_results.rds"
)

resampling_data <- readRDS(
  "Data/resampling_data.rds"
)


stress_threshold <- 0.2
confidence_level <- resampling_data$confidence_level


#-----------------------------------------
## Extract NMDS stress and recovery fit ##
#-----------------------------------------

stress_results <- data.frame(
  configuration = names(nmds_results),
  
  stress = vapply(
    nmds_results,
    function(x) x$stress,
    numeric(1)
  ),
  
  row.names = NULL
)


# Extract configuration metadata
configuration_metadata <- nmds_complete %>%
  distinct(
    configuration,
    model,
    threshold,
    diversity,
    hill_order,
    dominant_axis,
    rho_age
  )


# Combine NMDS stress and recovery correlation
stress_results <- stress_results %>%
  left_join(
    configuration_metadata,
    by = "configuration"
  ) %>%
  mutate(
    abs_rho_age = abs(rho_age),
    high_stress = stress > stress_threshold
  ) %>%
  arrange(diversity, hill_order, model, threshold)


# Validate data
stopifnot(
  nrow(stress_results) == 72,
  n_distinct(stress_results$configuration) == 72,
  setequal(
    stress_results$configuration,
    configuration_metadata$configuration
  ),
  !anyNA(stress_results),
  all(is.finite(stress_results$stress)),
  all(stress_results$abs_rho_age <= 1)
)

#-----------------------------------
## Summarise recovery correlations ##
#-----------------------------------

stress_recovery_summary <- stress_results %>%
  group_by(high_stress) %>%
  summarise(
    mean_stress = mean(stress),
    mean_abs_rho = mean(abs_rho_age),
    median_abs_rho = median(abs_rho_age),
    min_abs_rho = min(abs_rho_age),
    max_abs_rho = max(abs_rho_age),
    sd_abs_rho = sd(abs_rho_age),
    n_configurations = n(),
    .groups = "drop"
  )

# Summarise stress and recovery correlation by metric
stress_metric_summary <- stress_results %>%
  group_by(diversity, hill_order) %>%
  summarise(
    mean_stress = mean(stress),
    mean_abs_rho = mean(abs_rho_age),
    min_abs_rho = min(abs_rho_age),
    max_abs_rho = max(abs_rho_age),
    n_high_stress = sum(high_stress),
    n_configurations = n(),
    .groups = "drop"
  )


#---------------------------------------------
## Relationship between stress and recovery ##
#---------------------------------------------

cor(
  stress_results$stress,
  stress_results$abs_rho_age,
  method = "spearman"
)

stress_recovery_correlations <- stress_results %>%
  group_by(diversity) %>%
  summarise(
    rho_stress_recovery = cor(
      stress,
      abs_rho_age,
      method = "spearman"
    ),
    n_configurations = n(),
    .groups = "drop"
  )

stress_results <- stress_results %>%
  mutate(
    diversity = factor(
      diversity,
      levels = c("TD", "FD", "PD")
    ),
    model = factor(
      model,
      levels = c(
        "Experts", "BirdNET", "BirdNET-R",
        "RFCx", "Perch"
      )
    )
  )

#-----------------------------------------
## Plot stress and recovery association ##
#-----------------------------------------

stress_plot <- ggplot(
  stress_results,
  aes(
    x = stress,
    y = abs_rho_age,
    color = model,
    shape = hill_order
  )
) +
  geom_vline(
    xintercept = 0.2,
    linetype = "dashed",
    color = "grey40"
  ) +
  geom_point(
    size = 3,
    alpha = 0.85
  ) +
  facet_wrap(
    ~ diversity,
    nrow = 1
  ) +
  scale_color_manual(
    values = c(
      "Experts"   = "black",
      "BirdNET"   = "#1f78b4",
      "BirdNET-R" = "#6a3d9a",
      "RFCx"      = "#33a02c",
      "Perch"     = "#e66101"
    )
  ) +
  scale_shape_manual(
    values = c(
      "q0" = 1,
      "q1" = 10,
      "q2" = 16
    )
  ) +
  scale_x_continuous(
    limits = c(0, 0.35),
    breaks = seq(0, 0.35, 0.1)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(
    x = "NMDS stress",
    y = expression(
      "Recovery association (" * "|" * rho * "|" * ")"
    ),
    color = "Observation pipeline",
    shape = "Hill order"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(
      face = "bold",
      size = 12
    )
  )

print(stress_plot)

ggsave(
  "Plots/stress_recovery_association.png",
  plot = stress_plot,
  width = 235,
  height = 140,
  units = "mm",
  dpi = 1000
)





#-----------------------------------------
## Assign stress to robustness estimates ##
#-----------------------------------------

robustness_results <- beta_bootstrap$robustness_bootstrap_results

# Extract expert stress values
expert_stress <- stress_results %>%
  filter(model == "Experts") %>%
  select(
    diversity,
    hill_order,
    stress_expert = stress
  )

# Extract CNN stress values
cnn_stress <- stress_results %>%
  filter(model != "Experts") %>%
  select(
    configuration,
    stress_cnn = stress
  )


# Combine robustness estimates and stress values
stress_robustness <- robustness_results %>%
  left_join(
    expert_stress,
    by = c("diversity", "hill_order")
  ) %>%
  left_join(
    cnn_stress,
    by = "configuration"
  ) %>%
  mutate(
    stress_max = pmax(stress_expert, stress_cnn),
    stress_mean = (stress_expert + stress_cnn) / 2,
    high_stress_expert = stress_expert > stress_threshold,
    high_stress_cnn = stress_cnn > stress_threshold,
    high_stress = stress_max > stress_threshold
  )


#---------------------
## Validate dataset ##
#---------------------

stopifnot(
  nrow(stress_robustness) == 63,
  n_distinct(stress_robustness$configuration) == 63,
  !anyNA(stress_robustness$stress_expert),
  !anyNA(stress_robustness$stress_cnn),
  !anyNA(stress_robustness$r2_dominant)
)

#-------------------------------------
## Summarise robustness by stress ##
#-------------------------------------

stress_robustness_summary <- stress_robustness %>%
  group_by(high_stress) %>%
  summarise(
    mean_stress = mean(stress_max),
    mean_r2 = mean(r2_dominant),
    median_r2 = median(r2_dominant),
    min_r2 = min(r2_dominant),
    max_r2 = max(r2_dominant),
    sd_r2 = sd(r2_dominant),
    n_comparisons = n(),
    .groups = "drop"
  )


#--------------------------------------------
## Correlations between stress and robustness ##
#--------------------------------------------

stress_robustness_correlations <- stress_robustness %>%
  group_by(diversity) %>%
  summarise(
    rho_expert = cor(
      stress_expert,
      r2_dominant,
      method = "spearman"
    ),
    rho_cnn = cor(
      stress_cnn,
      r2_dominant,
      method = "spearman"
    ),
    rho_max = cor(
      stress_max,
      r2_dominant,
      method = "spearman"
    ),
    n_comparisons = n(),
    .groups = "drop"
  )


#-----------------------------------------
## Plot stress and robustness estimates ##
#-----------------------------------------

stress_robustness <- stress_robustness %>%
  mutate(
    diversity = factor(
      diversity,
      levels = c("TD", "FD", "PD")
    ),
    model = factor(
      model,
      levels = c(
        "BirdNET", "BirdNET-R",
        "RFCx", "Perch"
      )
    )
  )


stress_robustness_plot <- ggplot(
  stress_robustness,
  aes(
    x = stress_max,
    y = r2_dominant,
    color = model,
    shape = hill_order
  )
) +
  geom_vline(
    xintercept = 0.2,
    linetype = "dashed",
    color = "grey40"
  ) +
  geom_point(
    size = 3,
    alpha = 0.85
  ) +
  facet_wrap(
    ~ diversity,
    nrow = 1
  ) +
  scale_color_manual(
    values = c(
      "BirdNET"   = "#1f78b4",
      "BirdNET-R" = "#6a3d9a",
      "RFCx"      = "#33a02c",
      "Perch"     = "#e66101"
    )
  ) +
  scale_shape_manual(
    values = c(
      "q0" = 1,
      "q1" = 10,
      "q2" = 16
    )
  ) +
  scale_x_continuous(
    limits = c(0, 0.35),
    breaks = seq(0, 0.35, 0.1)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(
    x = "Maximum NMDS stress",
    y = expression("Robustness (" * R^2 * ")"),
    color = "Observation pipeline",
    shape = "Hill order"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(
      face = "bold",
      size = 12
    )
  )

print(stress_robustness_plot)


ggsave(
  "Plots/stress_robustness_association.png",
  plot = stress_robustness_plot,
  width = 235,
  height = 140,
  units = "mm",
  dpi = 1000
)






#-----------------------------------------
## Create stress-filtered datasets ##
#-----------------------------------------

# Full dataset
robustness_full <- stress_robustness


# Pairwise exclusion:
# Retain comparisons only if both ordinations
# have stress values <= 0.2
robustness_pairwise <- robustness_full %>%
  filter(stress_max <= stress_threshold)


# Identify metrics with high stress
# in at least one NMDS configuration
excluded_metrics <- stress_results %>%
  group_by(diversity, hill_order) %>%
  summarise(
    max_stress = max(stress),
    .groups = "drop"
  ) %>%
  filter(max_stress > stress_threshold)


# Metric-wise exclusion:
# Remove all comparisons involving affected metrics
robustness_metricwise <- robustness_full %>%
  anti_join(
    excluded_metrics,
    by = c("diversity", "hill_order")
  )


# Validate filtered datasets
stopifnot(
  nrow(robustness_full) == 63,
  nrow(robustness_pairwise) == 47,
  nrow(robustness_metricwise) == 42,
  all(robustness_pairwise$stress_max <= stress_threshold),
  all(robustness_metricwise$stress_max <= stress_threshold)
)



#--------------------------------------
## Inspect retained configurations ##
#--------------------------------------

sensitivity_data <- bind_rows(
  Full = robustness_full,
  Pairwise = robustness_pairwise,
  Metricwise = robustness_metricwise,
  .id = "scenario"
)


# Number of retained comparisons per metric
sensitivity_coverage <- sensitivity_data %>%
  count(
    diversity,
    hill_order,
    scenario,
    name = "n_comparisons"
  ) %>%
  pivot_wider(
    names_from = scenario,
    values_from = n_comparisons,
    values_fill = 0
  ) %>%
  arrange(diversity, hill_order)


#---------------------------------------
## Summarise robustness by scenario ##
#---------------------------------------

sensitivity_summary <- sensitivity_data %>%
  group_by(scenario, diversity, hill_order) %>%
  summarise(
    mean_r2 = mean(r2_dominant),
    median_r2 = median(r2_dominant),
    min_r2 = min(r2_dominant),
    max_r2 = max(r2_dominant),
    n_comparisons = n(),
    .groups = "drop"
  )

# Compare mean robustness across scenarios
sensitivity_comparison <- sensitivity_summary %>%
  select(
    diversity,
    hill_order,
    scenario,
    mean_r2
  ) %>%
  pivot_wider(
    names_from = scenario,
    values_from = mean_r2
  ) %>%
  mutate(
    delta_pairwise = Pairwise - Full,
    delta_metricwise = Metricwise - Full
  ) %>%
  arrange(diversity, hill_order)



#--------------------------------
## Prepare bootstrap matrices ##
#--------------------------------

alpha_r2 <- alpha_bootstrap$bootstrap_r2
beta_r2 <- beta_bootstrap$bootstrap_r2

confidence_level <- 0.95


# Validate bootstrap matrices
stopifnot(
  identical(
    alpha_bootstrap$resampling_method,
    beta_bootstrap$resampling_method
  ),
  alpha_bootstrap$confidence_level == confidence_level,
  beta_bootstrap$confidence_level == confidence_level,
  nrow(alpha_r2) == 5000,
  nrow(beta_r2) == 5000,
  ncol(alpha_r2) == 63,
  ncol(beta_r2) == 63,
  identical(rownames(alpha_r2), rownames(beta_r2)),
  identical(
    rownames(alpha_r2),
    colnames(resampling_data$bootstrap_stratified)
  ),
  setequal(colnames(alpha_r2), colnames(beta_r2)),
  all(is.finite(alpha_r2)),
  all(is.finite(beta_r2))
)


# Extract observed alpha-diversity robustness
alpha_observed <- alpha_bootstrap$robustness_bootstrap_results %>%
  select(
    configuration,
    r2_alpha = r2_observed
  )


# Combine alpha- and beta-diversity robustness
sensitivity_data <- sensitivity_data %>%
  left_join(
    alpha_observed,
    by = "configuration"
  )


stopifnot(
  nrow(sensitivity_data) == 152,
  !anyNA(sensitivity_data$r2_alpha),
  !anyNA(sensitivity_data$r2_dominant)
)


#-------------------------------------
## Define bootstrap contrast function ##
#-------------------------------------

calculate_sensitivity_contrast <- function(
    configurations_a,
    configurations_b,
    observed_a,
    observed_b,
    bootstrap_a,
    bootstrap_b,
    confidence_level = 0.95
) {
  
  stopifnot(
    length(configurations_a) == length(configurations_b),
    length(configurations_a) == length(observed_a),
    length(configurations_b) == length(observed_b),
    length(configurations_a) > 0,
    all(configurations_a %in% colnames(bootstrap_a)),
    all(configurations_b %in% colnames(bootstrap_b)),
    identical(rownames(bootstrap_a), rownames(bootstrap_b))
  )
  
  # Observed mean contrast
  delta_r2 <- mean(observed_a - observed_b)
  
  
  # Paired bootstrap contrasts
  bootstrap_delta <- rowMeans(
    bootstrap_a[, configurations_a, drop = FALSE] -
      bootstrap_b[, configurations_b, drop = FALSE]
  )
  
  
  # Percentile confidence interval
  alpha <- 1 - confidence_level
  
  ci <- quantile(
    bootstrap_delta,
    probs = c(alpha / 2, 1 - alpha / 2),
    names = FALSE
  )
  
  
  tibble(
    mean_r2_a = mean(observed_a),
    mean_r2_b = mean(observed_b),
    mean_delta_r2 = delta_r2,
    ci_lower = ci[1],
    ci_upper = ci[2],
    n_pairs = length(configurations_a),
    direction = case_when(
      ci_lower > 0 ~ "Positive",
      ci_upper < 0 ~ "Negative",
      TRUE ~ "Uncertain"
    )
  )
}

#--------------------------------
## Scale sensitivity contrasts ##
#--------------------------------

scale_sensitivity <- sensitivity_data %>%
  group_by(
    scenario,
    diversity,
    hill_order
  ) %>%
  group_modify(
    ~ calculate_sensitivity_contrast(
      configurations_a = .x$configuration,
      configurations_b = .x$configuration,
      observed_a = .x$r2_dominant,
      observed_b = .x$r2_alpha,
      bootstrap_a = beta_r2,
      bootstrap_b = alpha_r2,
      confidence_level = confidence_level
    )
  ) %>%
  ungroup() %>%
  mutate(
    contrast = "BD - AD"
  )


#------------------------------------
## Dimension sensitivity contrasts ##
#------------------------------------

dimension_pairs <- tibble(
  dimension_a = c("FD", "PD", "PD"),
  dimension_b = c("TD", "TD", "FD")
)


dimension_sensitivity_list <- list()


for (selected_scenario in unique(sensitivity_data$scenario)) {
  
  scenario_data <- sensitivity_data %>%
    filter(scenario == selected_scenario)
  
  
  for (i in seq_len(nrow(dimension_pairs))) {
    
    dim_a <- dimension_pairs$dimension_a[i]
    dim_b <- dimension_pairs$dimension_b[i]
    
    
    # Extract first dimension
    data_a <- scenario_data %>%
      filter(diversity == dim_a) %>%
      select(
        model,
        threshold,
        hill_order,
        configuration_a = configuration,
        r2_a = r2_dominant
      )
    
    
    # Extract second dimension
    data_b <- scenario_data %>%
      filter(diversity == dim_b) %>%
      select(
        model,
        threshold,
        hill_order,
        configuration_b = configuration,
        r2_b = r2_dominant
      )
    
    
    # Match comparable configurations
    matched_data <- inner_join(
      data_a,
      data_b,
      by = c("model", "threshold", "hill_order")
    )
    
    
    # Calculate contrast
    if (nrow(matched_data) > 0) {
      
      contrast_result <- calculate_sensitivity_contrast(
        configurations_a = matched_data$configuration_a,
        configurations_b = matched_data$configuration_b,
        observed_a = matched_data$r2_a,
        observed_b = matched_data$r2_b,
        bootstrap_a = beta_r2,
        bootstrap_b = beta_r2,
        confidence_level = confidence_level
      ) %>%
        mutate(
          scenario = selected_scenario,
          contrast = paste(dim_a, "-", dim_b),
          hill_orders = paste(
            sort(unique(matched_data$hill_order)),
            collapse = ", "
          )
        )
      
      
      dimension_sensitivity_list[[length(dimension_sensitivity_list) + 1]] <- contrast_result
    }
  }
}


dimension_sensitivity <- bind_rows(
  dimension_sensitivity_list
)


#------------------------------------
## Weighting sensitivity contrasts ##
#------------------------------------

weighting_pairs <- tibble(
  order_a = c("q1", "q2", "q2"),
  order_b = c("q0", "q0", "q1")
)


weighting_sensitivity_list <- list()


for (selected_scenario in unique(sensitivity_data$scenario)) {
  
  for (selected_diversity in c("TD", "FD", "PD")) {
    
    scenario_data <- sensitivity_data %>%
      filter(
        scenario == selected_scenario,
        diversity == selected_diversity
      )
    
    
    for (i in seq_len(nrow(weighting_pairs))) {
      
      q_a <- weighting_pairs$order_a[i]
      q_b <- weighting_pairs$order_b[i]
      
      
      # Extract first Hill order
      data_a <- scenario_data %>%
        filter(hill_order == q_a) %>%
        select(
          model,
          threshold,
          configuration_a = configuration,
          r2_a = r2_dominant
        )
      
      
      # Extract second Hill order
      data_b <- scenario_data %>%
        filter(hill_order == q_b) %>%
        select(
          model,
          threshold,
          configuration_b = configuration,
          r2_b = r2_dominant
        )
      
      
      # Match comparable configurations
      matched_data <- inner_join(
        data_a,
        data_b,
        by = c("model", "threshold")
      )
      
      
      # Calculate contrast
      if (nrow(matched_data) > 0) {
        
        contrast_result <- calculate_sensitivity_contrast(
          configurations_a = matched_data$configuration_a,
          configurations_b = matched_data$configuration_b,
          observed_a = matched_data$r2_a,
          observed_b = matched_data$r2_b,
          bootstrap_a = beta_r2,
          bootstrap_b = beta_r2,
          confidence_level = confidence_level
        ) %>%
          mutate(
            scenario = selected_scenario,
            diversity = selected_diversity,
            contrast = paste(q_a, "-", q_b)
          )
        
        
        weighting_sensitivity_list[[length(weighting_sensitivity_list) + 1]] <- contrast_result
      }
    }
  }
}


weighting_sensitivity <- bind_rows(
  weighting_sensitivity_list
)

stopifnot(
  nrow(scale_sensitivity) == 22,
  nrow(dimension_sensitivity) == 9,
  nrow(weighting_sensitivity) == 18
)


#----------------------------
## Save sensitivity results ##
#----------------------------

stress_sensitivity_results <- list(
  confidence_level = confidence_level,
  stress_threshold = stress_threshold,
  stress_results = stress_results,
  stress_robustness = stress_robustness,
  stress_recovery_summary = stress_recovery_summary,
  stress_metric_summary = stress_metric_summary,
  stress_recovery_correlations = stress_recovery_correlations,
  stress_robustness_summary = stress_robustness_summary,
  stress_robustness_correlations = stress_robustness_correlations,
  sensitivity_coverage = sensitivity_coverage,
  sensitivity_summary = sensitivity_summary,
  scale = scale_sensitivity,
  dimension = dimension_sensitivity,
  weighting = weighting_sensitivity
)

saveRDS(
  stress_sensitivity_results,
  "Data/stress_sensitivity_results.rds"
)



#------------------------
## Scenario settings ##
#------------------------

scenario_levels <- c("Full", "Pairwise", "Metricwise")

scenario_cols <- c(
  "Full"       = "grey40",
  "Pairwise"   = "#0072F5",
  "Metricwise" = "#d73027"
)

scenario_offsets <- c(
  "Full"       =  0.23,
  "Pairwise"   =  0.00,
  "Metricwise" = -0.23
)


#------------------------
## Define label order ##
#------------------------

scale_labels <- c(
  "TD-q0", "TD-q1", "TD-q2",
  "FD-q0", "FD-q1", "FD-q2",
  "PD-q0", "PD-q1", "PD-q2"
)

dimension_labels <- c(
  "FD - TD",
  "PD - TD",
  "PD - FD"
)

weighting_labels <- c(
  "TD: q1 - q0",
  "TD: q2 - q0",
  "TD: q2 - q1",
  "FD: q1 - q0",
  "FD: q2 - q0",
  "FD: q2 - q1",
  "PD: q1 - q0",
  "PD: q2 - q0",
  "PD: q2 - q1"
)


#--------------------------
## Prepare plotting data ##
#--------------------------

scale_plot_data <- scale_sensitivity %>%
  mutate(
    label = paste(diversity, hill_order, sep = "-")
  )

dimension_plot_data <- dimension_sensitivity %>%
  mutate(
    label = contrast
  )

weighting_plot_data <- weighting_sensitivity %>%
  mutate(
    label = paste(diversity, contrast, sep = ": ")
  )


#---------------------------
## Define plotting function ##
#---------------------------

plot_sensitivity <- function(dat, labels, panel_title) {
  
  dat <- dat %>%
    mutate(
      scenario = factor(
        scenario,
        levels = scenario_levels
      ),
      y_base = match(label, rev(labels)),
      y_pos = y_base +
        unname(scenario_offsets[as.character(scenario)])
    )
  
  ggplot(
    dat,
    aes(
      x = mean_delta_r2,
      y = y_pos,
      colour = scenario
    )
  ) +
    
    # Reference line
    
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey50",
      linewidth = 0.5
    ) +
    
    # Confidence intervals without end caps
    
    geom_segment(
      aes(
        x = ci_lower,
        xend = ci_upper,
        yend = y_pos
      ),
      linewidth = 0.7
    ) +
    
    # Observed contrasts
    
    geom_point(size = 2.2) +
    
    scale_colour_manual(
      values = scenario_cols,
      breaks = scenario_levels,
      drop = FALSE
    ) +
    
    scale_x_continuous(
      limits = c(-1, 1),
      breaks = seq(-1, 1, 0.5)
    ) +
    
    scale_y_continuous(
      breaks = seq_along(labels),
      labels = rev(labels),
      limits = c(0.5, length(labels) + 0.5),
      expand = c(0, 0)
    ) +
    
    labs(
      title = panel_title,
      x = expression(Delta * R^2),
      y = NULL,
      colour = NULL
    ) +
    
    theme_classic(base_size = 11) +
    
    theme(
      legend.position = "bottom",
      axis.text.y = element_text(colour = "black"),
      axis.text.x = element_text(colour = "black"),
      axis.ticks.y = element_blank(),
      plot.title = element_text(
        face = "bold",
        hjust = 0.5
      ),
      plot.tag = element_text(
        face = "bold",
        size = 14
      )
    )
}


#-------------------
## Create panels ##
#-------------------

p_scale <- plot_sensitivity(
  scale_plot_data,
  scale_labels,
  "Scale"
)

p_dimension <- plot_sensitivity(
  dimension_plot_data,
  dimension_labels,
  "Dimension"
)

p_weighting <- plot_sensitivity(
  weighting_plot_data,
  weighting_labels,
  "Weighting"
)


#--------------------------
## Combine final figure ##
#--------------------------

p_final <- (
  p_scale | p_dimension | p_weighting
) +
  plot_layout(
    widths = c(1, 1, 1.2),
    guides = "collect"
  ) +
  plot_annotation(
    tag_levels = "A"
  ) &
  theme(
    legend.position = "bottom"
  )

print(p_final)


#----------------
## Save figure ##
#----------------

ggsave(
  filename = "Plots/stress_sensitivity_summary.png",
  plot = p_final,
  width = 235,
  height = 140,
  units = "mm",
  dpi = 1000
)
