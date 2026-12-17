rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(vegan)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

## ============================================================================ ##
## Sensitivity analysis of NMDS dimensionality (k = 2 vs. k = 3)
## ============================================================================ ##


#--------------
## Load data ##
#--------------

# Define directories containing NMDS results
nmds_paths <- c(
  "Data/1_experts/betadiv",
  
  "Data/2_rainforest_connection/Threshold_0.5/betadiv",
  "Data/2_rainforest_connection/Threshold_0.9/betadiv",
  
  "Data/3_birdNET/Threshold_0.5/betadiv",
  "Data/3_birdNET/Threshold_0.9/betadiv",
  
  "Data/4_birdNET_retrained/Threshold_0.5/betadiv",
  "Data/4_birdNET_retrained/Threshold_0.9/betadiv",
  
  "Data/5_perch/Threshold_0.5/betadiv"
)


# Load two-dimensional NMDS configurations
nmds_results_k2 <- do.call(
  c,
  lapply(
    file.path(nmds_paths, "nmds12_results.rds"),
    readRDS
  )
)


# Load three-dimensional NMDS configurations
nmds_results_k3 <- do.call(
  c,
  lapply(
    file.path(nmds_paths, "nmds_results_k3.rds"),
    readRDS
  )
)


# Load results from the main analysis
nmds_complete_k2 <- readRDS(
  "Data/nmds_complete.rds"
)

beta_bootstrap <- readRDS(
  "Data/beta_bootstrap_results.rds"
)


#------------------------------
## Validate NMDS configurations ##
#------------------------------

stopifnot(
  length(nmds_results_k2) == 72,
  length(nmds_results_k3) == 72,
  
  !anyDuplicated(names(nmds_results_k2)),
  !anyDuplicated(names(nmds_results_k3)),
  
  setequal(
    names(nmds_results_k2),
    names(nmds_results_k3)
  )
)


# Align configurations by name
nmds_results_k3 <- nmds_results_k3[
  names(nmds_results_k2)
]


# Validate site scores
for (configuration in names(nmds_results_k2)) {
  
  points_k2 <- nmds_results_k2[[configuration]]$points
  points_k3 <- nmds_results_k3[[configuration]]$points
  
  stopifnot(
    nrow(points_k2) == 85,
    nrow(points_k3) == 85,
    
    ncol(points_k2) == 2,
    ncol(points_k3) == 3,
    
    !anyDuplicated(rownames(points_k2)),
    !anyDuplicated(rownames(points_k3)),
    
    setequal(
      rownames(points_k2),
      rownames(points_k3)
    ),
    
    all(is.finite(points_k2)),
    all(is.finite(points_k3))
  )
}


#------------------------------------
## Compare stress and convergence ##
#------------------------------------

stress_comparison <- tibble(
  
  configuration = names(nmds_results_k2),
  
  stress_k2 = vapply(
    nmds_results_k2,
    function(x) x$stress,
    numeric(1)
  ),
  
  stress_k3 = vapply(
    nmds_results_k3,
    function(x) x$stress,
    numeric(1)
  ),
  
  converged_k2 = vapply(
    nmds_results_k2,
    function(x) as.numeric(x$converged),
    numeric(1)
  ),
  
  converged_k3 = vapply(
    nmds_results_k3,
    function(x) as.numeric(x$converged),
    numeric(1)
  ),
  
  tries_k2 = vapply(
    nmds_results_k2,
    function(x) as.numeric(x$tries),
    numeric(1)
  ),
  
  tries_k3 = vapply(
    nmds_results_k3,
    function(x) as.numeric(x$tries),
    numeric(1)
  )
)


# Extract configuration metadata
configuration_metadata <- nmds_complete_k2 %>%
  distinct(
    configuration,
    model,
    threshold,
    diversity,
    hill_order
  )


# Combine results
stress_comparison <- stress_comparison %>%
  left_join(
    configuration_metadata,
    by = "configuration"
  ) %>%
  mutate(
    delta_stress = stress_k3 - stress_k2,
    
    stress_reduction_percent =
      100 * (stress_k2 - stress_k3) / stress_k2,
    
    high_stress_k2 = stress_k2 > 0.2,
    high_stress_k3 = stress_k3 > 0.2
  )


stopifnot(
  nrow(stress_comparison) == 72,
  !anyNA(stress_comparison)
)


#-------------------------
## Summarise NMDS stress ##
#-------------------------

stress_summary <- stress_comparison %>%
  summarise(
    mean_stress_k2 = mean(stress_k2),
    mean_stress_k3 = mean(stress_k3),
    
    median_stress_k2 = median(stress_k2),
    median_stress_k3 = median(stress_k3),
    
    max_stress_k2 = max(stress_k2),
    max_stress_k3 = max(stress_k3),
    
    mean_stress_reduction =
      mean(stress_reduction_percent),
    
    n_high_stress_k2 = sum(high_stress_k2),
    n_high_stress_k3 = sum(high_stress_k3),
    
    n_stress_increase = sum(delta_stress > 0),
    
    n_configurations = n()
  )

print(stress_summary, width = Inf)


stress_metric_summary <- stress_comparison %>%
  group_by(diversity, hill_order) %>%
  summarise(
    mean_stress_k2 = mean(stress_k2),
    mean_stress_k3 = mean(stress_k3),
    
    mean_stress_reduction =
      mean(stress_reduction_percent),
    
    n_high_stress_k2 = sum(high_stress_k2),
    n_high_stress_k3 = sum(high_stress_k3),
    
    n_configurations = n(),
    .groups = "drop"
  )

print(stress_metric_summary, width = Inf)


#-------------------------
## Inspect convergence ##
#-------------------------

convergence_summary <- stress_comparison %>%
  summarise(
    n_not_repeated_k2 = sum(converged_k2 == 0),
    n_not_repeated_k3 = sum(converged_k3 == 0),
    
    mean_tries_k2 = mean(tries_k2),
    mean_tries_k3 = mean(tries_k3)
  )

print(convergence_summary, width = Inf)


# Identify three-dimensional solutions
# without repeated best configurations
stress_comparison %>%
  filter(converged_k3 == 0) %>%
  select(
    configuration,
    stress_k2,
    stress_k3,
    stress_reduction_percent,
    tries_k3
  ) %>%
  print(n = Inf, width = Inf)





#--------------------------
## Extract NMDS scores ##
#--------------------------

nmds_all_k3 <- bind_rows(
  lapply(
    names(nmds_results_k3),
    function(configuration) {
      
      coords <- vegan::scores(
        nmds_results_k3[[configuration]],
        display = "sites",
        choices = 1:3
      )
      
      data.frame(
        configuration = configuration,
        Plot_ID = rownames(coords),
        NMDS1 = coords[, 1],
        NMDS2 = coords[, 2],
        NMDS3 = coords[, 3],
        row.names = NULL
      )
    }
  )
)


stopifnot(
  nrow(nmds_all_k3) == 6120,
  n_distinct(nmds_all_k3$configuration) == 72,
  !anyNA(nmds_all_k3)
)


#--------------------------------
## Load forest regeneration age ##
#--------------------------------

categories <- read.csv(
  "Data/plot_information.csv"
)

regeneration_age <- read.csv2(
  "Data/Environ87.csv",
  stringsAsFactors = FALSE
)


plot_metadata <- categories %>%
  select(Plot_ID, Label) %>%
  mutate(
    Label = case_when(
      Label %in% c("F_P", "F_C") ~ "F_CP",
      Label %in% c("A_P", "A_C") ~ "A_CP",
      Label %in% c("F_P_RegI", "F_C_RegI") ~ "F_RegI",
      Label %in% c("F_P_RegII", "F_C_RegII") ~ "F_RegII",
      TRUE ~ as.character(Label)
    )
  )


forest_metadata_age <- plot_metadata %>%
  filter(
    Label %in% c(
      "F_CP", "F_RegI", "F_RegII", "F_Old"
    )
  ) %>%
  left_join(
    regeneration_age %>%
      select(Plot_ID, Succession),
    by = "Plot_ID"
  ) %>%
  mutate(
    forest_age = case_when(
      Label == "F_Old" ~ 55,
      Plot_ID == "APN1" ~ 0,
      Plot_ID == "PR20" ~ 5,
      TRUE ~ as.numeric(Succession)
    )
  )


stopifnot(
  nrow(forest_metadata_age) == 65,
  !anyNA(forest_metadata_age$forest_age),
  !anyDuplicated(forest_metadata_age$Plot_ID)
)


#----------------------------------------
## Calculate axis-recovery correlations ##
#----------------------------------------

nmds_forest_age_k3 <- nmds_all_k3 %>%
  inner_join(
    forest_metadata_age,
    by = "Plot_ID"
  )


nmds_long_age_k3 <- nmds_forest_age_k3 %>%
  pivot_longer(
    cols = c(NMDS1, NMDS2, NMDS3),
    names_to = "axis",
    values_to = "score"
  )


spearman_age_results_k3 <- nmds_long_age_k3 %>%
  group_by(configuration, axis) %>%
  summarise(
    rho_age = cor(
      forest_age,
      score,
      method = "spearman"
    ),
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(
    abs_rho_age = abs(rho_age)
  )


stopifnot(
  nrow(spearman_age_results_k3) == 216,
  all(spearman_age_results_k3$n == 65),
  !anyNA(spearman_age_results_k3)
)


#---------------------------
## Select dominant axes ##
#---------------------------

dominant_axis_k3 <- spearman_age_results_k3 %>%
  group_by(configuration) %>%
  arrange(desc(abs_rho_age), axis) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  select(
    configuration,
    dominant_axis = axis,
    rho_age,
    abs_rho_age
  )


stopifnot(
  nrow(dominant_axis_k3) == 72
)


#-----------------------------------
## Compare dominant recovery axes ##
#-----------------------------------

dominant_axis_k2 <- nmds_complete_k2 %>%
  distinct(
    configuration,
    dominant_axis,
    rho_age,
    abs_rho_age
  )


axis_comparison <- dominant_axis_k2 %>%
  rename(
    dominant_axis_k2 = dominant_axis,
    rho_age_k2 = rho_age,
    abs_rho_age_k2 = abs_rho_age
  ) %>%
  left_join(
    dominant_axis_k3 %>%
      rename(
        dominant_axis_k3 = dominant_axis,
        rho_age_k3 = rho_age,
        abs_rho_age_k3 = abs_rho_age
      ),
    by = "configuration"
  ) %>%
  left_join(
    configuration_metadata,
    by = "configuration"
  ) %>%
  mutate(
    delta_abs_rho =
      abs_rho_age_k3 - abs_rho_age_k2
  )


stopifnot(
  nrow(axis_comparison) == 72,
  !anyNA(axis_comparison)
)


# Compare selected axis numbers
table(
  axis_comparison$dominant_axis_k2,
  axis_comparison$dominant_axis_k3
)


# Compare recovery correlations
axis_comparison_summary <- axis_comparison %>%
  group_by(diversity, hill_order) %>%
  summarise(
    mean_abs_rho_k2 = mean(abs_rho_age_k2),
    mean_abs_rho_k3 = mean(abs_rho_age_k3),
    mean_delta_abs_rho = mean(delta_abs_rho),
    n_increase = sum(delta_abs_rho > 0),
    n_decrease = sum(delta_abs_rho < 0),
    .groups = "drop"
  )



#-----------------------------------------
## Create complete k = 3 NMDS dataset ##
#-----------------------------------------

nmds_complete_k3 <- nmds_all_k3 %>%
  left_join(
    dominant_axis_k3,
    by = "configuration"
  ) %>%
  mutate(
    dominant_score = case_when(
      dominant_axis == "NMDS1" ~ NMDS1,
      dominant_axis == "NMDS2" ~ NMDS2,
      dominant_axis == "NMDS3" ~ NMDS3
    ),
    recovery_score = if_else(
      rho_age < 0,
      -dominant_score,
      dominant_score
    )
  ) %>%
  left_join(
    configuration_metadata,
    by = "configuration"
  )


stopifnot(
  nrow(nmds_complete_k3) == 6120,
  !anyNA(nmds_complete_k3)
)

head(nmds_complete_k3)

saveRDS(
  nmds_complete_k3,
  "Data/nmds_complete_k3.rds"
)


#----------------------------------
## Extract expert reference data ##
#----------------------------------

expert_reference_k3 <- nmds_complete_k3 %>%
  filter(model == "Experts") %>%
  select(
    Plot_ID,
    diversity,
    hill_order,
    expert_axis = dominant_axis,
    expert_score = recovery_score
  )


#----------------------------------
## Match expert and CNN scores ##
#----------------------------------

robustness_data_k3 <- nmds_complete_k3 %>%
  filter(model != "Experts") %>%
  left_join(
    expert_reference_k3,
    by = c("Plot_ID", "diversity", "hill_order")
  ) %>%
  rename(
    cnn_axis = dominant_axis,
    cnn_score = recovery_score
  )


stopifnot(
  nrow(robustness_data_k3) == 5355,
  !anyNA(robustness_data_k3)
)


#----------------------------------
## Calculate robustness R-squared ##
#----------------------------------

robustness_results_k3 <- robustness_data_k3 %>%
  group_by(
    configuration,
    model,
    threshold,
    diversity,
    hill_order,
    expert_axis,
    cnn_axis
  ) %>%
  summarise(
    r_pearson = cor(expert_score, cnn_score),
    r2_dominant = r_pearson^2,
    n = n(),
    .groups = "drop"
  )


stopifnot(
  nrow(robustness_results_k3) == 63,
  all(robustness_results_k3$n == 85),
  !anyNA(robustness_results_k3)
)


#--------------------------------------
## Compare robustness between k2/k3 ##
#--------------------------------------

robustness_comparison <- beta_bootstrap$
  robustness_bootstrap_results %>%
  select(
    configuration,
    model,
    threshold,
    diversity,
    hill_order,
    r2_k2 = r2_dominant
  ) %>%
  left_join(
    robustness_results_k3 %>%
      select(
        configuration,
        r2_k3 = r2_dominant,
        r_pearson_k3 = r_pearson
      ),
    by = "configuration"
  ) %>%
  mutate(
    delta_r2 = r2_k3 - r2_k2,
    abs_delta_r2 = abs(delta_r2)
  )


stopifnot(
  nrow(robustness_comparison) == 63,
  !anyNA(robustness_comparison)
)


# Summarise by biodiversity metric
robustness_comparison_summary <- robustness_comparison %>%
  group_by(diversity, hill_order) %>%
  summarise(
    mean_r2_k2 = mean(r2_k2),
    mean_r2_k3 = mean(r2_k3),
    mean_delta_r2 = mean(delta_r2),
    mean_abs_delta_r2 = mean(abs_delta_r2),
    n_increase = sum(delta_r2 > 0),
    n_decrease = sum(delta_r2 < 0),
    .groups = "drop"
  )


#-----------------------------------------
## Inspect largest robustness changes ##
#-----------------------------------------

robustness_comparison %>%
  arrange(desc(abs_delta_r2)) %>%
  select(
    configuration,
    r2_k2,
    r2_k3,
    delta_r2,
    abs_delta_r2
  ) %>%
  slice_head(n = 10) %>%
  print(width = Inf)


#--------------------------------
## Save dimensionality results ##
#--------------------------------

dimensionality_sensitivity_results <- list(
  stress_comparison = stress_comparison,
  stress_summary = stress_summary,
  stress_metric_summary = stress_metric_summary,
  convergence_summary = convergence_summary,
  axis_comparison = axis_comparison,
  axis_comparison_summary = axis_comparison_summary,
  robustness_results_k3 = robustness_results_k3,
  robustness_comparison = robustness_comparison,
  robustness_comparison_summary = robustness_comparison_summary
)

saveRDS(
  dimensionality_sensitivity_results,
  "Data/dimensionality_sensitivity_results.rds"
)



#-----------------------------------------
## Plot NMDS dimensionality sensitivity ##
#-----------------------------------------

#----------------------------
## Define colours and shapes ##
#----------------------------

model_cols <- c(
  "Experts"   = "black",
  "BirdNET"   = "#1f78b4",
  "BirdNET-R" = "#6a3d9a",
  "RFCx"      = "#33a02c",
  "Perch"     = "#e66101"
)

hill_shapes <- c(
  "q0" = 1,
  "q1" = 10,
  "q2" = 16
)


#---------------------------
## Define plotting function ##
#---------------------------

plot_k_sensitivity <- function(
    dat,
    x_var,
    y_var,
    axis_limits,
    axis_breaks,
    panel_title,
    x_label,
    y_label
) {
  
  ggplot(
    dat,
    aes(
      x = .data[[x_var]],
      y = .data[[y_var]],
      colour = model,
      shape = hill_order
    )
  ) +
    
    # Identity line
    
    geom_abline(
      intercept = 0,
      slope = 1,
      linetype = "dashed",
      colour = "grey50",
      linewidth = 0.6
    ) +
    
    # Individual configurations
    
    geom_point(
      size = 2.8,
      alpha = 0.85,
      stroke = 0.9,
      show.legend = TRUE
    ) +
    
    # Colour and shape scales
    
    scale_colour_manual(
      values = model_cols,
      limits = names(model_cols),
      breaks = names(model_cols),
      drop = FALSE
    ) +
    
    scale_shape_manual(
      values = hill_shapes,
      limits = names(hill_shapes),
      breaks = names(hill_shapes),
      drop = FALSE
    ) +
    
    # Axis scales
    
    scale_x_continuous(
      breaks = axis_breaks
    ) +
    
    scale_y_continuous(
      breaks = axis_breaks
    ) +
    
    coord_fixed(
      ratio = 1,
      xlim = axis_limits,
      ylim = axis_limits
    ) +
    
    # Labels
    
    labs(
      title = panel_title,
      x = x_label,
      y = y_label,
      colour = "Observation pipeline",
      shape = "Hill order"
    ) +
    
    # Harmonise legends across panels
    
    guides(
      colour = guide_legend(
        order = 1,
        nrow = 1,
        override.aes = list(
          shape = 16,
          alpha = 1
        )
      ),
      shape = guide_legend(
        order = 2,
        nrow = 1,
        override.aes = list(
          colour = "black",
          alpha = 1
        )
      )
    ) +
    
    # Theme
    
    theme_bw(base_size = 11) +
    
    theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.justification = "center",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 10),
      
      panel.grid.minor = element_blank(),
      
      panel.grid.major = element_line(
        colour = "grey90",
        linewidth = 0.3
      ),
      
      plot.title = element_text(
        face = "bold",
        hjust = 0.5,
        size = 12
      ),
      
      plot.tag = element_text(
        face = "bold",
        size = 14
      ),
      
      axis.text = element_text(
        colour = "black"
      ),
      
      plot.margin = margin(5, 5, 5, 5)
    )
}


#------------------------
## Panel A: NMDS stress ##
#------------------------

p_stress <- plot_k_sensitivity(
  dat = stress_comparison,
  x_var = "stress_k2",
  y_var = "stress_k3",
  axis_limits = c(0, 0.35),
  axis_breaks = seq(0, 0.3, 0.1),
  panel_title = "NMDS stress",
  x_label = "Stress (k = 2)",
  y_label = "Stress (k = 3)"
) +
  
  # Stress threshold
  
  geom_vline(
    xintercept = 0.2,
    linetype = "dotted",
    colour = "grey50",
    linewidth = 0.5
  ) +
  
  geom_hline(
    yintercept = 0.2,
    linetype = "dotted",
    colour = "grey50",
    linewidth = 0.5
  )


#----------------------------------
## Panel B: Recovery association ##
#----------------------------------

p_recovery <- plot_k_sensitivity(
  dat = axis_comparison,
  x_var = "abs_rho_age_k2",
  y_var = "abs_rho_age_k3",
  axis_limits = c(0, 1),
  axis_breaks = seq(0, 1, 0.2),
  panel_title = "Recovery association",
  x_label = expression("|" * rho * "| (k = 2)"),
  y_label = expression("|" * rho * "| (k = 3)")
)


#-----------------------
## Panel C: Robustness ##
#-----------------------

p_robustness <- plot_k_sensitivity(
  dat = robustness_comparison,
  x_var = "r2_k2",
  y_var = "r2_k3",
  axis_limits = c(0, 1),
  axis_breaks = seq(0, 1, 0.2),
  panel_title = "Robustness",
  x_label = expression(R^2 * " (k = 2)"),
  y_label = expression(R^2 * " (k = 3)")
)


#--------------------------
## Combine final figure ##
#--------------------------

p_final_k3 <- (
  p_stress | p_recovery | p_robustness
) +
  
  plot_layout(
    widths = c(1, 1, 1),
    guides = "collect"
  ) +
  
  plot_annotation(
    tag_levels = "A"
  ) &
  
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.justification = "center",
    legend.title = element_blank()
  )


# Display final figure

print(p_final_k3)


#----------------
## Save figure ##
#----------------

ggsave(
  filename = "Plots/nmds_dimensionality_sensitivity.png",
  plot = p_final_k3,
  width = 235,
  height = 100,
  units = "mm",
  dpi = 1000
)

