rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)

## ============================================================================ ##
## Stratified bootstrap for beta-diversity robustness
## ============================================================================ ##

#--------------
## Load data ##
#--------------

nmds_complete <- readRDS(
  "Data/nmds_complete.rds"
)

resampling_data <- readRDS(
  "Data/resampling_data.rds"
)

# Select resampling method

resampling_method <- "bootstrap_stratified"

resampling_samples <- resampling_data[[resampling_method]]

confidence_level <- resampling_data$confidence_level


#----------------------------
## Prepare bootstrap data ##
#----------------------------

expert_reference <- nmds_complete %>%
  filter(model == "Experts") %>%
  select(
    Plot_ID,
    diversity,
    hill_order,
    expert_axis = dominant_axis,
    expert_score = recovery_score
  )

bootstrap_data <- nmds_complete %>%
  filter(model != "Experts") %>%
  left_join(
    expert_reference,
    by = c("Plot_ID", "diversity", "hill_order")
  ) %>%
  rename(
    cnn_axis = dominant_axis,
    cnn_score = recovery_score
  ) %>%
  select(
    configuration,
    Plot_ID,
    model,
    threshold,
    diversity,
    hill_order,
    expert_axis,
    cnn_axis,
    expert_score,
    cnn_score
  ) %>%
  arrange(configuration, Plot_ID)


# Check bootstrap data
bootstrap_check <- bootstrap_data %>%
  group_by(configuration) %>%
  summarise(
    n_plots = n(),
    n_unique_plots = n_distinct(Plot_ID),
    correct_plot_ids = setequal(
      Plot_ID,
      resampling_data$plot_ids
    ),
    .groups = "drop"
  )

stopifnot(
  nrow(bootstrap_check) == 63,
  all(bootstrap_check$n_plots == length(resampling_data$plot_ids)),
  all(bootstrap_check$n_unique_plots == length(resampling_data$plot_ids)),
  all(bootstrap_check$correct_plot_ids),
  all(is.finite(bootstrap_data$expert_score)),
  all(is.finite(bootstrap_data$cnn_score))
)


#--------------------------------
## Calculate observed R² ##
#--------------------------------

robustness_results <- bootstrap_data %>%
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
    r2_dominant = cor(
      expert_score,
      cnn_score,
      method = "pearson"
    )^2,
    n = n(),
    .groups = "drop"
  )



#--------------------------------
## Calculate bootstrap R² ##
#--------------------------------

bootstrap_groups <- split(
  bootstrap_data,
  bootstrap_data$configuration
)

length(bootstrap_groups)


# Define function to calculate R² for a resampled dataset
calculate_bootstrap_r2 <- function(dat, sampled_plots) {
  
  idx <- match(
    sampled_plots,
    dat$Plot_ID
  )
  
  stopifnot(!anyNA(idx))
  
  cor(
    dat$expert_score[idx],
    dat$cnn_score[idx],
    method = "pearson"
  )^2
}


# Calculate R² for all bootstrap replicates
bootstrap_r2 <- vapply(
  bootstrap_groups,
  function(dat) {
    
    apply(
      resampling_samples,
      2,
      function(sampled_plots) {
        calculate_bootstrap_r2(
          dat,
          sampled_plots
        )
      }
    )
  },
  numeric(ncol(resampling_samples))
)

rownames(bootstrap_r2) <- colnames(resampling_samples)


stopifnot(
  nrow(bootstrap_r2) == ncol(resampling_samples),
  ncol(bootstrap_r2) == 63,
  all(is.finite(bootstrap_r2))
)

#--------------------------------------
## Calculate confidence intervals ##
#--------------------------------------

alpha <- 1 - confidence_level

bootstrap_ci <- data.frame(
  configuration = colnames(bootstrap_r2),
  
  bootstrap_mean = colMeans(bootstrap_r2),
  
  bootstrap_median = apply(
    bootstrap_r2, 2, median
  ),
  
  bootstrap_sd = apply(
    bootstrap_r2, 2, sd
  ),
  
  ci_lower = apply(
    bootstrap_r2, 2, quantile,
    probs = alpha / 2
  ),
  
  ci_upper = apply(
    bootstrap_r2, 2, quantile,
    probs = 1 - alpha / 2
  ),
  
  row.names = NULL
)

# Combine observed R² and bootstrap confidence intervals
robustness_bootstrap_results <- robustness_results %>%
  left_join(
    bootstrap_ci,
    by = "configuration"
  ) %>%
  mutate(
    ci_width = ci_upper - ci_lower,
    bootstrap_bias = bootstrap_mean - r2_dominant
  )


# Summarise bootstrap uncertainty by diversity dimension
# and Hill order
bootstrap_summary <- robustness_bootstrap_results %>%
  group_by(diversity, hill_order) %>%
  summarise(
    mean_r2 = mean(r2_dominant),
    mean_ci_width = mean(ci_width),
    median_ci_width = median(ci_width),
    min_ci_width = min(ci_width),
    max_ci_width = max(ci_width),
    mean_bootstrap_bias = mean(bootstrap_bias),
    n_configurations = n(),
    .groups = "drop"
  )


#--------------------------
## Save bootstrap results ##
#--------------------------

beta_bootstrap_results <- list(
  resampling_method = resampling_method,
  confidence_level = confidence_level,
  bootstrap_r2 = bootstrap_r2,
  robustness_bootstrap_results = robustness_bootstrap_results,
  bootstrap_summary = bootstrap_summary
)

saveRDS(
  beta_bootstrap_results,
  "Data/beta_bootstrap_results.rds"
)

write.csv(
  robustness_bootstrap_results,
  "Data/R2_beta_dominant_axis_bootstrap.csv",
  row.names = FALSE
)