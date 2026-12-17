rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)
library(tidyr)

## ============================================================================ ##
## Stratified bootstrap for alpha-diversity robustness
## ============================================================================ ##

#--------------
## Load data ##
#--------------

alphadiv <- read.csv(
  "Data/alphadiv.csv",
  stringsAsFactors = FALSE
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

alphadiv_long <- alphadiv %>%
  rename(
    Plot_ID = Assemblage,
    hill_order = Order.q
  ) %>%
  pivot_longer(
    cols = -c(Plot_ID, hill_order),
    names_to = "source",
    values_to = "diversity_value"
  ) %>%
  mutate(
    hill_order = paste0("q", hill_order)
  )


# Extract expert-derived alpha-diversity estimates
expert_reference <- alphadiv_long %>%
  filter(grepl("^expert_", source)) %>%
  mutate(
    diversity = sub("^expert_q", "", source)
  ) %>%
  select(
    Plot_ID,
    diversity,
    hill_order,
    expert_score = diversity_value
  )


# Extract CNN-derived alpha-diversity estimates
cnn_data <- alphadiv_long %>%
  filter(!grepl("^expert_", source)) %>%
  separate(
    source,
    into = c("model_id", "threshold_id", "diversity"),
    sep = "_"
  ) %>%
  mutate(
    diversity = sub("^q", "", diversity),
    
    model_id = recode(
      model_id,
      "birdNET" = "birdnet",
      "birdNETRe" = "birdnetRe"
    ),
    
    configuration = paste(
      model_id,
      threshold_id,
      diversity,
      hill_order,
      sep = "_"
    ),
    
    model = recode(
      model_id,
      "birdnet" = "BirdNET",
      "birdnetRe" = "BirdNET-R",
      "rfc" = "RFCx",
      "perch" = "Perch"
    ),
    
    threshold = recode(
      threshold_id,
      "05" = "0.5",
      "09" = "0.9"
    )
  ) %>%
  select(
    configuration,
    Plot_ID,
    model,
    threshold,
    diversity,
    hill_order,
    cnn_score = diversity_value
  )


# Match expert and CNN estimates by plot and diversity metric
bootstrap_data <- cnn_data %>%
  left_join(
    expert_reference,
    by = c(
      "Plot_ID",
      "diversity",
      "hill_order"
    )
  ) %>%
  select(
    configuration,
    Plot_ID,
    model,
    threshold,
    diversity,
    hill_order,
    expert_score,
    cnn_score
  ) %>%
  arrange(configuration, Plot_ID)


#-----------------------------
## Validate bootstrap data ##
#-----------------------------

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

#----------------------------
## Calculate observed R² ##
#----------------------------

robustness_results <- bootstrap_data %>%
  group_by(
    configuration,
    model,
    threshold,
    diversity,
    hill_order
  ) %>%
  summarise(
    r2_observed = cor(
      expert_score,
      cnn_score,
      method = "pearson"
    )^2,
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
    bootstrap_bias = bootstrap_mean - r2_observed
  )


# Summarise bootstrap uncertainty by diversity dimension
# and Hill order
bootstrap_summary <- robustness_bootstrap_results %>%
  group_by(diversity, hill_order) %>%
  summarise(
    mean_r2 = mean(r2_observed),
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

alpha_bootstrap_results <- list(
  resampling_method = resampling_method,
  confidence_level = confidence_level,
  bootstrap_r2 = bootstrap_r2,
  robustness_bootstrap_results = robustness_bootstrap_results,
  bootstrap_summary = bootstrap_summary
)

saveRDS(
  alpha_bootstrap_results,
  "Data/alpha_bootstrap_results.rds"
)

write.csv(
  robustness_bootstrap_results,
  "Data/R2_alpha_bootstrap.csv",
  row.names = FALSE
)





