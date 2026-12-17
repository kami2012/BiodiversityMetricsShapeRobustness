rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)

## ============================================================================ ##
## Paired bootstrap contrasts of alpha- and beta-diversity robustness
## ============================================================================ ##


#--------------
## Load data ##
#--------------

alpha_bootstrap <- readRDS(
  "Data/alpha_bootstrap_results.rds"
)

beta_bootstrap <- readRDS(
  "Data/beta_bootstrap_results.rds"
)

resampling_data <- readRDS(
  "Data/resampling_data.rds"
)


# Extract bootstrap R² matrices
alpha_r2 <- alpha_bootstrap$bootstrap_r2

beta_r2 <- beta_bootstrap$bootstrap_r2


# Extract observed R² and configuration metadata
alpha_results <- alpha_bootstrap$robustness_bootstrap_results

beta_results <- beta_bootstrap$robustness_bootstrap_results


# Define confidence level
confidence_level <- resampling_data$confidence_level


#-------------------------------------
## Validate bootstrap correspondence ##
#-------------------------------------

# Validate shared resampling settings
stopifnot(
  identical(
    alpha_bootstrap$resampling_method,
    beta_bootstrap$resampling_method
  ),
  alpha_bootstrap$confidence_level == confidence_level,
  beta_bootstrap$confidence_level == confidence_level,
  identical(dim(alpha_r2), dim(beta_r2)),
  ncol(alpha_r2) == 63,
  setequal(colnames(alpha_r2), colnames(beta_r2)),
  identical(rownames(alpha_r2), rownames(beta_r2)),
  identical(
    rownames(alpha_r2),
    colnames(resampling_data$bootstrap_stratified)
  ),
  all(is.finite(alpha_r2)),
  all(is.finite(beta_r2))
)

# Ensure identical configuration order
beta_r2 <- beta_r2[
  ,
  colnames(alpha_r2),
  drop = FALSE
]


#---------------------------------------
## Harmonise observed robustness data ##
#---------------------------------------

alpha_observed <- alpha_results %>%
  select(
    configuration,
    model,
    threshold,
    diversity,
    hill_order,
    r2_observed
  ) %>%
  mutate(
    component = "AD"
  )


beta_observed <- beta_results %>%
  select(
    configuration,
    model,
    threshold,
    diversity,
    hill_order,
    r2_observed = r2_dominant
  ) %>%
  mutate(
    component = "BD"
  )


observed_results <- bind_rows(
  alpha_observed,
  beta_observed
)


#--------------------------------------
## Define bootstrap contrast function ##
#--------------------------------------

calculate_bootstrap_contrast <- function(
    observed_a,
    observed_b,
    bootstrap_a,
    bootstrap_b,
    confidence_level = 0.95
) {
  
  stopifnot(
    length(bootstrap_a) == length(bootstrap_b),
    all(is.finite(bootstrap_a)),
    all(is.finite(bootstrap_b))
  )
  
  # Calculate observed difference
  delta_observed <- observed_a - observed_b
  
  
  # Calculate paired bootstrap differences
  delta_bootstrap <- bootstrap_a - bootstrap_b
  
  
  # Calculate percentile confidence interval
  alpha <- 1 - confidence_level
  
  ci <- quantile(
    delta_bootstrap,
    probs = c(
      alpha / 2,
      1 - alpha / 2
    ),
    names = FALSE
  )
  
  
  # Return contrast statistics
  data.frame(
    delta_r2 = delta_observed,
    bootstrap_mean = mean(delta_bootstrap),
    bootstrap_median = median(delta_bootstrap),
    bootstrap_sd = sd(delta_bootstrap),
    ci_lower = ci[1],
    ci_upper = ci[2],
    ci_width = ci[2] - ci[1],
    bootstrap_bias = mean(delta_bootstrap) - delta_observed,
    excludes_zero = ci[1] > 0 | ci[2] < 0
  )
}


#-----------------------------------------
## Contrasts between diversity dimensions ##
#-----------------------------------------

diversity_pairs <- list(
  c("FD", "TD"),
  c("PD", "TD"),
  c("PD", "FD")
)

diversity_contrasts <- observed_results %>%
  group_by(
    component,
    model,
    threshold,
    hill_order
  ) %>%
  group_modify(function(dat, key) {
    
    # Select corresponding bootstrap matrix
    boot_matrix <- if (key$component == "AD") {
      alpha_r2
    } else {
      beta_r2
    }
    
    # Calculate contrasts between diversity dimensions
    bind_rows(lapply(diversity_pairs, function(pair) {
      
      a <- dat[dat$diversity == pair[1], ]
      b <- dat[dat$diversity == pair[2], ]
      
      stopifnot(nrow(a) == 1, nrow(b) == 1)
      
      result <- calculate_bootstrap_contrast(
        observed_a = a$r2_observed,
        observed_b = b$r2_observed,
        bootstrap_a = boot_matrix[, a$configuration],
        bootstrap_b = boot_matrix[, b$configuration],
        confidence_level = confidence_level
      )
      
      result %>%
        mutate(
          contrast = paste(pair[1], pair[2], sep = " - "),
          configuration_a = a$configuration,
          configuration_b = b$configuration,
          .before = 1
        )
    }))
  }) %>%
  ungroup()


#-----------------------------------
## Contrasts between Hill orders ##
#-----------------------------------

hill_pairs <- list(
  c("q1", "q0"),
  c("q2", "q0"),
  c("q2", "q1")
)

hill_contrasts <- observed_results %>%
  group_by(
    component,
    model,
    threshold,
    diversity
  ) %>%
  group_modify(function(dat, key) {
    
    # Select corresponding bootstrap matrix
    boot_matrix <- if (key$component == "AD") {
      alpha_r2
    } else {
      beta_r2
    }
    
    # Calculate contrasts between Hill orders
    bind_rows(lapply(hill_pairs, function(pair) {
      
      a <- dat[dat$hill_order == pair[1], ]
      b <- dat[dat$hill_order == pair[2], ]
      
      stopifnot(nrow(a) == 1, nrow(b) == 1)
      
      result <- calculate_bootstrap_contrast(
        observed_a = a$r2_observed,
        observed_b = b$r2_observed,
        bootstrap_a = boot_matrix[, a$configuration],
        bootstrap_b = boot_matrix[, b$configuration],
        confidence_level = confidence_level
      )
      
      result %>%
        mutate(
          contrast = paste(pair[1], pair[2], sep = " - "),
          configuration_a = a$configuration,
          configuration_b = b$configuration,
          .before = 1
        )
    }))
  }) %>%
  ungroup()


#----------------------------------------------
## Contrasts between alpha and beta diversity ##
#----------------------------------------------

component_contrasts <- observed_results %>%
  group_by(
    configuration,
    model,
    threshold,
    diversity,
    hill_order
  ) %>%
  group_modify(function(dat, key) {
    
    a <- dat[dat$component == "BD", ]
    b <- dat[dat$component == "AD", ]
    
    stopifnot(nrow(a) == 1, nrow(b) == 1)
    
    result <- calculate_bootstrap_contrast(
      observed_a = a$r2_observed,
      observed_b = b$r2_observed,
      bootstrap_a = beta_r2[, key$configuration],
      bootstrap_b = alpha_r2[, key$configuration],
      confidence_level = confidence_level
    )
    
    result %>%
      mutate(
        contrast = "BD - AD",
        .before = 1
      )
  }) %>%
  ungroup()



#---------------------------------
## Classify contrast direction ##
#---------------------------------

classify_contrast <- function(dat) {
  
  dat %>%
    mutate(
      direction = case_when(
        ci_lower > 0 ~ "Positive",
        ci_upper < 0 ~ "Negative",
        TRUE ~ "Uncertain"
      )
    )
}

diversity_contrasts <- classify_contrast(
  diversity_contrasts
)

hill_contrasts <- classify_contrast(
  hill_contrasts
)

component_contrasts <- classify_contrast(
  component_contrasts
)


diversity_contrast_summary <- diversity_contrasts %>%
  group_by(component, contrast) %>%
  summarise(
    mean_delta_r2 = mean(delta_r2),
    n_positive = sum(direction == "Positive"),
    n_negative = sum(direction == "Negative"),
    n_uncertain = sum(direction == "Uncertain"),
    n_contrasts = n(),
    .groups = "drop"
  )

print(diversity_contrast_summary, width = Inf)

hill_contrast_summary <- hill_contrasts %>%
  group_by(component, diversity, contrast) %>%
  summarise(
    mean_delta_r2 = mean(delta_r2),
    n_positive = sum(direction == "Positive"),
    n_negative = sum(direction == "Negative"),
    n_uncertain = sum(direction == "Uncertain"),
    n_contrasts = n(),
    .groups = "drop"
  )

print(hill_contrast_summary, width = Inf, n = Inf)


component_contrast_summary <- component_contrasts %>%
  group_by(diversity, hill_order) %>%
  summarise(
    mean_delta_r2 = mean(delta_r2),
    n_positive = sum(direction == "Positive"),
    n_negative = sum(direction == "Negative"),
    n_uncertain = sum(direction == "Uncertain"),
    n_contrasts = n(),
    .groups = "drop"
  )

print(component_contrast_summary, width = Inf)

table(component_contrasts$direction)

summary(component_contrasts$delta_r2)


#---------------------------
## Save contrast results ##
#---------------------------

robustness_contrasts <- list(
  confidence_level = confidence_level,
  diversity_contrasts = diversity_contrasts,
  hill_contrasts = hill_contrasts,
  component_contrasts = component_contrasts,
  diversity_contrast_summary = diversity_contrast_summary,
  hill_contrast_summary = hill_contrast_summary,
  component_contrast_summary = component_contrast_summary
)

saveRDS(
  robustness_contrasts,
  "Data/robustness_bootstrap_contrasts.rds"
)

write.csv(
  diversity_contrasts,
  "Data/bootstrap_contrasts_diversity.csv",
  row.names = FALSE
)

write.csv(
  hill_contrasts,
  "Data/bootstrap_contrasts_hill_order.csv",
  row.names = FALSE
)

write.csv(
  component_contrasts,
  "Data/bootstrap_contrasts_AD_BD.csv",
  row.names = FALSE
)





#------------------------------------------------
## Define aggregated bootstrap contrast function ##
#------------------------------------------------

calculate_aggregated_contrast <- function(
    configurations_a,
    configurations_b,
    observed_a,
    observed_b,
    bootstrap_a,
    bootstrap_b,
    confidence_level = resampling_data$confidence_level
) {
  
  # Validate configuration correspondence
  stopifnot(
    length(configurations_a) == length(configurations_b),
    length(configurations_a) > 0,
    all(configurations_a %in% observed_a$configuration),
    all(configurations_b %in% observed_b$configuration),
    all(configurations_a %in% colnames(bootstrap_a)),
    all(configurations_b %in% colnames(bootstrap_b)),
    identical(rownames(bootstrap_a), rownames(bootstrap_b))
  )
  
  
  # Match observed R² values
  obs_a <- observed_a$r2_observed[
    match(configurations_a, observed_a$configuration)
  ]
  
  obs_b <- observed_b$r2_observed[
    match(configurations_b, observed_b$configuration)
  ]
  
  
  # Calculate mean observed R²
  mean_observed_a <- mean(obs_a)
  mean_observed_b <- mean(obs_b)
  
  
  # Calculate mean R² within each bootstrap replicate
  mean_bootstrap_a <- rowMeans(
    bootstrap_a[, configurations_a, drop = FALSE]
  )
  
  mean_bootstrap_b <- rowMeans(
    bootstrap_b[, configurations_b, drop = FALSE]
  )
  
  
  # Calculate aggregated paired bootstrap contrast
  result <- calculate_bootstrap_contrast(
    observed_a = mean_observed_a,
    observed_b = mean_observed_b,
    bootstrap_a = mean_bootstrap_a,
    bootstrap_b = mean_bootstrap_b,
    confidence_level = confidence_level
  )
  
  result %>%
    mutate(
      n_configurations = length(configurations_a),
      mean_r2_a = mean_observed_a,
      mean_r2_b = mean_observed_b
    )
}


#--------------------------------
## Aggregated contrasts: Scale ##
#--------------------------------

scale_aggregated <- component_contrasts %>%
  group_by(diversity, hill_order) %>%
  group_modify(function(dat, key) {
    
    configurations <- dat$configuration
    
    stopifnot(length(configurations) == 7)
    
    calculate_aggregated_contrast(
      configurations_a = configurations,
      configurations_b = configurations,
      observed_a = beta_observed,
      observed_b = alpha_observed,
      bootstrap_a = beta_r2,
      bootstrap_b = alpha_r2,
      confidence_level = confidence_level
    )
  }) %>%
  ungroup() %>%
  mutate(
    contrast = "BD - AD",
    .before = 1
  ) %>%
  classify_contrast()

stopifnot(nrow(scale_aggregated) == 9)

print(
  scale_aggregated %>%
    select(
      diversity,
      hill_order,
      delta_r2,
      ci_lower,
      ci_upper,
      direction,
      n_configurations
    ),
  n = Inf,
  width = Inf
)


#------------------------------------
## Aggregated contrasts: Dimension ##
#------------------------------------

dimension_aggregated <- diversity_contrasts %>%
  group_by(component, contrast) %>%
  group_modify(function(dat, key) {
    
    # Select corresponding observed and bootstrap data
    if (key$component == "AD") {
      
      observed <- alpha_observed
      boot_matrix <- alpha_r2
      
    } else {
      
      observed <- beta_observed
      boot_matrix <- beta_r2
      
    }
    
    
    # Validate number of individual contrasts
    stopifnot(nrow(dat) == 21)
    
    
    # Calculate aggregated contrast
    calculate_aggregated_contrast(
      configurations_a = dat$configuration_a,
      configurations_b = dat$configuration_b,
      observed_a = observed,
      observed_b = observed,
      bootstrap_a = boot_matrix,
      bootstrap_b = boot_matrix,
      confidence_level = confidence_level
    )
  }) %>%
  ungroup() %>%
  classify_contrast()

stopifnot(nrow(dimension_aggregated) == 6)

print(
  dimension_aggregated %>%
    select(
      component,
      contrast,
      delta_r2,
      ci_lower,
      ci_upper,
      direction,
      n_configurations
    ),
  n = Inf,
  width = Inf
)


#------------------------------------
## Aggregated contrasts: Weighting ##
#------------------------------------

weighting_aggregated <- hill_contrasts %>%
  group_by(component, diversity, contrast) %>%
  group_modify(function(dat, key) {
    
    # Select corresponding observed and bootstrap data
    if (key$component == "AD") {
      
      observed <- alpha_observed
      boot_matrix <- alpha_r2
      
    } else {
      
      observed <- beta_observed
      boot_matrix <- beta_r2
      
    }
    
    
    # Validate number of individual contrasts
    stopifnot(nrow(dat) == 7)
    
    
    # Calculate aggregated contrast
    calculate_aggregated_contrast(
      configurations_a = dat$configuration_a,
      configurations_b = dat$configuration_b,
      observed_a = observed,
      observed_b = observed,
      bootstrap_a = boot_matrix,
      bootstrap_b = boot_matrix,
      confidence_level = confidence_level
    )
  }) %>%
  ungroup() %>%
  classify_contrast()

stopifnot(nrow(weighting_aggregated) == 18)

print(
  weighting_aggregated %>%
    select(
      component,
      diversity,
      contrast,
      delta_r2,
      ci_lower,
      ci_upper,
      direction,
      n_configurations
    ),
  n = Inf,
  width = Inf
)


#------------------------------------
## Save aggregated contrast results ##
#------------------------------------

aggregated_contrasts <- list(
  confidence_level = confidence_level,
  scale = scale_aggregated,
  dimension = dimension_aggregated,
  weighting = weighting_aggregated
)

saveRDS(
  aggregated_contrasts,
  "Data/robustness_bootstrap_aggregated_contrasts.rds"
)


write.csv(
  scale_aggregated,
  "Data/bootstrap_aggregated_scale.csv",
  row.names = FALSE
)

write.csv(
  dimension_aggregated,
  "Data/bootstrap_aggregated_dimension.csv",
  row.names = FALSE
)

write.csv(
  weighting_aggregated,
  "Data/bootstrap_aggregated_weighting.csv",
  row.names = FALSE
)