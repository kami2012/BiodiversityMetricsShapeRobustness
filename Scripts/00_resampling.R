rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)

## ============================================================================ ##
## Generate shared resampling datasets for alpha- and beta-diversity robustness
## ============================================================================ ##

#--------------
## Load data ##
#--------------

categories <- read.csv(
  "Data/plot_information.csv"
)

# Extract unique plot IDs
plot_ids <- sort(unique(categories$Plot_ID))

n_plots <- length(plot_ids)

# Prepare habitat and recovery categories
plot_metadata <- categories %>%
  select(Plot_ID, Label) %>%
  filter(Plot_ID %in% plot_ids) %>%
  mutate(
    Label = case_when(
      Label %in% c("F_P", "F_C") ~ "F_CP",
      Label %in% c("A_P", "A_C") ~ "A_CP",
      Label %in% c("F_P_RegI", "F_C_RegI") ~ "F_RegI",
      Label %in% c("F_P_RegII", "F_C_RegII") ~ "F_RegII",
      TRUE ~ as.character(Label)
    )
  ) %>%
  arrange(Plot_ID)


#-------------------------
## Resampling settings ##
#-------------------------

set.seed(1)

n_boot <- 5000

confidence_level <- 0.95


#---------------------------------------
## Generate stratified bootstrap samples ##
#---------------------------------------

plot_strata <- split(
  plot_metadata$Plot_ID,
  plot_metadata$Label
)

bootstrap_stratified <- replicate(
  n_boot,
  unlist(
    lapply(
      plot_strata,
      function(x) {
        sample(
          x,
          size = length(x),
          replace = TRUE
        )
      }
    ),
    use.names = FALSE
  )
)

colnames(bootstrap_stratified) <- paste0(
  "boot_",
  seq_len(n_boot)
)


#--------------------------
## Save resampling data ##
#--------------------------

resampling_data <- list(
  plot_ids = plot_ids,
  plot_metadata = plot_metadata,
  bootstrap_stratified = bootstrap_stratified,
  confidence_level = confidence_level
)

saveRDS(
  resampling_data,
  "Data/resampling_data.rds"
)
