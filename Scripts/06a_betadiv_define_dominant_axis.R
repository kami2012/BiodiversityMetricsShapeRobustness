rm(list=ls(all=TRUE))

library(vegan)
library(dplyr)
library(tidyr)
library(stringr)

## ================================================================================================ ##
## Define dominant NMDS axis
## ================================================================================================ ##

#--------------
## Load data ##
#--------------

# Experts
nmds_results_experts <- readRDS("Data/1_experts/betadiv/nmds12_results.rds")

# RFCx
nmds_results_rfc_05 <- readRDS("Data/2_rainforest_connection/Threshold_0.5/betadiv/nmds12_results.rds")
nmds_results_rfc_09 <- readRDS("Data/2_rainforest_connection/Threshold_0.9/betadiv/nmds12_results.rds")

# BirdNET
nmds_results_birdnet_05 <- readRDS("Data/3_birdNET/Threshold_0.5/betadiv/nmds12_results.rds")
nmds_results_birdnet_09 <- readRDS("Data/3_birdNET/Threshold_0.9/betadiv/nmds12_results.rds")

# BirdNET-R
nmds_results_birdnetRe_05 <- readRDS("Data/4_birdNET_retrained/Threshold_0.5/betadiv/nmds12_results.rds")
nmds_results_birdnetRe_09 <- readRDS("Data/4_birdNET_retrained/Threshold_0.9/betadiv/nmds12_results.rds")

# Perch
nmds_results_perch_05 <- readRDS("Data/5_perch/Threshold_0.5/betadiv/nmds12_results.rds")


# Combine NMDS results
nmds_results_all <- c(
  nmds_results_experts,
  nmds_results_rfc_05,
  nmds_results_rfc_09,
  nmds_results_birdnet_05,
  nmds_results_birdnet_09,
  nmds_results_birdnetRe_05,
  nmds_results_birdnetRe_09,
  nmds_results_perch_05
)

# Load plot metadata
categories <- read.csv("Data/plot_information.csv")

# Load forest regeneration age
regeneration_age <- read.csv2("Data/Environ87.csv", stringsAsFactors = FALSE)


#-------------------------
## Extract NMDS scores ##
#-------------------------

extract_nmds <- function(nmds_object, config_name) {
  
  coords <- as.data.frame(
    vegan::scores(
      nmds_object,
      display = "sites",
      choices = c(1, 2)
    )
  )
  
  coords$Plot_ID <- rownames(coords)
  coords$configuration <- config_name
  
  coords %>%
    select(configuration, Plot_ID, NMDS1, NMDS2)
}

# Extract scores from all NMDS configurations

nmds_all <- bind_rows(
  lapply(
    names(nmds_results_all),
    function(name) {
      extract_nmds(nmds_results_all[[name]], name)
    }
  )
)


#------------------------------------
## Prepare forest recovery metadata ##
#------------------------------------

# Extract relevant plot metadata and combine forest categories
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

# Prepare forest recovery metadata
forest_metadata_age <- plot_metadata %>%
  filter(Label %in% c("F_CP", "F_RegI", "F_RegII", "F_Old")) %>%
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

# Match NMDS scores with forest recovery metadata
nmds_forest_age <- nmds_all %>%
  inner_join(
    forest_metadata_age,
    by = "Plot_ID"
  )




#------------------------------------
## Calculate Spearman correlations ##
#------------------------------------

# Transform NMDS scores into long format
nmds_long_age <- nmds_forest_age %>%
  pivot_longer(
    cols = c(NMDS1, NMDS2),
    names_to = "axis",
    values_to = "score"
  )

# Calculate Spearman correlations with forest age
spearman_age_results <- nmds_long_age %>%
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


# Select dominant NMDS axes
dominant_axis <- spearman_age_results %>%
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


# Combine NMDS scores and dominant axis information
nmds_complete <- nmds_all %>%
  left_join(
    dominant_axis,
    by = "configuration"
  ) %>%
  mutate(
    dominant_score = case_when(
      dominant_axis == "NMDS1" ~ NMDS1,
      dominant_axis == "NMDS2" ~ NMDS2
    ),
    # Standardize orientation
    recovery_score = if_else(
      rho_age < 0,
      -dominant_score,
      dominant_score
    )
  )

# Add configuration metadata
nmds_complete <- nmds_complete %>%
  mutate(
    model = str_extract(configuration, "^[^_]+"),
    diversity = str_extract(configuration, "TD|FD|PD"),
    hill_order = str_extract(configuration, "q[012]$"),
    threshold = case_when(
      str_detect(configuration, "_05_") ~ "0.5",
      str_detect(configuration, "_09_") ~ "0.9",
      model == "exp" ~ "Expert"
    ),
    model = recode(
      model,
      "exp" = "Experts",
      "birdnet" = "BirdNET",
      "birdnetRe" = "BirdNET-R",
      "rfc" = "RFCx",
      "perch" = "Perch"
    )
  )

saveRDS(nmds_complete, "Data/nmds_complete.rds")

write.csv(nmds_complete, "Data/nmds_complete.csv",  row.names = FALSE)



