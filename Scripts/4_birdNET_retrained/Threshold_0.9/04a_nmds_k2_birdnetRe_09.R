rm(list=ls())

library(vegan)
library(dplyr)


## ================================================================================================ ##
## Compute and plot non-metric multidimensional scaling (nmds)

#--------------
## Load data ##
#--------------

# Load taxonomic dissimilarity matrices
load(file = "Data/4_birdNET_retrained/Threshold_0.9/betadiv/distances_com_exp_tax.rda")

# Load phylogenetic dissimilarity matrices
load(file = "Data/4_birdNET_retrained/Threshold_0.9/betadiv/distances_com_exp_phy.rda")

# Load functional dissimilarity matrices
load(file = "Data/4_birdNET_retrained/Threshold_0.9/betadiv/distances_com_exp_func.rda")


# Load categories
categories <- read.csv("Data/plot_information.csv")

# Reorder data_com to match the rownames in dis_com_q0est
categories <- categories[match(rownames(dis_com_q0est_td), categories$Plot_ID), ]


######################################################################################################
######################## Perform Nonmetric Multidimensional Scaling (NMDS) ###########################

# List of dissimilarity matrices
dissimilarity_matrices <- list(
  birdnetRe_09_TD_q0 = dis_com_q0est_td,
  birdnetRe_09_TD_q1 = dis_com_q1est_td,
  birdnetRe_09_TD_q2 = dis_com_q2est_td,
  birdnetRe_09_FD_q0 = dis_com_q0est_fd,
  birdnetRe_09_FD_q1 = dis_com_q1est_fd,
  birdnetRe_09_FD_q2 = dis_com_q2est_fd,
  birdnetRe_09_PD_q0 = dis_com_q0est_pd,
  birdnetRe_09_PD_q1 = dis_com_q1est_pd,
  birdnetRe_09_PD_q2 = dis_com_q2est_pd
)

# Initialize a list to store NMDS results
nmds_results <- list()

# Initialize a dataframe to store stress levels
stress_levels <- data.frame(
  Matrix = character(),
  Stress = numeric(),
  stringsAsFactors = FALSE
)

# Compute NMDS for each matrix
for (name in names(dissimilarity_matrices)) {
  
  set.seed(1)
  nmds <- metaMDS(dissimilarity_matrices[[name]], k = 2, maxit = 999, trymax = 100)
  nmds_results[[name]] <- nmds
  
  # Match plot IDs
  idx <- match(categories$Plot_ID, rownames(nmds$points))
  
  stopifnot(!anyNA(idx))
  
  # Save both axis scores to the categories dataframe
  axis1 <- paste0(name, "_nmds1")
  axis2 <- paste0(name, "_nmds2")
  
  categories[[axis1]] <- nmds$points[idx, 1]
  categories[[axis2]] <- nmds$points[idx, 2]
  
  # Save the stress level
  stress_levels <- rbind(stress_levels, data.frame(Matrix = name, Stress = nmds$stress))
}




# Save the NMDS results to a file
saveRDS(nmds_results, "Data/4_birdNET_retrained/Threshold_0.9/betadiv/nmds12_results.rds")

# Save the updated categories with nmds axis 1 values
write.csv(categories, file = "Data/4_birdNET_retrained/Threshold_0.9/betadiv/categories_nmds12.csv", row.names = FALSE)

# Save the stress levels to a CSV file
write.csv(stress_levels, file = "Data/4_birdNET_retrained/Threshold_0.9/betadiv/nmds_stress_levels.csv", row.names = FALSE)


