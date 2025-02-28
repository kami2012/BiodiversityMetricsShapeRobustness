rm(list=ls())

library(vegan)



## ================================================================================================ ##
## Compute and plot non-metric multidimensional scaling (nmds)

#--------------
## Load data ##
#--------------

# Load taxonomic dissimilarity matrices
load(file = "Data/2_rainforest_connection/Threshold_0.5/betadiv/distances_com_exp_tax.rda")

# Load phylogenetic dissimilarity matrices
load(file = "Data/2_rainforest_connection/Threshold_0.5/betadiv/distances_com_exp_phy.rda")

# Load functional dissimilarity matrices
load(file = "Data/2_rainforest_connection/Threshold_0.5/betadiv/distances_com_exp_func.rda")


######################################################################################################
######################## Perform Nonmetric Multidimensional Scaling (NMDS) ###########################

# List of dissimilarity matrices
dissimilarity_matrices <- list(
  rfc_05_TD_q0 = dis_com_q0est_td,
  rfc_05_TD_q1 = dis_com_q1est_td,
  rfc_05_TD_q2 = dis_com_q2est_td,
  rfc_05_FD_q0 = dis_com_q0est_fd,
  rfc_05_FD_q1 = dis_com_q1est_fd,
  rfc_05_FD_q2 = dis_com_q2est_fd,
  rfc_05_PD_q0 = dis_com_q0est_pd,
  rfc_05_PD_q1 = dis_com_q1est_pd,
  rfc_05_PD_q2 = dis_com_q2est_pd
)

# List of dissimilarity matrices
dissimilarity_matrices <- list(
  rfc_05_TD_q0 = dis_com_q0est_td,
  rfc_05_TD_q1 = dis_com_q1est_td,
  rfc_05_TD_q2 = dis_com_q2est_td
)

# Initialize NMDS results dataframe with sample names
nmds_results <- data.frame(Plot_ID = rownames(dis_com_q0est_td), stringsAsFactors = FALSE)

# Initialize a dataframe to store stress levels
stress_levels <- data.frame(
  Matrix = character(),
  Stress = numeric(),
  stringsAsFactors = FALSE
)

# Compute NMDS for each matrix
for (name in names(dissimilarity_matrices)) {
  
  # Compute NMDS
  set.seed(1)
  nmds <- metaMDS(dissimilarity_matrices[[name]], k = 2, maxit = 999, trymax = 100)
  
  # Add NMDS results to dataframe
  temp_df <- data.frame(Plot_ID = rownames(nmds$points), NMDS1 = nmds$points[, 1])
  colnames(temp_df)[2] <- name
  
  # Merge with main dataframe
  nmds_results <- merge(nmds_results, temp_df, by = "Plot_ID", all = TRUE)
  
  # Save the stress level
  stress_levels <- rbind(stress_levels, data.frame(Matrix = name, Stress = nmds$stress))
}


# Save the NMDS results to a CSV file
write.csv(nmds_results, file = "Data/2_rainforest_connection/Threshold_0.5/betadiv/nmds_axis1.csv", row.names = FALSE)

# Save the stress levels to a CSV file
write.csv(stress_levels, file = "Data/2_rainforest_connection/Threshold_0.5/betadiv/nmds_stress_levels.csv", row.names = FALSE)



