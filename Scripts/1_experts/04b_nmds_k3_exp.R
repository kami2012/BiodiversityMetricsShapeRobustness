rm(list=ls())

library(vegan)
library(dplyr)

## ============================================================================ ##
## Compute three-dimensional non-metric multidimensional scaling (NMDS)
## Sensitivity analysis: k = 3
## ============================================================================ ##


#--------------
## Load data ##
#--------------

# Load taxonomic dissimilarity matrices
load(file = "Data/1_experts/betadiv/distances_com_exp_tax.rda")

# Load phylogenetic dissimilarity matrices
load(file = "Data/1_experts/betadiv/distances_com_exp_phy.rda")

# Load functional dissimilarity matrices
load(file = "Data/1_experts/betadiv/distances_com_exp_func.rda")


# Load categories
categories <- read.csv("Data/plot_information.csv")

# Reorder data_com to match the rownames in dis_com_q0est
categories <- categories[match(rownames(dis_com_q0est_td), categories$Plot_ID), ]


######################################################################################################
######################## Perform Nonmetric Multidimensional Scaling (NMDS) ###########################

# List of dissimilarity matrices
dissimilarity_matrices <- list(
  exp_TD_q0 = dis_com_q0est_td,
  exp_TD_q1 = dis_com_q1est_td,
  exp_TD_q2 = dis_com_q2est_td,
  exp_FD_q0 = dis_com_q0est_fd,
  exp_FD_q1 = dis_com_q1est_fd,
  exp_FD_q2 = dis_com_q2est_fd,
  exp_PD_q0 = dis_com_q0est_pd,
  exp_PD_q1 = dis_com_q1est_pd,
  exp_PD_q2 = dis_com_q2est_pd
)

# Initialize a list to store NMDS results
nmds_results_k3 <- list()

# Initialize a dataframe to store stress levels
stress_levels_k3 <- data.frame(
  Matrix = character(),
  Stress = numeric(),
  Converged = integer(),
  Tries = integer(),
  stringsAsFactors = FALSE
)

# Compute NMDS (k = 3)
for (name in names(dissimilarity_matrices)) {
  
  set.seed(1)
  nmds <- metaMDS(dissimilarity_matrices[[name]], k = 3, maxit = 999, trymax = 100)
  nmds_results_k3[[name]] <- nmds
  
  # Match plot IDs
  idx <- match(categories$Plot_ID, rownames(nmds$points))
  
  stopifnot(
    !anyNA(idx),
    nrow(nmds$points) == 85,
    ncol(nmds$points) == 3,
    all(is.finite(nmds$points))
  )
  
  # Save all three NMDS axes
  for (axis in 1:3) {
    axis_name <- paste0(name, "_nmds", axis)
    categories[[axis_name]] <- nmds$points[idx, axis]
  }

  # Save stress and convergence information
  stress_levels_k3 <- rbind(
    stress_levels_k3,
    data.frame(
      Matrix = name,
      Stress = nmds$stress,
      Converged = nmds$converged,
      Tries = nmds$tries
    )
  )
}


# Save the NMDS results to a file
saveRDS(nmds_results_k3, "Data/1_experts/betadiv/nmds_results_k3.rds")

# Save the updated categories with nmds axis 1 values
write.csv(categories, file = "Data/1_experts/betadiv/nmds_scores_k3.csv", row.names = FALSE)

# Save the stress levels to a CSV file
write.csv(stress_levels_k3, file = "Data/1_experts/betadiv/nmds_stress_levels_k3.csv", row.names = FALSE)




#-----------------------------------------
## Compare stress between k = 2 and k = 3 ##
#-----------------------------------------

nmds_results_k2 <- readRDS(
  "Data/1_experts/betadiv/nmds_results.rds"
)

stress_levels_k2 <- data.frame(
  Matrix = names(nmds_results_k2),
  Stress_k2 = vapply(
    nmds_results_k2,
    function(x) x$stress,
    numeric(1)
  ),
  row.names = NULL
)

stress_comparison <- stress_levels_k2 %>%
  left_join(
    stress_levels_k3 %>%
      rename(Stress_k3 = Stress),
    by = "Matrix"
  ) %>%
  mutate(
    delta_stress = Stress_k3 - Stress_k2,
    stress_reduction_percent =
      100 * (Stress_k2 - Stress_k3) / Stress_k2
  )

print(stress_comparison)
