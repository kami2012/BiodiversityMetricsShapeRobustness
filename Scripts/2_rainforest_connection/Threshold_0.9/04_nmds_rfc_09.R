rm(list=ls())

library(vegan)
library(dplyr)

## ================================================================================================ ##
## Compute and plot non-metric multidimensional scaling (nmds)

#--------------
## Load data ##
#--------------

# Load taxonomic dissimilarity matrices
load(file = "Data/2_rainforest_connection/Threshold_0.9/betadiv/distances_com_exp_tax.rda")

# Load phylogenetic dissimilarity matrices
load(file = "Data/2_rainforest_connection/Threshold_0.9/betadiv/distances_com_exp_phy.rda")

# Load functional dissimilarity matrices
load(file = "Data/2_rainforest_connection/Threshold_0.9/betadiv/distances_com_exp_func.rda")


# Load categories
categories <- read.csv("Data/plot_information.csv")

# Reorder data_com to match the rownames in dis_com_q0est
categories <- categories[match(rownames(dis_com_q0est_td), categories$Plot_ID), ]


######################################################################################################
######################## Perform Nonmetric Multidimensional Scaling (NMDS) ###########################

# List of dissimilarity matrices
dissimilarity_matrices <- list(
  rfc_09_TD_q0 = dis_com_q0est_td,
  rfc_09_TD_q1 = dis_com_q1est_td,
  rfc_09_TD_q2 = dis_com_q2est_td,
  rfc_09_FD_q0 = dis_com_q0est_fd,
  rfc_09_FD_q1 = dis_com_q1est_fd,
  rfc_09_FD_q2 = dis_com_q2est_fd,
  rfc_09_PD_q0 = dis_com_q0est_pd,
  rfc_09_PD_q1 = dis_com_q1est_pd,
  rfc_09_PD_q2 = dis_com_q2est_pd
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
  
  if (!(name %in% c("rfc_09_FD_q1", "rfc_09_PD_q1"))) {
    # Flip axes to standardize layout
    nmds$points[, 1] <- -nmds$points[, 1]
  }
  
  nmds_results[[name]] <- nmds
  
  # Save axis scores to the categories dataframe
  axis1 <- paste0(name, "_nmds1")
  categories[[axis1]] <- nmds$points[, 1]
  
  # Save the stress level
  stress_levels <- rbind(stress_levels, data.frame(Matrix = name, Stress = nmds$stress))
}




# Save the NMDS results to a file
saveRDS(nmds_results, "Data/2_rainforest_connection/Threshold_0.9/betadiv/nmds_results.rds")

# Save the updated categories with nmds axis 1 values
write.csv(categories, file = "Data/2_rainforest_connection/Threshold_0.9/betadiv/categories_nmds1.csv", row.names = FALSE)

# Save the stress levels to a CSV file
write.csv(stress_levels, file = "Data/2_rainforest_connection/Threshold_0.9/betadiv/nmds_stress_levels.csv", row.names = FALSE)


###################################################################################################
######################## Plot Nonmetric Multidimensional Scaling (NMDS) ###########################


# Load NMDS results
nmds_results <- readRDS("Data/2_rainforest_connection/Threshold_0.9/betadiv/nmds_results.rds")

# Load categories
categories <- read.csv("Data/2_rainforest_connection/Threshold_0.9/betadiv/categories_nmds1.csv")


categories_simplified <- categories %>%
  mutate(Label = case_when(
    Label %in% c("F_P", "F_C") ~ "F_CP",
    Label %in% c("A_P", "A_C") ~ "A_CP",
    Label %in% c("F_P_RegI", "F_C_RegI") ~ "F_RegI",
    Label %in% c("F_P_RegII", "F_C_RegII") ~ "F_RegII",
    TRUE ~ Label
  ))


# Manual color mapping
color_mapping <- c(
  "A_CP" = "orange",
  "A_Old" = "sienna",
  "F_CP" = "yellow",
  "F_RegI" = "greenyellow",
  "F_RegII" = "chartreuse3",
  "F_Old" = "darkgreen"
)

categories_simplified$Color <- color_mapping[categories_simplified$Label]

# Helper function to plot NMDS, add hulls and spiders
plot_nmds <- function(nmds, name) {
  ordiplot(nmds, display = "sites", type = "n")
  
  # Plot points with their respective colors
  points(nmds, display = "sites", col = categories_simplified$Color, pch = 19, cex = 0.8)
  
  # Add hulls for each group with correct color mapping
  unique_groups <- unique(categories_simplified$Label)
  for (group in unique_groups) {
    # Get ellipse data (coordinates)
    el <- ordiellipse(nmds, groups = categories_simplified$Label, display = "sites", 
                      kind = "sd", show.groups = group, draw = "none")  # don't draw immediately
    
    # Extract coordinates of ellipse polygon
    coords <- el[[group]]$cov
    center <- el[[group]]$center
    
    # Calculate ellipse points (vegan returns center and covariance matrix)
    # vegan provides function to get ellipse points: vegan:::veganCovEllipse
    ellipse_points <- vegan:::veganCovEllipse(coords, center = center, scale = sqrt(qchisq(0.95, 2)), npoints = 100)
    
    # Draw filled polygon with transparency
    polygon(ellipse_points, col = adjustcolor(color_mapping[group], alpha.f = 0.3), border = NA)
    
    # Optionally draw ellipse border lines
    lines(ellipse_points, col = color_mapping[group], lwd = 2)
  }
  
}


# Add spiders for each group with correct color mapping
#for (group in unique_groups) {
#ordispider(nmds, groups = categories$Label, display = "sites", 
#show.groups = group, col = color_mapping[group], label = TRUE)
#}

# Create the plot layout
png(filename = "Plots/2_rainforest_connection/Threshold_0.9/nmds_simplified.png", width = 170, height = 200, units = "mm", res = 1000)
layout(matrix(c(1, 2, 3, 
                4, 5, 6, 
                7, 8, 9), ncol = 3, byrow = TRUE), 
       widths = c(1, 1, 1), heights = c(1, 1, 1))
par(mar = c(2, 1.5, 0.5, 1.5), 
    oma = c(3, 4, 3, 4))

# Plot each NMDS result
plot_order <- c("rfc_09_TD_q0", "rfc_09_TD_q1", "rfc_09_TD_q2", "rfc_09_FD_q0", "rfc_09_FD_q1", "rfc_09_FD_q2", "rfc_09_PD_q0", "rfc_09_PD_q1", "rfc_09_PD_q2")
for (name in plot_order) {
  plot_nmds(nmds_results[[name]], name)
}

# Add labels for rows and columns
mtext("Rainforest Connection, Threshold 0.9", side = 3, line = 0.5, outer = TRUE, cex = 1.2)

mtext("Taxonomic Diversity", side = 2, line = 1.5, outer = TRUE, at = 0.83, cex = 1.2)
mtext("Functional Diversity", side = 2, line = 1.5, outer = TRUE, at = 0.5, cex = 1.2)
mtext("Phylogenetic Diversity", side = 2, line = 1.5, outer = TRUE, at = 0.17, cex = 1.2)

mtext("q = 0", side = 1, line = 1.5, outer = TRUE, at = 0.167, cex = 1.2)
mtext("q = 1", side = 1, line = 1.5, outer = TRUE, at = 0.5, cex = 1.2)
mtext("q = 2", side = 1, line = 1.5, outer = TRUE, at = 0.833, cex = 1.2)

dev.off()





