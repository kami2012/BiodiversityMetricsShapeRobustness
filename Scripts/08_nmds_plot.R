rm(list=ls())

library(vegan)
library(dplyr)


## ================================================================================================ ##
## Plot non-metric multidimensional scaling (nmds)

#--------------
## Load data ##
#--------------

## Experts

# Load NMDS results
nmds_results_experts <- readRDS("Data/1_experts/betadiv/nmds_results.rds")

# Load categories
categories_experts <- read.csv("Data/1_experts/betadiv/categories_nmds1.csv")

## RFC 0.9

# Load NMDS results
nmds_results_rfc <- readRDS("Data/2_rainforest_connection/Threshold_0.9/betadiv/nmds_results.rds")

# Load categories
categories_rfc <- read.csv("Data/2_rainforest_connection/Threshold_0.9/betadiv/categories_nmds1.csv")

## BirdNET 0.9

# Load NMDS results
nmds_results_birdnet <- readRDS("Data/3_birdNET/Threshold_0.9/betadiv/nmds_results.rds")

# Load categories
categories_birdnet <- read.csv("Data/3_birdNET/Threshold_0.9/betadiv/categories_nmds1.csv")

## BirdNET_retrained 0.9

# Load NMDS results
nmds_results_birdnetRe <- readRDS("Data/4_birdNET_retrained/Threshold_0.9/betadiv/nmds_results.rds")

# Load categories
categories_birdnetRe <- read.csv("Data/4_birdNET_retrained/Threshold_0.9/betadiv/categories_nmds1.csv")


#-------------------
## Aggregate data ##
#-------------------

nmds_results <- list(
  exp_TD_q1_nmds1 = nmds_results_experts$exp_TD_q1,
  rfc_09_TD_q1_nmds1 = nmds_results_rfc$rfc_09_TD_q1,
  birdnet_09_TD_q1_nmds1 = nmds_results_birdnet$birdnet_09_TD_q1,
  birdnetRe_09_TD_q1_nmds1 = nmds_results_birdnetRe$birdnetRe_09_TD_q1
)

categories_experts_sub <- categories_experts[, c("Plot_ID", "Label", "Color", "exp_TD_q1_nmds1")]
categories_rfc_sub <- categories_rfc[, c("Plot_ID", "rfc_09_TD_q1_nmds1")]
categories_birdnet_sub <- categories_birdnet[, c("Plot_ID", "birdnet_09_TD_q1_nmds1")]
categories_birdnetRe_sub <- categories_birdnetRe[, c("Plot_ID", "birdnetRe_09_TD_q1_nmds1")]

categories <- categories_experts_sub %>%
  left_join(categories_rfc_sub, by = "Plot_ID") %>%
  left_join(categories_birdnet_sub, by = "Plot_ID") %>%
  left_join(categories_birdnetRe_sub, by = "Plot_ID")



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
  # Align metadata by Plot_ID to NMDS points
  metadata <- categories_simplified[match(rownames(nmds$points), categories_simplified$Plot_ID), ]
  
  # Plot setup
  ordiplot(nmds, display = "sites", type = "n", xlim = c(-0.65, 0.55), ylim = c(-0.6, 0.6))
  points(nmds, display = "sites", col = metadata$Color, pch = 19, cex = 0.8)
  
  unique_groups <- unique(metadata$Label)
  for (group in unique_groups) {
    el <- ordiellipse(nmds, groups = metadata$Label, display = "sites", 
                      kind = "sd", show.groups = group, draw = "none")
    
    coords <- el[[group]]$cov
    center <- el[[group]]$center
    ellipse_points <- vegan:::veganCovEllipse(coords, center = center, scale = sqrt(qchisq(0.95, 2)), npoints = 100)
    
    polygon(ellipse_points, col = adjustcolor(color_mapping[group], alpha.f = 0.3), border = NA)
    lines(ellipse_points, col = color_mapping[group], lwd = 2)
  }
}


# Add spiders for each group with correct color mapping
#for (group in unique_groups) {
#ordispider(nmds, groups = categories$Label, display = "sites", 
#show.groups = group, col = color_mapping[group], label = TRUE)
#}


# Create the plot layout
png(filename = "Plots/nmds_td_09_q1.png", width = 170, height = 200, units = "mm", res = 1000)
layout(matrix(c(1, 2,  
                3, 4), ncol = 2, byrow = TRUE), 
       widths = c(1, 1), heights = c(1, 1))
par(mar = c(1.5, 1.5, 1.5, 1.5), # Order: c(bottom, left, top, right)
    oma = c(10, 4, 4, 4)) 

# Plot each NMDS result
plot_order <- c("exp_TD_q1_nmds1", "rfc_09_TD_q1_nmds1", "birdnet_09_TD_q1_nmds1", "birdnetRe_09_TD_q1_nmds1")
for (name in plot_order) {
  plot_nmds(nmds_results[[name]], name)
}

# X-axis (bottom)
mtext("NMDS1", side = 1, outer = TRUE, line = 1, cex = 1, adj = 0)
# Y-axis (left)
mtext("NMDS2", side = 2, outer = TRUE, line = 1, cex = 1, adj = 0)

dev.off()



























